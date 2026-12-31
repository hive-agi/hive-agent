(ns hive-agent.tools.observation-test
  "Tool observations from `bridge/execute-tool-call`: the pure builder's shape,
   and one observation per call on both tiers and on gate denials, through the
   ToolContext `:emit-observation` seam (no with-redefs). An emitter that
   throws never changes the tool result."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.eval-target :as et]
            [hive-agent.tools.observation :as observation]
            [hive-agent.tools.test-catalog :as stub]
            [hive-dsl.result :as r]
            [malli.core :as m]))

(use-fixtures :each
  (fn [f]
    (bridge/clear-handler-cache!)
    (catalog/install-source! (stub/source-of stub/profile-surface))
    (try (f)
         (finally
           (catalog/uninstall-source!)
           (bridge/clear-handler-cache!)))))

(def Observation
  [:map
   [:tool :string]
   [:input :map]
   [:agent-id [:maybe :string]]
   [:verified-caller-id [:maybe :string]]
   [:cwd [:maybe :string]]
   [:command [:maybe :string]]
   [:at :int]
   [:started-at :int]
   [:outcome [:enum :ok :error]]])

(defrecord StubTarget [answer]
  et/IEvalTarget
  (target-kind [_] :project-nrepl)
  (location [_ ctx] (str "stub:" (:cwd ctx)))
  (eval! [_ _ _] answer))

(defn- delegated-tool []
  (first (sort (remove (set (keys @#'bridge/native-handlers))
                       (keys (bridge/tool-registry))))))

(defn- ctx-with [sink & {:as extra}]
  (merge (bridge/make-context {:cwd "/work/proj" :agent-id "ling-obs"
                               :eval-target (->StubTarget (r/ok "=> 3"))})
         {:grant-refusal nil
          :emit-observation #(swap! sink conj %)}
         extra))

(defn- call [ctx tool args]
  (bridge/execute-tool-call ctx {:id "c1" :function {:name tool :arguments (json/write-str args)}}))

(deftest pure-builder-conforms-to-the-shape
  (let [ctx {:agent-id "a-1" :cwd "/p"}
        obs (fn [tool input content]
              (observation/tool-observation ctx {:tool tool :input input :started-at 10 :at 25}
                                            content))
        ok  (obs "memory" {:command "add" :x 1} "done")
        bad (obs "bash" {:command "ls -la"} "Error: nope")
        thr (obs "bash" {} (ex-info "boom" {}))]
    (is (m/validate Observation ok) (str (m/explain Observation ok)))
    (is (m/validate Observation bad))
    (is (m/validate Observation thr))
    (is (= {:tool "memory" :input {:command "add" :x 1} :agent-id "a-1" :verified-caller-id "a-1"
            :cwd "/p" :command "add" :at 25 :started-at 10 :outcome :ok :result "done"}
           ok))
    (is (= :error (:outcome bad)))
    (is (= "Error: nope" (:error bad)))
    (is (= "ls -la" (:command bad)) "command-of reads the :command argument")
    (is (= :error (:outcome thr)))
    (is (= "boom" (ex-message (:error thr))))
    (is (nil? (:command thr)))))

(deftest native-clojure-eval-emits-one-observation
  (let [sink (atom [])
        t0   (System/currentTimeMillis)
        out  (call (ctx-with sink) "clojure_eval" {:code "(+ 1 2)"})
        t1   (System/currentTimeMillis)
        [o & more] @sink]
    (is (str/includes? (:content out) "=> 3"))
    (is (nil? more) "exactly one observation")
    (is (m/validate Observation o) (str (m/explain Observation o)))
    (is (= "clojure_eval" (:tool o)))
    (is (= "ling-obs" (:agent-id o) (:verified-caller-id o)))
    (is (= "/work/proj" (:cwd o)))
    (is (= {:code "(+ 1 2)"} (:input o)))
    (is (= :ok (:outcome o)))
    (is (str/includes? (:result o) "=> 3"))
    (is (<= t0 (:started-at o) (:at o) t1))))

(deftest delegated-call-emits-one-observation
  (let [sink (atom [])
        tool (delegated-tool)
        ctx  (ctx-with sink :resolve-executor (fn [] (fn [_ _] {:success true :result {:text "hi"}})))
        out  (call ctx tool {:command "add" :content "x"})
        [o & more] @sink]
    (is (= "hi" (:content out)))
    (is (nil? more))
    (is (m/validate Observation o) (str (m/explain Observation o)))
    (is (= tool (:tool o)))
    (is (= "ling-obs" (:agent-id o) (:verified-caller-id o)))
    (is (= "add" (:command o)))
    (is (= :ok (:outcome o)))
    (is (= "hi" (:result o)))
    (is (<= (:started-at o) (:at o)))))

(deftest error-content-is-an-error-outcome
  (let [sink (atom [])
        ctx  (ctx-with sink :resolve-executor (fn [] (fn [_ _] {:success false :error "nope"})))
        out  (call ctx (delegated-tool) {:command "add"})
        [o]  @sink]
    (is (str/starts-with? (:content out) "Error:"))
    (is (= :error (:outcome o)))
    (is (str/starts-with? (:error o) "Error:"))))

(deftest gate-denials-are-observed
  (let [sink (atom [])
        ctx  (ctx-with sink :grant-refusal (fn [_ _ _] "REFUSED by grant"))
        out  (call ctx "bash" {:command "ls"})
        [o & more] @sink]
    (is (= "REFUSED by grant" (:content out)))
    (is (nil? more))
    (is (= "bash" (:tool o)))
    (is (= "ling-obs" (:agent-id o)))
    (is (= :ok (:outcome o)) "a refusal text is not an Error: result")))

(deftest a-throwing-emitter-leaves-the-result-intact
  (let [calls (atom 0)
        thrower (fn [_] (swap! calls inc) (throw (RuntimeException. "emitter exploded")))
        quiet   (atom [])
        base    (ctx-with quiet)
        want    (call base "clojure_eval" {:code "(+ 1 2)"})
        got     (call (assoc base :emit-observation thrower) "clojure_eval" {:code "(+ 1 2)"})]
    (is (= 1 @calls) "the emitter was reached")
    (is (= want got))
    (testing "also on the delegated tier"
      (let [ctx (ctx-with quiet :emit-observation thrower
                          :resolve-executor (fn [] (fn [_ _] {:success true :result {:text "hi"}})))]
        (is (= "hi" (:content (call ctx (delegated-tool) {:command "add"}))))))))

(deftest no-emitter-means-no-observation-and-no-failure
  (testing "an explicit nil emitter disables it"
    (let [ctx (assoc (ctx-with (atom [])) :emit-observation nil)]
      (is (str/includes? (:content (call ctx "clojure_eval" {:code "1"})) "=> 3"))))
  (testing "without the host fn the default emitter is absent"
    (is (nil? (observation/emitter (dissoc (ctx-with (atom [])) :emit-observation))))))
