(ns hive-agent.sixth-sense.mcp-tool-test
  "The `ss` subdomain describes itself: help routing, the advertised surface
   covering everything the router serves, and dispatch totality."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.sixth-sense.mcp-tool :as tool]))

(def ^:private stub-port
  {:drain! (fn [_] {:senses [] :cursor 0})
   :recent (fn [_] [])})

(defn- call [command] (tool/handle-ss stub-port {:command command :timeout_s 0}))

(defn- unknown? [r]
  (and (:isError r)
       (= "unknown command" (get (json/read-str (:text r)) "error"))))

(def ^:private contribution (get tool/swarm-contribution tool/subdomain))

(defn- routed-verbs
  "Verbs the mounted contribution actually routes."
  []
  (->> (keys (:handler contribution)) (remove #{:_handler}) (map name) set))

(defn- handler-fn-verbs
  "Verbs implied by the ns's public `handle-<verb>` fns; independent of `verbs`."
  []
  (->> (keys (ns-publics 'hive-agent.sixth-sense.mcp-tool))
       (map name)
       (keep #(second (re-matches #"handle-(.+)" %)))
       (remove #{"ss"})
       set))

(deftest bare-subdomain-and-help-answer-the-same-help
  (let [help (tool/help-answer)]
    (is (not (:isError help)))
    (doseq [c ["ss" "ss help" "help" " ss  help " "" nil]]
      (testing (pr-str c)
        (is (= help (call c)))))
    (is (= help ((get-in contribution [:handler :help]) {:command "ss help"})))
    (is (= help ((get-in contribution [:handler :_handler]) {:command "ss"}))
        ":_handler serves a bare `ss` under the host dispatcher")))

(deftest contributed-leaves-survive-a-namespace-reload
  (testing "a leaf registered at mount runs the code of the namespace as it is NOW:
            clj-reload removes and recreates the ns, minting new Vars, and the
            command registry keeps the leaf it was handed at mount"
    (let [ns-sym 'hive-agent.sixth-sense.mcp-tool
          leaf   (get-in (deref (ns-resolve (the-ns ns-sym) 'swarm-contribution))
                         [tool/subdomain :handler :status])]
      (remove-ns ns-sym)
      (require ns-sym :reload)
      (let [fresh (ns-resolve (the-ns ns-sym) 'handle-ss)]
        (with-redefs-fn {fresh (fn [& _] {:type "text" :text "reloaded"})}
          #(is (= "reloaded" (:text (leaf {:command "status"})))
               "the mount-time leaf dispatches through the reloaded handle-ss"))))))

(deftest help-names-every-verb-param-and-the-snapshot-path-order
  (let [text (:text (tool/help-answer))]
    (doseq [v tool/verbs]
      (is (str/includes? text (tool/usage v)))
      (is (str/includes? text (:summary v))))
    (doseq [p (keys tool/param-specs)]
      (is (some #(str/includes? text %) [(str "[" p "]") (str "<" p ">")]) (str p " in some usage")))
    (is (str/includes? text "AGENT_SIXTH_SENSE_PATH"))
    (is (re-find #"config\.edn.*>.*AGENT_SIXTH_SENSE_PATH.*>.*sixth-sense\.edn" text))
    (is (str/includes? text "consume-once PER CONSUMER"))))

(deftest unknown-verb-is-an-error-carrying-usage
  (let [r (call "ss bogus")
        body (json/read-str (:text r))]
    (is (unknown? r))
    (is (= (mapv tool/usage tool/verbs) (get body "usage")))
    (is (= "ss help" (get body "help")))
    (is (unknown? ((get-in contribution [:handler :_handler]) {:command "ss bogus"})))))

(deftest usage-marks-required-and-optional-params
  (is (= "ss reply <to> <message>" (tool/usage {:verb "reply" :params ["to" "message"] :required #{"to" "message"}})))
  (is (= "ss recent [limit]" (tool/usage {:verb "recent" :params ["limit"]}))))

(deftest help-steers-to-in-process-watching-not-a-shell-task
  (let [text (:text (tool/help-answer))]
    (is (not (re-find #"\bbb\s+ss-watch\b" text)) "no bb watcher is advertised")
    (is (str/includes? text "watching: in-process"))
    (is (str/includes? text "exits non-zero"))))

(deftest every-routed-verb-is-advertised
  (let [routed  (routed-verbs)
        handled (handler-fn-verbs)
        desc    (:description contribution)]
    (testing "non-vacuous universes"
      (is (<= 5 (count routed)))
      (is (<= 4 (count handled))))
    (testing "every handle-<verb> fn is routed"
      (is (empty? (remove routed handled))))
    (doseq [v routed]
      (testing v
        (is (not (unknown? (call (str "ss " v)))) "the router serves it")
        (is (re-find (re-pattern (str "(?m)^  ss " v "( |$)")) desc) "the description advertises it")))
    (is (= desc tool/description))
    (is (not (str/blank? (:summary contribution))))))

(deftest every-verb-param-is-in-the-schema
  (let [schema (:params contribution)]
    (is (= (set (keys tool/param-specs)) (set (keys schema))))
    (doseq [{:keys [verb params]} tool/verbs
            p params]
      (testing (str verb " " p)
        (is (contains? schema p))
        (is (str/includes? (get-in schema [p :description]) verb))))
    (is (not (contains? schema "command")))))

(def ^:private side-effect-free-verbs
  "Verbs callable with no params without touching process state."
  #{"help" "drain" "recent" "reply"})

(defspec dispatch-is-total-over-any-command 200
  (let [verbs (set (map :verb tool/verbs))]
    (prop/for-all [s (gen/one-of [(gen/such-that #(not (contains? (conj verbs "ss") %))
                                                 gen/string-alphanumeric)
                                  (gen/elements side-effect-free-verbs)])
                   prefix? gen/boolean]
      (let [r (call (str (when prefix? "ss ") s))]
        (and (map? r)
             (= "text" (:type r))
             (cond
               (str/blank? s)       (= r (tool/help-answer))
               (contains? verbs s)  (not (unknown? r))
               :else                (unknown? r)))))))

(defspec prefixed-and-bare-verbs-route-alike 50
  (prop/for-all [v (gen/elements ["help" "drain" "recent"])]
    (= (call v) (call (str "ss " v)))))
