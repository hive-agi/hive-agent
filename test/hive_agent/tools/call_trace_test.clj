(ns hive-agent.tools.call-trace-test
  "What a delegated call hands on of its trace, through the production entry
   `bridge/execute-tool-call`: the ids come from the ctx's :trace-context, the
   executor is a stub that records what it was given."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.registry.commands :as addon-commands]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.test-catalog :as stub]))

(def ^:private tid "4bf92f3577b34da6a3ce929d0e0e4736")
(def ^:private sid "00f067aa0ba902b7")
(def ^:private header (str "00-" tid "-" sid "-01"))

(def ^:private host-tool "code")

(use-fixtures :each
  (fn [f]
    (catalog/install-source! (stub/source-of stub/profile-surface))
    (addon-commands/contribute! host-tool ::repl
                                {"repl"  {:handler identity :params {"traceparent" {:type "string"}}}
                                 "quiet" {:handler identity :params {"file" {:type "string"}}}})
    (try (f)
         (finally
           (addon-commands/retract! host-tool ::repl)
           (catalog/uninstall-source!)))))

(defn- host-request []
  (some-> (requiring-resolve 'hive-mcp.context.request/request-ctx) (.invoke)))

(defn- handed-on
  "{:args :request} the executor saw for one delegated call with ARGS, by a
   ling whose tracer answers IDS."
  [ids args]
  (let [seen (atom nil)
        ctx  (assoc (bridge/make-context {:cwd "/work/proj" :agent-id "ling-trace"})
                    :grant-refusal nil
                    :emit-observation nil
                    :trace-context (constantly ids)
                    :resolve-executor (constantly (fn [_ args]
                                                    (reset! seen {:args args :request (host-request)})
                                                    {:success true :result "ok"})))]
    (bridge/execute-tool-call ctx {:id "c1" :function {:name host-tool :arguments (json/write-str args)}})
    @seen))

(def ^:private ids {:trace-id tid :span-id sid})

(deftest a-command-that-takes-a-traceparent-gets-the-calls-span
  (is (= header (get-in (handed-on ids {:command "repl eval" :code "1"}) [:args :traceparent])))
  (is (= header (get-in (handed-on ids {:command "repl eval" :traceparent "mine"}) [:args :traceparent]))
      "the model cannot know the span"))

(deftest no-other-command-sees-it
  (doseq [command ["quiet" "quiet now" "replay" "carto search" "" nil]]
    (is (not (contains? (:args (handed-on ids {:command command})) :traceparent)) (pr-str command))))

(deftest the-hosts-request-context-names-the-span-as-parent
  (is (= {:version "00" :trace-id tid :parent-id sid :flags "01"}
         (get-in (handed-on ids {:command "quiet"}) [:request :trace]))
      "so a child ling or a NATS message made by the call joins the trace"))

(deftest a-call-without-a-span-hands-on-nothing
  (doseq [none [nil {:trace-id "nope" :span-id sid}]
          :let [{:keys [args request]} (handed-on none {:command "repl eval"})]]
    (testing (pr-str none)
      (is (not (contains? args :traceparent)))
      (is (= "ling-trace" (:agent-id request)) "the caller is still named")
      (is (not (contains? request :trace))))))
