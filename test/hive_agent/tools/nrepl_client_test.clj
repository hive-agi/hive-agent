(ns hive-agent.tools.nrepl-client-test
  "The direct nREPL client against real nREPL servers started in-process on
   ephemeral ports: values and output, eval errors, one session per eval,
   pooling, stale pooled connections, timeouts, connection refused and
   concurrent callers. Then the friction it closes, end to end through the
   clojure_eval tool: a port argument reaches its nREPL with no cider port
   registered at all. No with-redefs: the client and its connector are values."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [nrepl.server :as server]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.eval-target :as et]
            [hive-agent.tools.nrepl-client :as nc]))

(defn- free-port
  "A port nothing listens on: bound once, then released."
  []
  (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s)))

(defmacro ^:private ^{:clj-kondo/lint-as 'clojure.core/let} with-client
  "Bind SYM to a pooled client (OPTS) for BODY and close its pool after."
  [[sym opts] & body]
  `(let [~sym (nc/pooled-client ~opts)]
     (try ~@body (finally (nc/close! ~sym)))))

(defn- stop-and-wait!
  "Stop server S, then wait (at most 5 s) until its port refuses connections:
   nREPL's accept loop can still take one more connection after stop-server
   returns, and that late connection is a live server, not a stale one."
  [s]
  (server/stop-server s)
  (let [deadline (+ (System/currentTimeMillis) 5000)]
    (loop []
      (when (and (< (System/currentTimeMillis) deadline)
                 (try (with-open [_ (java.net.Socket. "localhost" (int (:port s)))] true)
                      (catch java.net.ConnectException _ false)))
        (Thread/sleep 20)
        (recur)))))

(deftest render-folds-responses-into-the-tool-text
  (is (= (r/ok "hi\n=> 3") (nc/render [{:out "hi\n"} {:value "3"} {:status ["done"]}])))
  (is (= (r/ok "=> 1\n=> 2") (nc/render [{:value "1"} {:value "2"} {:status ["done"]}]))
      "one line per form")
  (is (= (r/ok "=> nil") (nc/render [{:status ["done"]}])))
  (let [e (nc/render [{:err "Execution error (ArithmeticException)\n"}
                      {:ex "class java.lang.ArithmeticException" :status ["eval-error"]}
                      {:status ["done"]}])]
    (is (= :eval-target/eval-failed (:error e)))
    (is (str/starts-with? (:message e) "class java.lang.ArithmeticException\nExecution error"))))

(deftest evaluates-on-a-real-nrepl
  (with-open [s (server/start-server :port 0)]
    (with-client [c {}]
      (let [port (:port s)]
        (is (= (r/ok "=> 3") (nc/nrepl-eval! c port "(+ 1 2)" {})))
        (is (= (r/ok "hi\n=> nil\n=> :k") (nc/nrepl-eval! c port "(println \"hi\") :k" {}))
            "stdout first, then one value per form")
        (let [e (nc/nrepl-eval! c port "(/ 1 0)" {})]
          (is (= :eval-target/eval-failed (:error e)))
          (is (str/includes? (:message e) "ArithmeticException")))
        (is (= (r/ok "=> 2") (nc/nrepl-eval! c port "(inc 1)" {}))
            "an eval error leaves the client usable")))))

(deftest each-eval-gets-its-own-session
  (with-open [s (server/start-server :port 0)]
    (with-client [c {}]
      (let [port (:port s)]
        (is (r/ok? (nc/nrepl-eval! c port "(in-ns 'scratch.elsewhere)" {})))
        (is (= (r/ok "=> \"user\"") (nc/nrepl-eval! c port "(str *ns*)" {}))
            "an in-ns in one eval does not move the next")))))

(deftest connections-are-pooled-per-port
  (with-open [s (server/start-server :port 0)]
    (let [connects (atom 0)]
      (with-client [c {:connect-fn (fn [host port] (swap! connects inc) (nc/connect host port))}]
        (let [port (:port s)]
          (dotimes [_ 3] (is (r/ok? (nc/nrepl-eval! c port "1" {}))))
          (is (= 1 @connects) "one connection served three evals")
          (is (= 1 (nc/idle-count c port))))))))

(deftest a-stale-pooled-connection-is-dropped-never-reported
  (let [connects (atom 0)]
    (with-client [c {:connect-fn (fn [host port] (swap! connects inc) (nc/connect host port))}]
      (let [s    (server/start-server :port 0)
            port (:port s)]
        (is (r/ok? (nc/nrepl-eval! c port "1" {})))
        (is (= 1 (nc/idle-count c port)))
        (stop-and-wait! s)
        (testing "the server is gone: a plain connection refused, and the stale idle connection is closed"
          (let [e (nc/nrepl-eval! c port "1" {})]
            (is (= :eval-target/unreachable (:error e)))
            (is (str/starts-with? (:message e) (str "connection refused on port " port))))
          (is (zero? (nc/idle-count c port))))
        (testing "a server back on the port is reached on a fresh connection"
          (with-open [_ (server/start-server :port port)]
            (is (= (r/ok "=> 3") (nc/nrepl-eval! c port "(+ 1 2)" {})))
            (is (= 3 @connects))))))))

(deftest a-slow-eval-times-out-and-its-connection-is-dropped
  (with-open [s (server/start-server :port 0)]
    (with-client [c {}]
      (let [port (:port s)
            _    (is (r/ok? (nc/nrepl-eval! c port "1" {})) "warm: the slow eval's clone is not what times out")
            e    (nc/nrepl-eval! c port "(println \"started\") (Thread/sleep 30000)" {:timeout-ms 2000})]
        (is (= :eval-target/timeout (:error e)))
        (is (str/includes? (:message e) "within 2000 ms"))
        (is (str/includes? (:message e) "the eval was interrupted"))
        (is (str/includes? (:message e) "started") "the output so far is kept")
        (is (zero? (nc/idle-count c port)) "a timed-out connection is never pooled")
        (is (= (r/ok "=> 2") (nc/nrepl-eval! c port "(+ 1 1)" {}))
            "the next eval gets a fresh connection")))))

(deftest nothing-listening-is-a-plain-connection-refused
  (with-client [c {}]
    (let [port (free-port)
          e    (nc/nrepl-eval! c port "1" {})]
      (is (= :eval-target/unreachable (:error e)))
      (is (str/starts-with? (:message e) (str "connection refused on port " port)))
      (is (not (str/includes? (str/lower-case (:message e)) "emacs")))
      (is (zero? (nc/idle-count c port))))))

(deftest concurrent-evals-on-one-port-never-cross
  (with-open [s (server/start-server :port 0)]
    (with-client [c {}]
      (let [port    (:port s)
            results (->> (range 8)
                         (mapv (fn [n] (future (nc/nrepl-eval! c port (str "(Thread/sleep 50) " n) {}))))
                         (mapv deref))]
        (is (= (mapv #(r/ok (str "=> nil\n=> " %)) (range 8)) results))
        (is (<= 1 (nc/idle-count c port) 4) "connections are reused, at most max-idle kept")))))

(deftest the-shared-client-is-what-the-project-nrepl-target-uses
  (is (identical? nc/shared (:nrepl-client (et/kind->target :project-nrepl)))))

;; -----------------------------------------------------------------------------
;; an earlier bug report: with Emacs absent, a clojure_eval with an
;; explicit port still went through the ICiderPort adapter (emacsclient) and
;; failed, though the nREPL on that port was healthy.
;; -----------------------------------------------------------------------------

(deftest clojure-eval-with-a-port-reaches-its-nrepl-with-no-editor
  (with-open [s (server/start-server :port 0)]
    (with-client [c {}]
      (let [listed (atom 0)
            target (assoc (et/->ProjectNreplTarget (constantly nil) (constantly nil))
                          :sessions-source (fn [] (swap! listed inc) nil)
                          :nrepl-client c)
            ctx    (bridge/make-context {:cwd "/tmp" :eval-target target :eval-report (constantly nil)})
            out    (:content (bridge/execute-tool-call
                              ctx {:id "c1" :function {:name "clojure_eval"
                                                       :arguments {:code "(+ 1 2)" :port (:port s)}}}))]
        (is (str/includes? out (str "[nREPL port " (:port s) " from the port argument, direct client]")) out)
        (is (str/ends-with? out "=> 3") out)
        (is (zero? @listed) "no session listing was asked for")
        (testing "nothing listening: the refusal names the port, not an editor"
          (let [port (free-port)
                out  (:content (bridge/execute-tool-call
                                ctx {:id "c2" :function {:name "clojure_eval"
                                                         :arguments {:code "1" :port port}}}))]
            (is (str/includes? out (str "nREPL on port " port " (from the port argument): connection refused on port " port)) out)
            (is (not (str/includes? out "emacsclient")))))))))
