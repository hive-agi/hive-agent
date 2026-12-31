(ns hive-agent.runtime.process-test
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.runtime.process :as process]
            [hive-agent.runtime.rpc :as rpc]
            [hive-agent.runtime.kimi :as kimi])
  (:import [java.io PipedInputStream PipedOutputStream
            ByteArrayInputStream ByteArrayOutputStream]))

(defrecord LauncherStub [calls child]
  process/IProcessLauncher
  (launch-process! [_ plan]
    (swap! calls conj {:thread (Thread/currentThread) :plan plan})
    child))

(defn child-stub []
  (let [exited (promise)
        stdout (PipedInputStream.)
        writer (PipedOutputStream. stdout)
        destroyed (atom false)
        child (proxy [Process] []
                (getInputStream [] stdout)
                (getOutputStream [] (ByteArrayOutputStream.))
                (getErrorStream [] (ByteArrayInputStream. (byte-array 0)))
                (waitFor [] @exited)
                (exitValue [] (if (realized? exited) @exited
                                 (throw (IllegalThreadStateException.))))
                (destroy [] (reset! destroyed true)
                  (deliver exited 0)
                  (try (.close writer) (catch Exception _))))]
    {:child child :destroyed destroyed :exited exited :writer writer}))

(deftest provider-codec-uses-owned-process
  (let [{:keys [child exited destroyed]} (child-stub)
        calls (atom [])
        connected (atom [])
        client (Object.)
        callbacks {:on-event identity}
        actual (process/connect-owned!
                 (->LauncherStub calls child) {:argv ["stub"]} callbacks
                 (fn [p handlers]
                   (swap! connected conj [p handlers (Thread/currentThread)])
                   client))]
    (try
      (is (identical? client actual))
      (is (= [[child callbacks (:thread (first @calls))]] @connected))
      (is (.isAlive ^Thread (:thread (first @calls))))
      (is (not @destroyed))
      (finally
        (deliver exited 0)
        (.join ^Thread (:thread (first @calls)) 1000)))
    (is @destroyed)))

(deftest provider-codec-failure-releases-child
  (let [{:keys [child destroyed]} (child-stub)
        calls (atom [])]
    (is (thrown-with-msg?
          clojure.lang.ExceptionInfo #"Native runtime launch did not complete"
          (process/connect-owned!
            (->LauncherStub calls child) {} {}
            (fn [_ _] (throw (ex-info "private provider failure" {}))))))
    (.join ^Thread (:thread (first @calls)) 1000)
    (is @destroyed)
    (is (not (.isAlive ^Thread (:thread (first @calls)))))))

(deftest process-exit-drains-buffered-replies
  (let [{:keys [child exited writer]} (child-stub)
        calls (atom [])
        entered (promise)
        release (promise)
        client (process/connect-owned!
                 (->LauncherStub calls child) {}
                 {:on-notification (fn [_] (deliver entered true) @release)})
        id (:ok (rpc/send-request! client "prompt" {}))]
    (try
      (.write writer (.getBytes
                       (str "{\"jsonrpc\":\"2.0\",\"method\":\"update\",\"params\":{}}\n"
                            "{\"jsonrpc\":\"2.0\",\"id\":" id
                            ",\"result\":{\"done\":true}}\n")
                       java.nio.charset.StandardCharsets/UTF_8))
      (.flush writer)
      (is (= true (deref entered 1000 false)))
      (deliver exited 0)
      (.join ^Thread (:thread (first @calls)) 1000)
      (is (not (.isAlive ^Thread (:thread (first @calls)))))
      (deliver release true)
      (is (= {:ok {:done true}} (rpc/await-response client id 1000)))
      (finally (deliver release true) (rpc/close! client)))))

(deftest native-process-outlives-submitting-thread
  (let [{:keys [child destroyed]} (child-stub)
        calls (atom [])
        launcher (->LauncherStub calls child)
        client (process/connect-owned! launcher {:argv ["stub"]} {})]
    (try
      (let [owner (:thread (first @calls))]
        (is (not= (Thread/currentThread) owner))
        (is (.isAlive ^Thread owner))
        (is (not @destroyed))
        (rpc/close! client)
        (.join ^Thread owner 1000)
        (is @destroyed)
        (is (not (.isAlive ^Thread owner))))
      (finally (rpc/close! client)))))

(deftest kimi-launches-through-port-with-isolation
  (let [{:keys [child]} (child-stub)
        calls (atom [])
        profile (kimi/prepare-profile!)
        client (kimi/start! (->LauncherStub calls child)
                            {:binary "/native/kimi" :profile profile
                             :oauth "/native/oauth" :credentials "/native/credentials"
                             :workspace "/projects/owned" :home "/home/operator"}
                            {})]
    (try
      (let [plan (:plan (first @calls))
            triples (set (partition 3 1 (:argv plan)))]
        (is (= "/usr/bin/bwrap" (first (:argv plan))))
        (is (contains? triples ["--tmpfs" "/home" "--tmpfs"]))
        (is (contains? triples ["--ro-bind" "/projects/owned" "/tmp/hive-workspace"]))
        (is (contains? triples ["--bind" "/native/oauth" "/tmp/hive-runtime/oauth"]))
        (is (contains? triples ["--bind" "/native/credentials" "/tmp/hive-runtime/credentials"]))
        (is (not-any? #{"OPENAI_API_KEY" "ANTHROPIC_API_KEY" "KIMI_API_KEY"
                        "KIMI_CODE_CUSTOM_HEADERS" "LD_PRELOAD"}
                      (:environment-keys plan))))
      (finally
        (rpc/close! client)
        (doseq [f (reverse (file-seq (java.io.File. ^String profile)))] (.delete ^java.io.File f))))))

(deftest invalid-launch-does-not-reach-process-port
  (let [calls (atom [])
        launcher (->LauncherStub calls nil)]
    (is (thrown? clojure.lang.ExceptionInfo (kimi/start! launcher {:binary "relative"} {})))
    (is (empty? @calls))))
