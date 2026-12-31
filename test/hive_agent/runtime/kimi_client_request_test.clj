(ns hive-agent.runtime.kimi-client-request-test
  "What a Kimi run hears back when it asks the client to act: every reply is a
   JSON-RPC reply body, and the frame on the wire carries it under :result."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-agent.runtime.kimi-driver :as kimi-driver]
            [hive-agent.runtime.rpc :as rpc])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream
            PipedInputStream PipedOutputStream]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-workspace []
  (str (Files/createTempDirectory "kimi-ws-" (make-array FileAttribute 0))))

(defn- delete-tree! [dir]
  (doseq [f (reverse (file-seq (io/file dir)))] (.delete ^java.io.File f)))

(defn- reply-body? [reply]
  (= 1 (count (filter #(contains? reply %) [:result :error]))))

(deftest every-client-reply-is-a-json-rpc-reply-body
  (let [ws (temp-workspace)
        answer (partial kimi-driver/client-request :read-write ws)]
    (try
      (spit (io/file ws "a.txt") "hello")
      (let [read  (answer {:method "fs/read_text_file" :params {:path "/tmp/hive-workspace/a.txt"}})
            write (answer {:method "fs/write_text_file" :params {:path "/tmp/hive-workspace/b.txt" :content "new"}})
            allow (answer {:method "session/request_permission"
                           :params {:options [{:optionId "ok" :kind "allow_once"}]}})
            out   (answer {:method "fs/read_text_file" :params {:path "/etc/passwd"}})]
        (is (every? reply-body? [read write allow out (rpc/deny-request {:method "x"})]))
        (is (= {:result {:content "hello"}} read))
        (is (= {:result {}} write))
        (is (= "new" (slurp (io/file ws "b.txt"))))
        (is (= {:result {:outcome {:outcome "selected" :optionId "ok"}}} allow))
        (is (contains? out :error)))
      (finally (delete-tree! ws)))))

(defn- stub-process
  "A Process whose stdout is fed through WRITER and whose stdin lands in SINK."
  [^PipedInputStream stdout ^ByteArrayOutputStream sink]
  (proxy [Process] []
    (getInputStream [] stdout)
    (getOutputStream [] sink)
    (getErrorStream [] (ByteArrayInputStream. (byte-array 0)))
    (waitFor ([] 0) ([_ _] true))
    (exitValue [] 0)
    (destroy [])
    (destroyForcibly [] this)))

(deftest a-read-reply-reaches-the-wire-under-result
  (let [ws (temp-workspace)
        stdout (PipedInputStream.)
        feed (PipedOutputStream. stdout)
        sink (ByteArrayOutputStream.)
        client (rpc/connect-process!
                 (stub-process stdout sink)
                 {:on-request (partial kimi-driver/client-request :read-write ws)})]
    (try
      (spit (io/file ws "a.txt") "hello")
      (.write feed (.getBytes (str (json/write-str {:jsonrpc "2.0" :id 7
                                                    :method "fs/read_text_file"
                                                    :params {:path "/tmp/hive-workspace/a.txt"}})
                                   "\n")
                              "UTF-8"))
      (.flush feed)
      (let [frame (loop [n 0]
                    (let [s (.toString sink "UTF-8")]
                      (if (or (str/includes? s "\n") (> n 200)) s
                          (do (Thread/sleep 10) (recur (inc n))))))
            reply (json/read-str (first (str/split-lines frame)) :key-fn keyword)]
        (is (= 7 (:id reply)))
        (is (= {:content "hello"} (:result reply))))
      (finally
        (rpc/close! client)
        (.close feed)
        (delete-tree! ws)))))
