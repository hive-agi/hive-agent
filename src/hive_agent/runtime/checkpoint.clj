(ns hive-agent.runtime.checkpoint
  "Immutable completion records in already-claimed private transcript partitions."
  (:require [clojure.edn :as edn]
            [hive-agent.ports.run-control :as run]
            [hive-dsl.result :as result])
  (:import [java.nio.file Files Path LinkOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.nio.channels FileChannel]
           [java.nio ByteBuffer]))

(defprotocol IRunCheckpoint
  (save! [this agent-id completion] "Persist a closed run before terminal publication.")
  (read-completion [this agent-id] "Read completion without creating a partition."))

(defprotocol IRunSuccessor
  (claim-successor! [this parent-handle child-agent-id]
    "Atomically reserve the sole successor before execution. Never replay a claim.
     Return the saved native session only to the winning host-side caller."))

(defn identity? [value]
  (and (string? value) (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9_.-]{0,127}" value))))

(defn valid? [agent-id {:keys [handle status native-session] :as value}]
  (and (identity? agent-id)
       (map? value)
       (every? #{:handle :status :native-session :persona} (keys value))
       (or (not (contains? value :persona)) (map? (:persona value)))
       (run/valid-run-handle? handle)
       (= #{:run/id :run/adapter :run/transcript-ref} (set (keys handle)))
       (= agent-id (get-in handle [:run/transcript-ref :agent-id]))
       (run/valid-run-outcome? status)
       (run/terminal? status)
       (every? #{:run/state :run/cursor :run/final-cursor :run/error} (keys status))
       (= (:run/cursor status) (:run/final-cursor status))
       (<= 0 (get-in status [:run/final-cursor :turn]) Long/MAX_VALUE)
       (or (not (contains? value :native-session))
           (and (= :succeeded (:run/state status)) (string? native-session)
                (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9:_.-]{0,255}" native-session))))))

(defn partition [root agent-id]
  (when-not (identity? agent-id) (throw (ex-info "Invalid checkpoint identity." {})))
  (let [path (.resolve ^Path root ^String agent-id)]
    (when-not (and (Files/isDirectory path (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                   (= (PosixFilePermissions/fromString "rwx------")
                      (Files/getPosixFilePermissions path (make-array LinkOption 0))))
      (throw (ex-info "Private claimed partition required." {})))
    path))

(defn read-file [root agent-id]
  (let [path (.resolve ^Path (partition root agent-id) "completion.edn")]
    (when-not (and (Files/isRegularFile path (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                   (<= (Files/size path) 16384)
                   (= (PosixFilePermissions/fromString "rw-------")
                      (Files/getPosixFilePermissions path (make-array LinkOption 0))))
      (throw (ex-info "Completion unavailable." {})))
    (let [value (edn/read-string (slurp (str path)))]
      (when-not (valid? agent-id value) (throw (ex-info "Invalid completion." {})))
      value)))

(defn force-directory! [path]
  (with-open [channel (FileChannel/open ^Path path
                        (into-array StandardOpenOption [StandardOpenOption/READ]))]
    (.force channel true)))

(defn publish-new! [directory filename value]
  (let [bytes (.getBytes (pr-str value) java.nio.charset.StandardCharsets/UTF_8)]
    (when (> (alength bytes) 16384) (throw (ex-info "Record too large." {})))
    (let [temp (Files/createTempFile directory ".record-" ".tmp"
                 (into-array FileAttribute
                   [(PosixFilePermissions/asFileAttribute
                      (PosixFilePermissions/fromString "rw-------"))]))]
      (try
        (with-open [channel (FileChannel/open temp
                              (into-array StandardOpenOption [StandardOpenOption/WRITE]))]
          (let [buffer (ByteBuffer/wrap bytes)]
            (while (.hasRemaining buffer) (.write channel buffer)))
          (.force channel true))
        (Files/createLink (.resolve ^Path directory ^String filename) temp)
        (force-directory! directory)
        (finally (Files/deleteIfExists temp))))))

(defrecord FileCheckpoint [root]
  IRunCheckpoint
  (read-completion [_ agent-id]
    (try (result/ok (read-file root agent-id))
         (catch Exception _ (result/err :checkpoint/unavailable))))
  (save! [_ agent-id completion]
    (if-not (valid? agent-id completion)
      (result/err :checkpoint/invalid)
      (try
        (let [directory (partition root agent-id)
              target (.resolve ^Path directory "completion.edn")]
          (if (Files/exists target (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
            (if (= completion (read-file root agent-id))
              (do (force-directory! directory) (result/ok nil))
              (result/err :checkpoint/conflict))
            (do (publish-new! directory "completion.edn" completion) (result/ok nil))))
        (catch Exception _ (result/err :checkpoint/write-failed)))))
  IRunSuccessor
  (claim-successor! [_ parent-handle child-agent-id]
    (try
      (let [parent-id (get-in parent-handle [:run/transcript-ref :agent-id])
            saved (read-file root parent-id)]
        (when-not (and (= parent-handle (:handle saved))
                       (identity? child-agent-id) (not= parent-id child-agent-id)
                       (= :succeeded (get-in saved [:status :run/state]))
                       (:native-session saved))
          (throw (ex-info "Parent cannot be continued." {})))
        ;; A failed or ambiguous claim remains reserved, including after restart.
        (publish-new! (partition root parent-id) "successor.edn"
                      {:parent parent-handle :child-agent-id child-agent-id})
        (result/ok (:native-session saved)))
      (catch Exception _ (result/err :checkpoint/successor-unavailable)))))
