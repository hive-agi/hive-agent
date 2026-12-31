(ns hive-agent.runtime.archive
  "Private, exclusively allocated native-run transcript partitions."
  (:require [hive-agent.loop.transcript.store :as store]
            [hive-agent.loop.transcript.datalevin-store :as datalevin]
            [hive-dsl.result :as result]
            [hive-agent.runtime.checkpoint :as checkpoint])
  (:import [java.nio.file Files Paths Path LinkOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(defn identity? [id]
  (and (string? id) (boolean (re-matches #"[A-Za-z0-9][A-Za-z0-9_.-]{0,127}" id))))

(defn private-root! [directory]
  (let [root (Paths/get directory (make-array String 0))
        mode (PosixFilePermissions/fromString "rwx------")]
    (when-not (.isAbsolute root)
      (throw (ex-info "Archive root must be absolute." {})))
    (Files/createDirectories root
      (into-array FileAttribute [(PosixFilePermissions/asFileAttribute mode)]))
    (when-not (and (not (Files/isSymbolicLink root))
                   (= mode (Files/getPosixFilePermissions root (make-array LinkOption 0))))
      (throw (ex-info "Archive root must be private." {})))
    root))

(defn partition [root id]
  (when-not (identity? id)
    (throw (ex-info "Invalid transcript identity." {})))
  (.resolve ^Path root ^String id))

(defn create-store!
  "An atomic directory claim survives cleanup and restart. Never reopen for writing.
   Failed allocation/open retains the claim; ambiguous starts cannot overwrite history."
  [root id]
  (try
    (let [path (partition root id)]
      (Files/createDirectory path
        (into-array FileAttribute
          [(PosixFilePermissions/asFileAttribute
             (PosixFilePermissions/fromString "rwx------"))]))
      (datalevin/make-store {:agent-id id :dir (str path)}))
    (catch Exception _ (result/err :archive/allocation-failed))))

(defn- readable-partition?
  "True when PATH is a claimed transcript partition this process may open:
   a real (non-symlink) directory carrying the private rwx------ mode."
  [path]
  (boolean (and (Files/isDirectory path (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
                (= (PosixFilePermissions/fromString "rwx------")
                   (Files/getPosixFilePermissions path (make-array LinkOption 0))))))

(defn- unavailable
  "The typed failure for a partition that is not a private rwx------ directory."
  [agent-id path]
  (result/err :archive/unavailable
              {:agent-id agent-id
               :cause (str "partition is not a private rwx------ directory: " path)}))

(defn- open-store
  "Result<ITranscriptStore> over the partition directory PATH, or a typed
   :archive/allocation-failed whose :cause is the store's own Result."
  [agent-id path]
  (let [opened (datalevin/make-store {:agent-id agent-id :dir (str path)})]
    (if (:ok opened)
      opened
      (result/err :archive/allocation-failed {:agent-id agent-id :cause opened}))))

(defn- rows-from
  "The projected rows of an open READER from CURSOR, at most LIMIT, or a typed
   :archive/read-failed whose :cause is the store's reply."
  [agent-id reader cursor limit]
  (let [reply (store/transcript-since reader cursor)]
    (if-let [entries (:ok reply)]
      (result/ok
        (mapv #(select-keys % [:transcript/turn :transcript/role
                               :transcript/content :transcript/timestamp])
              (take limit entries)))
      (result/err :archive/read-failed {:agent-id agent-id :cause reply}))))

(defn- read-open
  "Read CURSOR's rows out of the Result OP-OPENED holds, closing the store it
   opened on the way out. A store that would not open answers its own typed
   failure unchanged."
  [opened agent-id cursor limit]
  (if-let [reader (:ok opened)]
    (try (rows-from agent-id reader cursor limit)
         (finally (store/close! reader)))
    opened))

(defn- read-rows
  "Rows of the private partition at ROOT/AGENT-ID from CURSOR, at most LIMIT.
   Typed failures: :archive/unavailable (bad partition), :archive/allocation-failed
   (store would not open, :cause the store Result), :archive/read-failed
   (:cause the error)."
  [root agent-id cursor limit]
  (try
    (let [path (partition root agent-id)]
      (if-not (readable-partition? path)
        (unavailable agent-id path)
        (read-open (open-store agent-id path) agent-id cursor limit)))
    (catch Exception e
      (result/err :archive/read-failed
                  {:agent-id agent-id :cause (ex-message e)}))))

(defn read-transcript
  "Read a claimed partition through the existing store port; never create a
   missing one. See `read-rows` for the typed failures: :archive/invalid-request
   here, and :archive/unavailable / :archive/allocation-failed /
   :archive/read-failed from the read itself. A caller that only branches on
   :ok/:error is unaffected."
  [root {:keys [agent-id cursor limit] :as request}]
  (if-not (and (= #{:agent-id :cursor :limit} (set (keys request)))
               (identity? agent-id)
               (= #{:turn} (set (keys cursor)))
               (integer? (:turn cursor)) (<= 0 (:turn cursor) Long/MAX_VALUE)
               (integer? limit) (<= 1 limit 100))
    (result/err :archive/invalid-request)
    (read-rows root agent-id cursor limit)))

(defn ports [directory]
  (let [root (private-root! directory)]
    {:store-factory (partial create-store! root)
     :reader (partial read-transcript root)
     :checkpoint (checkpoint/->FileCheckpoint root)}))
