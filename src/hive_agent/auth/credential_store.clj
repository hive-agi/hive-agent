;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.credential-store
  "Credential persistence layer for OAuth tokens.

   Extracted from hive-agent.auth.oauth to isolate disk IO, permission
   management, and cache validation behind a protocol (ICredentialStore).

   Key guarantees (fixing smell #7 in plans/drone-refactor-2026-04-13.edn):

   (a) ATOMIC PERMISSIONS — Files/setPosixFilePermissions with
       PosixFilePermissions/fromString \"rw-------\" replaces the 4-call
       (setReadable false/true, setWritable false/true) sequence in the
       legacy oauth.clj write path. That sequence had a race window
       where another process could open the file between the world-read
       drop and the owner-read add. The POSIX call is one syscall.

   (b) SUPERVISED IO — disk writes run on a bounded hive-weave IO pool
       (named, daemon threads, CallerRunsPolicy backpressure) and are
       wrapped in hive-weave.safe/safe-future-call so a disk failure
       surfaces as a hive-dsl.result Err instead of a silently-eaten
       future exception. Replaces the fire-and-forget `(future ...)` in
       oauth.clj line 122.

   (c) VALIDATED CACHE — the in-memory token cache is wrapped in a
       hive-dsl.bounded-atom (max-entries 1) and every write goes
       through a spec validator (::credentials). A malformed token map
       cannot be committed to the cache; `save!` returns an Err.

   Public protocol:

     (read     store)       => Result<creds | nil>
     (save!    store creds) => Result<creds>
     (clear!   store)       => Result<nil>

   The `FileCredentialStore` implementation honors the CLAUDE_CONFIG_DIR
   env var / ~/.claude default, matching legacy read-credentials."
  (:refer-clojure :exclude [read])
  (:require [clojure.data.json :as json]
            [clojure.spec.alpha :as s]
            [hive-dsl.bounded-atom :as batom]
            [hive-dsl.result :as r :refer [rescue]]
            [hive-weave.pool :as pool]
            [hive-weave.safe :as safe]
            [hive-weave.gate :as gate]
            [hive-agent.reload-safe :as reload-safe]
            [malli.core :as m]
            [hive-agent.auth.schema :as as])
  (:import [java.io File]
           [java.nio.file Files LinkOption Path Paths]
           [java.nio.file.attribute PosixFilePermissions]))

;; =============================================================================
;; Spec — credential shape
;; =============================================================================

(s/def ::accessToken string?)
(s/def ::refreshToken (s/nilable string?))
(s/def ::expiresAt (s/nilable int?))
(s/def ::scopes (s/nilable (s/coll-of string?)))
(s/def ::subscriptionType (s/nilable string?))
(s/def ::rateLimitTier (s/nilable string?))
(s/def ::hasExtraUsageEnabled (s/nilable boolean?))
(s/def ::organizationUuid (s/nilable string?))
(s/def ::accountUuid (s/nilable string?))
(s/def ::emailAddress (s/nilable string?))

(s/def ::credentials
  (s/keys :req-un [::accessToken]
          :opt-un [::refreshToken ::expiresAt ::scopes
                   ::subscriptionType ::rateLimitTier
                   ::hasExtraUsageEnabled ::organizationUuid
                   ::accountUuid ::emailAddress]))

(defn valid-credentials?
  "Predicate: true if x is nil or conforms to ::credentials."
  [x]
  (or (nil? x) (s/valid? ::credentials x)))

(m/=> valid-credentials? [:=> [:cat :any] :boolean])

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol ICredentialStore
  "Abstract credential persistence. All ops return hive-dsl.result values."
  (read [this]
    "Return Result<creds | nil>. Never throws.")
  (save! [this creds]
    "Validate and persist creds. Returns Result<creds> or Err on validation /
     disk failure. Caches in-memory first, then supervises disk write.")
  (clear! [this]
    "Clear in-memory cache. Disk is left intact. Returns Result<nil>.")
  (wipe! [this]
    "Cache + disk purge. Removes the :claudeAiOauth section from the
     on-disk credentials file (preserving sibling keys — matches
     claw-code's namespaced-keys-in-credentials.json convention) and
     clears the in-memory cache. Returns Result<nil>. Idempotent: a
     missing file or absent :claudeAiOauth key still returns ok."))

;; =============================================================================
;; Paths
;; =============================================================================

(defn default-credentials-path
  "Resolve credentials path from CLAUDE_CONFIG_DIR or ~/.claude/.credentials.json.
   Matches legacy hive-agent.auth.oauth behavior."
  ^String []
  (let [config-dir (or (System/getenv "CLAUDE_CONFIG_DIR")
                       (str (System/getProperty "user.home") "/.claude"))]
    (str config-dir "/.credentials.json")))

(m/=> default-credentials-path [:=> [:cat] :string])

;; =============================================================================
;; POSIX permission helpers — atomic syscall path
;; =============================================================================

(def ^:private owner-rw-perms
  "PosixFilePermissions set rw------- (owner read+write only)."
  (PosixFilePermissions/fromString "rw-------"))

(defn- to-path
  ^Path [^String p]
  (Paths/get p (into-array String [])))

(m/=> to-path
  [:=> [:cat :string]
   [:fn {:gen/schema :nil :gen/fmap (fn [_] (to-path "/tmp"))} #(instance? Path %)]])

(defn apply-owner-only-perms!
  "Atomically set the file at `path` to POSIX rw------- (owner-only).

   Single-syscall replacement for the 4-call setReadable/setWritable dance
   in legacy oauth.clj:51-63 that left a race window during which another
   process could open the file with world-readable permissions.

   Returns hive-dsl.result value: Ok on success, Err on failure
   (e.g. non-POSIX filesystem)."
  [^String path]
  (rescue (r/err :credential-store/chmod-failed {:path path})
    (Files/setPosixFilePermissions (to-path path) owner-rw-perms)
    (r/ok path)))

(def PathResult
  "Ok the path written, or an Err naming it."
  [:or [:map [:ok :string]] [:map [:error :keyword] [:path :string]]])

(m/=> apply-owner-only-perms! [:=> [:cat :string] PathResult])

(defn current-perms
  "Return current POSIX permissions string (e.g. \"rw-------\") for path,
   or nil if filesystem is not POSIX. For diagnostics and tests."
  [^String path]
  (rescue nil
    (PosixFilePermissions/toString
     (Files/getPosixFilePermissions (to-path path)
                                    (into-array LinkOption [])))))

(m/=> current-perms
  ;; a POSIX permission string such as "rw-------"
  [:=> [:cat :string] [:maybe [:string {:min 9 :max 9}]]])

;; =============================================================================
;; IO pool — bounded, supervised disk IO
;; =============================================================================

(defonce ^:private io-pool
  ;; Writing a credentials file is blocking IO, so the thread is the only thing
  ;; this executor rations: virtual threads where the JVM has them, a bounded
  ;; pool of platform threads otherwise. The invariant that actually matters
  ;; here (one writer at a time) is NOT this executor's job; it is `write-gate`
  ;; below. A pool sized 2 used to stand in for both, which bounded nothing
  ;; useful and serialised nothing at all: two threads could read-modify-write
  ;; the same file and one merge would win.
  (delay (pool/io-executor {:name "hive-agent-credential-io"
                            :fallback-size 4})))

(defn- io-pool!
  "Realize and return the shared IO pool."
  []
  @io-pool)

(m/=> io-pool!
  [:=> [:cat] [:fn {:gen/schema :nil :gen/fmap (fn [_] (io-pool!))}
               #(instance? java.util.concurrent.ExecutorService %)]])

(def ^:private default-io-timeout-ms
  "Max wait for a credentials disk write before surfacing a timeout Err."
  5000)

(defonce ^:private write-gate
  ;; One permit, because there is one credentials file and every mutation is a
  ;; read-modify-write of it: load the JSON, replace :claudeAiOauth, write the
  ;; whole document back. Two of those interleaved lose whichever sibling key
  ;; the loser read before the winner wrote.
  ;;
  ;; A gate says that. A pool size only implies it, and implies it wrongly the
  ;; moment somebody tunes the pool for throughput, which is exactly the knob a
  ;; pool invites you to turn.
  (delay (gate/gate {:name "credential-store/write"
                     :permits 1
                     :timeout-ms default-io-timeout-ms})))

(defn- serialised-io!
  "Run `f` on the IO executor, one caller at a time, inside the IO budget.

   Three Results meet here and only one may leave: `safe-future-call`'s (did it
   finish in time), the gate's (did it get the permit), and `f`'s own (did the
   disk cooperate). Flattening them is the whole job of this function, so no
   caller has to know how deep its Err was born."
  [label f]
  (let [res (safe/safe-future-call {:timeout-ms default-io-timeout-ms
                                    :name       label
                                    :pool       (io-pool!)}
                                   #(gate/gate-run @write-gate f))]
    (if (r/ok? res)
      (let [gated (:ok res)]
        (if (r/ok? gated) (:ok gated) gated))
      res)))

(m/=> serialised-io! [:=> [:cat :string as/Fn] :any])

;; =============================================================================
;; Cache — bounded-atom with spec validator
;; =============================================================================

(defn- make-cache
  "Construct a bounded-atom cache of capacity 1 holding the current
   credentials under key :current. TTL nil — we rely on the OAuth
   expiry check in the caller."
  []
  (batom/bounded-atom {:name "hive-agent.oauth.token-cache"
                       :max-entries 1
                       :eviction-policy :lru}))

(def Cache
  "The bounded-atom the store caches its one entry in."
  [:map [:atom :any] [:name :string] [:opts :map]])

(m/=> make-cache [:=> [:cat] Cache])

(defn- cache-get [cache]
  (batom/bget cache :current))

(m/=> cache-get [:=> [:cat Cache] :any])

(defn- cache-put! [cache creds]
  (batom/bput! cache :current creds))

(m/=> cache-put! [:=> [:cat Cache :any] :map])

(defn- cache-clear! [cache]
  (batom/bclear! cache))

(m/=> cache-clear! [:=> [:cat Cache] :any])

;; =============================================================================
;; Disk IO — read/write helpers
;; =============================================================================

(defprotocol ICredentialFile
  "The credentials file as the store sees it. A port, so a test swaps the
   file's content and stamp in memory without touching the disk."
  (file-stamp [this path]
    "{:mtime epoch-ms :size bytes} of the file at `path`, or nil when absent.")
  (file-content [this path]
    "The file's text, or nil when absent."))

(defrecord DiskCredentialFile []
  ICredentialFile
  (file-stamp [_ path]
    (let [f (File. ^String path)]
      (when (.exists f) {:mtime (.lastModified f) :size (.length f)})))
  (file-content [_ path]
    (let [f (File. ^String path)]
      (when (.exists f) (slurp f)))))

(defn content-hash
  "Hex SHA-256 of `s`, or nil. Pure. Lets the cache tell a rewritten file
   from a touched one, and lets logs name a token without carrying it."
  [^String s]
  (when (string? s)
    (let [md (java.security.MessageDigest/getInstance "SHA-256")]
      (apply str (map #(format "%02x" (bit-and % 0xff))
                      (.digest md (.getBytes s "UTF-8")))))))

(m/=> content-hash [:=> [:cat :any] [:maybe as/Hex64]])

(defn- read-file-json
  "Blocking read through `file-port`. Returns Result<{:creds :stamp :hash}>:
   the :claudeAiOauth section, the stamp it was read under and the content
   hash. An absent file reads as {:creds nil :stamp nil :hash nil}."
  [file-port ^String path]
  (rescue (r/err :credential-store/read-failed {:path path})
    (let [stamp (file-stamp file-port path)
          text  (when stamp (file-content file-port path))]
      (r/ok {:creds (when text (:claudeAiOauth (json/read-str text :key-fn keyword)))
             :stamp stamp
             :hash  (content-hash text)}))))

(def FilePort
  "An ICredentialFile implementation."
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (->DiskCredentialFile))}
   #(satisfies? ICredentialFile %)])

(def Stamp
  "A file stamp, or nil for an absent file."
  [:maybe [:map [:mtime :int] [:size :int]]])

(def Entry
  "What a read of the file yields and the cache keeps."
  [:map [:creds [:maybe as/StoredCredentials]] [:stamp Stamp] [:hash [:maybe as/Hex64]]])

(m/=> read-file-json
  [:=> [:cat FilePort :string]
   [:or [:map [:ok Entry]] [:map [:error [:= :credential-store/read-failed]] [:path :string]]]])

(defn- write-file-json!
  "Blocking disk write with atomic owner-only permissions. Returns Result<path>.

   Merges into any existing JSON at `path` under :claudeAiOauth so that
   sibling keys (other tools sharing the credentials file) are preserved."
  [^String path oauth-data]
  (rescue (r/err :credential-store/write-failed {:path path})
    (let [f (File. path)
          existing (rescue {} (json/read-str (slurp f) :key-fn keyword))
          updated (assoc existing :claudeAiOauth oauth-data)]
      (spit path (json/write-str updated))
      (apply-owner-only-perms! path)
      (r/ok path))))

(m/=> write-file-json! [:=> [:cat :string :any] PathResult])

(defn- wipe-file-json!
  "Blocking disk wipe — remove the :claudeAiOauth key from the JSON at
   `path`, preserving sibling keys. If the file doesn't exist or has
   no :claudeAiOauth, treat as already-wiped (ok). Reapplies POSIX
   owner-only perms after the rewrite."
  [^String path]
  (rescue (r/err :credential-store/wipe-failed {:path path})
    (let [f (File. path)]
      (if-not (.exists f)
        (r/ok path)
        (let [existing (rescue {} (json/read-str (slurp f) :key-fn keyword))
              updated  (dissoc existing :claudeAiOauth)]
          (spit path (json/write-str updated))
          (apply-owner-only-perms! path)
          (r/ok path))))))

(m/=> wipe-file-json! [:=> [:cat :string] PathResult])

(defn- supervised-write!
  "Dispatch write-file-json! onto the IO executor, serialised against every
   other mutation of the same file. Returns Result<path> (Ok path | Err)."
  [^String path oauth-data]
  (serialised-io! "credential-store/write"
                  #(write-file-json! path oauth-data)))

(m/=> supervised-write! [:=> [:cat :string :any] as/AnyResult])

(defn- supervised-wipe!
  "Dispatch wipe-file-json! onto the IO executor. Same serialisation as
   supervised-write!: a wipe racing a save is the same lost-update as two
   saves, so both hold the one permit."
  [^String path]
  (serialised-io! "credential-store/wipe"
                  #(wipe-file-json! path)))

(m/=> supervised-wipe! [:=> [:cat :string] as/AnyResult])

;; =============================================================================
;; FileCredentialStore — default implementation
;; =============================================================================

(defn cached-entry-current?
  "True when a cache `entry` ({:creds :stamp :hash}) still describes the file
   whose stamp is now `stamp`. Pure. A nil entry, a changed stamp or a file
   that vanished all mean re-read."
  [entry stamp]
  (boolean (and entry (some? stamp) (= stamp (:stamp entry)))))

(m/=> cached-entry-current? [:=> [:cat [:maybe :map] :any] :boolean])

(defn- reload-entry
  "The cache entry after re-reading the file: the cached creds survive when
   the content hash is unchanged (a touch), otherwise the file's creds win.
   Returns Result<entry>."
  [file-port path cached]
  (let [res (read-file-json file-port path)]
    (if (r/err? res)
      res
      (let [{:keys [hash] :as fresh} (:ok res)]
        (r/ok (if (and cached (some? hash) (= hash (:hash cached)))
                (assoc cached :stamp (:stamp fresh))
                fresh))))))

(m/=> reload-entry
  [:=> [:cat FilePort :string [:maybe :map]]
   [:or [:map [:ok :map]] [:map [:error [:= :credential-store/read-failed]] [:path :string]]]])

(defrecord FileCredentialStore [^String path cache file-port]
  ICredentialStore
  (read [_]
    ;; Freshness: the cache is keyed on the file's stamp (mtime + size) and
    ;; content hash, so a credentials file another tool rewrote (Claude Code
    ;; /login, an account switch) is picked up on the next read with no
    ;; explicit invalidate. One stat per read; a re-read only on change.
    (let [cached (cache-get cache)
          stamp  (rescue ::stat-failed (file-stamp file-port path))]
      (cond
        (and cached (= ::stat-failed stamp))   (r/ok (:creds cached))
        (cached-entry-current? cached stamp)   (r/ok (:creds cached))
        :else
        (let [res (reload-entry file-port path cached)]
          (if (r/err? res)
            (if cached (r/ok (:creds cached)) res)
            (let [entry (:ok res)]
              (if (:creds entry)
                (cache-put! cache entry)
                (cache-clear! cache))
              (r/ok (:creds entry))))))))

  (save! [_ creds]
    (cond
      (nil? creds)
      (r/err :credential-store/invalid-credentials
             {:reason "save! called with nil — use clear! instead"})

      (not (valid-credentials? creds))
      (r/err :credential-store/invalid-credentials
             {:problems (s/explain-data ::credentials creds)})

      :else
      (do
        (cache-put! cache {:creds creds :stamp ::pending :hash nil})
        (let [write-res (supervised-write! path creds)]
          ;; Stamp the entry with the file as it now stands, so our own write
          ;; does not read back as a foreign change. A failed write stamps the
          ;; untouched file: the in-memory creds win until the file changes.
          (cache-put! cache {:creds creds
                             :stamp (rescue nil (file-stamp file-port path))
                             :hash  nil})
          (if (r/ok? write-res)
            (r/ok creds)
            write-res)))))

  (clear! [_]
    (cache-clear! cache)
    (r/ok nil))

  (wipe! [_]
    (cache-clear! cache)
    (let [wipe-res (supervised-wipe! path)]
      (if (r/ok? wipe-res)
        (r/ok nil)
        wipe-res))))

(defn file-credential-store
  "Construct a FileCredentialStore.

   Options:
     :path      — credentials file (default: CLAUDE_CONFIG_DIR/.credentials.json
                  or ~/.claude/.credentials.json)
     :file-port — ICredentialFile (default DiskCredentialFile); tests pass an
                  in-memory one to change the file without touching the disk"
  ([] (file-credential-store {}))
  ([{:keys [path file-port]}]
   (->FileCredentialStore (or path (default-credentials-path))
                          (make-cache)
                          (or file-port (->DiskCredentialFile)))))

(def Store
  "An ICredentialStore implementation."
  [:fn {:gen/schema :nil :gen/fmap (fn [_] (file-credential-store {:path "/nonexistent/creds.json"}))}
   #(satisfies? ICredentialStore %)])

(m/=> file-credential-store
  [:function
   [:=> [:cat] Store]
   [:=> [:cat [:map [:path {:optional true} [:maybe :string]]
               [:file-port {:optional true} [:maybe FilePort]]]]
    Store]])

;; =============================================================================
;; Default store — singleton used by hive-agent.auth.oauth
;; =============================================================================

(defonce ^:private default-store-ref (atom nil))

(defn default-store
  "Return the process-global FileCredentialStore, creating it lazily and
   rebuilding it after a reload of this ns."
  []
  (reload-safe/current! default-store-ref ICredentialStore
                        (fn [_] (file-credential-store))))

(m/=> default-store [:=> [:cat] Store])

(defn reset-default-store!
  "Reinitialize the default store — used by tests. Returns the new store."
  []
  (reset! default-store-ref (file-credential-store)))

(m/=> reset-default-store! [:=> [:cat] Store])
