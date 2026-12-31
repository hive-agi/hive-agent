(ns hive-agent.loop.transcript.claude-code-ingest-test
  "Coordinator ingest on a SYNTHETIC JSONL fixture
   (test/resources/claude_code_ingest/synthetic-session.jsonl, written for
   this test; no real session file is ever read). Stores, cursors and the
   project tree live under a temp directory."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [hive-agent.loop.transcript.claude-code-confine :as confine]
            [hive-agent.tools.caller :as caller]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.transcript.claude-code-ingest :as ing]
            [hive-agent.loop.transcript.decorators :as decorators]
            [hive-agent.loop.transcript.store :as tstore]
            [hive-agent.transcript.mcp-tools :as tt]
            [hive-dsl.result :as r])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def fixture "test/resources/claude_code_ingest/synthetic-session.jsonl")
(def session "abcdef01-2345-6789-abcd-ef0123456789")

(defn- tmp [] (str (Files/createTempDirectory "cc-ingest" (make-array FileAttribute 0))))

(defn- lines [] (ing/read-lines fixture))

(defn- project-dir!
  "A temp project dir with a .hive-project.edn (optionally sealed)."
  [project-id & [enclave]]
  (let [d (tmp)]
    (spit (str d "/.hive-project.edn")
          (pr-str (cond-> {:project-id project-id} enclave (assoc :seal/enclave enclave))))
    d))

(defrecord MemStore [rows]
  tstore/ITranscriptStore
  (append-entry! [_ e] (swap! rows conj e) (r/ok e))
  (transcript-since [_ c] (r/ok (filterv #(> (:transcript/turn %) (:turn c)) @rows)))
  (query-by-agent [_ a] (r/ok (filterv #(= a (:transcript/agent-id %)) @rows)))
  (query-by-time-range [_ _ _] (r/ok @rows))
  (fork-from-cursor [_ _] (r/err :unsupported {}))
  (close! [_] (r/ok {:closed? true})))

(def own-caller
  "The coordinator whose session the fixture is."
  {:ling? false :caller-id "coordinator:abcdef01"})

(defn- write-session!
  "Write LS as `<session>.jsonl` into the projects sub-directory Claude Code
   derives from CWD, under a fresh temp projects root, every line's cwd and
   sessionId set to CWD and SID. Returns {:root :path}."
  ([ls cwd] (write-session! ls cwd session (tmp)))
  ([ls cwd sid root]
   (let [d    (str root "/" (confine/project-slug cwd))
         path (str d "/" sid ".jsonl")]
     (.mkdirs (java.io.File. d))
     (spit path (str/join "\n" (map #(json/write-str (cond-> % (contains? % :sessionId) (assoc :sessionId sid)
                                                             (contains? % :cwd) (assoc :cwd cwd)))
                                    ls)))
     {:root root :path path})))

(defn- run-ingest
  "Ingest the fixture lines (or LS), written as a real session file for CWD,
   into a fresh MemStore with explicit ports."
  [{:keys [ls cwd opted-in cursor-dir rows caller root]}]
  (let [rows (or rows (atom []))
        {:keys [path] :as w} (write-session! (or ls (lines)) cwd session (or root (tmp)))
        res  (ing/ingest! session path
                          {:caller        (or caller own-caller)
                           :projects-root (:root w)
                           :opted-in      opted-in
                           :cursor-dir    cursor-dir
                           :store-fn      (fn [_ _] (r/ok {:store (->MemStore rows) :opened? false}))})]
    {:res res :rows rows}))

;; =============================================================================
;; Mapping golden
;; =============================================================================

(deftest the-agent-id-is-coordinator-and-eight-hex
  (is (= "coordinator:abcdef01" (ing/session-agent-id session)))
  (is (nil? (ing/session-agent-id "xyz"))))

(deftest mapping-golden
  (let [{:keys [entries cursor skipped]} (ing/map-lines (lines))]
    (is (= [[:user 0 "Please list the files."]
            [:assistant 1 "Listing now."]
            [:tool 1 "a.txt\nb.txt"]
            [:assistant 2 "Now the env."]
            [:tool 2 ing/dropped-result-marker]
            [:assistant 3 ""]
            [:tool 3 ing/dropped-result-marker]
            [:assistant 4 "Done."]]
           (mapv (juxt :role :turn :content) entries))
        "one assistant entry per message.id, turn = its ordinal; tool and user rows carry the latest turn")
    (testing "tool calls and tool rows"
      (is (= [["tu_1" "Bash"]] (mapv (juxt :id :name) (:tool_calls (nth entries 1)))))
      (is (= {:tool-call-id "tu_1" :tool-name "Bash" :ok? true}
             (select-keys (nth entries 2) [:tool-call-id :tool-name :ok?])))
      (is (false? (:ok? (nth entries 6))) "is_error true -> ok? false"))
    (testing "skipped lines: permission-mode, attachment, api-request, data-flow-records, sidechain, system, file-history"
      (is (= 7 skipped)))
    (testing "timestamps come from the line"
      (is (= (.toEpochMilli (java.time.Instant/parse "2026-12-06T10:00:01.000Z"))
             (:timestamp (nth entries 1)))
          "the first line of the message.id"))
    (is (= {:last-uuid "a6" :turn 4 :last-message-id "msg_4" :calls {}} cursor))))

(deftest normalize-entry-keeps-the-line-timestamp
  (let [e (tstore/normalize-entry {:role "user" :content "x"} {:agent-id "a" :timestamp 42})]
    (is (= 42 (:transcript/timestamp e))))
  (is (= 7 (:transcript/timestamp (tstore/normalize-entry {:role "user" :content "x" :timestamp 7} {:agent-id "a"}))))
  (is (< 1000 (:transcript/timestamp (tstore/normalize-entry {:role "user" :content "x"} {:agent-id "a"})))
      "absent: the clock, as before"))

;; =============================================================================
;; Cursor resume
;; =============================================================================

(deftest a-resumed-ingest-continues-past-the-boundary
  (let [all   (lines)
        half  (vec (take-while #(not= "u3" (:uuid %)) all))
        first (ing/map-lines half)
        rest  (ing/map-lines all (:cursor first))
        whole (ing/map-lines all)]
    (is (= "a4" (get-in first [:cursor :last-uuid])))
    (is (= {"tu_2" {:name "Bash" :input {:command "printenv"}}} (get-in first [:cursor :calls]))
        "a call still unanswered at the boundary is carried in the cursor")
    (is (= (:entries whole) (into (:entries first) (:entries rest)))
        "two ingests split at a boundary equal one: no duplicate, no gap, turns continue")
    (is (= ing/dropped-result-marker (:content (clojure.core/first (:entries rest))))
        "the tool row after the boundary still knows its call was secret-bearing"))
  (testing "nothing new past the cursor ingests nothing"
    (let [c (:cursor (ing/map-lines (lines)))]
      (is (= [] (:entries (ing/map-lines (lines) c))))))
  (testing "a boundary not in the file ingests nothing and says so"
    (let [m (ing/map-lines (lines) {:last-uuid "nope" :turn 9})]
      (is (= [] (:entries m)))
      (is (false? (:boundary-found? m))))))

(deftest ingest-persists-the-cursor-and-resumes
  (let [dir   (project-dir! "synthetic-proj")
        cdir  (tmp)
        rows  (atom [])
        half  (vec (take-while #(not= "u3" (:uuid %)) (lines)))
        r1    (run-ingest {:ls half :cwd dir :opted-in #{"synthetic-proj"} :cursor-dir cdir :rows rows})
        r2    (run-ingest {:cwd dir :opted-in #{"synthetic-proj"} :cursor-dir cdir :rows rows})
        r3    (run-ingest {:cwd dir :opted-in #{"synthetic-proj"} :cursor-dir cdir :rows rows})]
    (is (= 4 (get-in r1 [:res :ok :ingested])))
    (is (= 4 (get-in r2 [:res :ok :ingested])))
    (is (= 0 (get-in r3 [:res :ok :ingested])) "a third run finds nothing new")
    (is (= 8 (count @rows)))
    (is (= "a6" (:last-uuid (ing/read-cursor cdir session))))
    (testing "stored entries are normalized: agent, project, line timestamps, turns"
      (is (every? #(= "coordinator:abcdef01" (:transcript/agent-id %)) @rows))
      (is (every? #(= "synthetic-proj" (:transcript/project-id %)) @rows))
      (is (= [0 1 1 2 2 3 3 4] (mapv :transcript/turn @rows))))))

;; =============================================================================
;; Privacy, rule by rule
;; =============================================================================

(deftest off-unless-the-project-is-opted-in
  (let [dir (project-dir! "synthetic-proj")]
    (is (= :ingest/not-opted-in (:error (:res (run-ingest {:cwd dir :opted-in #{} :cursor-dir (tmp)})))))
    (is (= :ingest/not-opted-in (:error (:res (run-ingest {:cwd dir :opted-in #{"other"} :cursor-dir (tmp)})))))
    (is (= :ingest/no-project (:error (:res (run-ingest {:cwd (tmp) :opted-in #{"synthetic-proj"} :cursor-dir (tmp)}))))
        "a directory with no project file is never ingested")
    (testing "the opt-in key: a vector or a CSV string of project ids"
      (is (= #{"a" "b"} (with-redefs [hive-agent.config/config-edn-value (fn [_] ["a" "b"])]
                          (ing/opted-in-projects))))
      (is (= #{"a" "b"} (with-redefs [hive-agent.config/config-edn-value (fn [_] "a, b")]
                          (ing/opted-in-projects)))))))

(deftest a-sealed-project-is-refused
  (let [dir  (project-dir! "sealed-proj" "secret")
        rows (atom [])
        {:keys [res]} (run-ingest {:cwd dir :opted-in #{"sealed-proj"} :cursor-dir (tmp) :rows rows})]
    (is (= :ingest/sealed-project (:error res)) "opted in, but sealed: refused")
    (is (empty? @rows) "nothing stored"))
  (testing "an enclave on an ancestor covers a child project"
    (let [parent (project-dir! "parent" "secret")
          child  (str parent "/child")]
      (.mkdirs (java.io.File. child))
      (spit (str child "/.hive-project.edn") (pr-str {:project-id "child"}))
      (is (= {:project-id "child" :enclave "secret" :dir child} (ing/project-of-dir child))))))

(deftest the-decorator-seam-refuses-a-coordinator-store-for-a-sealed-or-unlisted-project
  (is (some #{ing/decorator-id} (decorators/list-store-decorators)) "registered on load")
  (with-redefs [ing/opted-in-projects (constantly #{"open-proj" "sealed-proj"})
                ing/project-enclave   (fn [pid] (when (= pid "sealed-proj") "secret"))]
    (let [fold #(decorators/apply-store-decorators
                 [[ing/decorator-id ing/privacy-decorator]]
                 {:agent-id %1 :project-id %2 :store ::store})]
      (is (= {:ok ::store} (select-keys (fold "coordinator:abcdef01" "open-proj") [:ok])))
      (is (r/err? (fold "coordinator:abcdef01" "sealed-proj")))
      (is (r/err? (fold "coordinator:abcdef01" "unlisted")))
      (is (= {:ok ::store} (select-keys (fold "some-ling" "sealed-proj") [:ok]))
          "ling stores are not this decorator's business"))))

(deftest tool-arguments-are-redacted
  (let [{:keys [rows]} (run-ingest {:cwd (project-dir! "p") :opted-in #{"p"} :cursor-dir (tmp)})
        args (str/join " " (for [e @rows tc (:transcript/tool-calls e)] (:tool-call/arguments tc)))]
    (is (str/includes? args "\"command\":\"ls\""))
    (is (not (str/includes? args "SYNTHETICSECRET")) "the api_key value never lands")))

(deftest secret-bearing-tool-results-are-dropped
  (let [{:keys [rows]} (run-ingest {:cwd (project-dir! "p") :opted-in #{"p"} :cursor-dir (tmp)})
        all (pr-str @rows)]
    (is (not (str/includes? all "SYNTHETIC-ENV-SECRET")) "an env dump's output is dropped")
    (is (not (str/includes? all "PLAINTEXT-SEALED-SECRET")) "a cloak reveal's output is dropped")
    (is (str/includes? all "a.txt") "an ordinary result is kept"))
  (testing "the rules, case by case"
    (is (= :pass-store (ing/secret-call? {:name "Bash" :input {:command "pass show gitea/token"}})))
    (is (= :env-dump (ing/secret-call? {:name "Bash" :input {:command "env | sort"}})))
    (is (= :cloak (ing/secret-call? {:name "mcp__hive__cloak" :input {}})))
    (is (= :auth (ing/secret-call? {:name "mcp__hive__auth" :input {}})))
    (is (nil? (ing/secret-call? {:name "Bash" :input {:command "ls -la"}})))
    (is (nil? (ing/secret-call? {:name "Read" :input {:file_path "/x/src/core.clj"}})))))

(deftest thinking-is-dropped
  (let [{:keys [rows]} (run-ingest {:cwd (project-dir! "p") :opted-in #{"p"} :cursor-dir (tmp)})]
    (is (not (str/includes? (pr-str @rows) "SECRET-THOUGHT")))
    (is (every? #(nil? (:transcript/thinking %)) @rows))))

(deftest content-is-capped-like-every-entry
  (let [big  (apply str (repeat 15000 "y"))
        ls   [{:type "user" :uuid "b1" :sessionId session :cwd "x" :timestamp "2026-12-06T10:00:00Z" :message {:role "user" :content big}}]
        {:keys [rows]} (run-ingest {:ls ls :cwd (project-dir! "p") :opted-in #{"p"} :cursor-dir (tmp)})]
    (is (= 10000 (count (:transcript/content (first @rows)))))))

(deftest the-real-registry-path-stores-and-the-decorator-refuses
  (let [root (tmp)
        cdir (tmp)
        open (project-dir! "synthetic-proj")]
    (with-redefs [hive-agent.config/resolve-transcript-datalevin-root (constantly root)
                  hive-agent.config/resolve-transcript-backend        (constantly :datalevin)
                  ing/opted-in-projects                                (constantly #{"synthetic-proj"})
                  ing/project-enclave                                  (constantly nil)]
      (let [w   (write-session! (lines) open)
            res (ing/ingest! session (:path w) {:caller own-caller :projects-root (:root w) :cursor-dir cdir})]
        (is (= 8 (get-in res [:ok :ingested])) (pr-str res))
        (is (.isDirectory (java.io.File. (str root "/synthetic-proj/coordinator:abcdef01")))
            "the store is partitioned <root>/<project>/<agent>")
        (is (nil? ((requiring-resolve 'hive-agent.loop.transcript.handlers/get-store) "coordinator:abcdef01"))
            "a store the ingest opened is released")))
    (testing "the decorator refuses at the store seam even when the pre-check is bypassed"
      (with-redefs [hive-agent.config/resolve-transcript-datalevin-root (constantly root)
                    hive-agent.config/resolve-transcript-backend        (constantly :datalevin)
                    ing/opted-in-projects                                (constantly #{"synthetic-proj"})
                    ing/project-enclave                                  (constantly "secret")]
        (let [w   (write-session! (lines) open)
              res (ing/ingest! session (:path w) {:caller own-caller :projects-root (:root w)
                                             :cursor-dir (tmp) :enclave-fn (constantly nil)})]
          (is (= :ingest/store-refused (:error res)))
          (is (not (decorators/refused? "coordinator:abcdef01")) "the refusal is not sticky"))))))

(deftest the-ingest-command-validates-its-params
  (is (true? (:isError (tt/handle-transcript {:command "ingest"}))))
  (is (true? (:isError (tt/handle-transcript {:command "ingest" :session_id session}))))
  (testing "through the tool, with no request context, the caller is unknown: refused"
    (let [out (tt/handle-transcript {:command "ingest" :session_id session
                                     :transcript_path "/nonexistent/x.jsonl"})]
      (is (true? (:isError out)))
      (is (= :ingest/no-caller (:error (edn/read-string (:text out)))))))
  (testing "a ling's delegated call is refused through the tool"
    (let [out (binding [caller/*ling-id* "some-ling"]
                (tt/handle-transcript {:command "ingest" :session_id session :transcript_path fixture}))]
      (is (= :ingest/ling-caller (:error (edn/read-string (:text out))))))))

;; =============================================================================
;; B1: confinement of path, session and caller
;; =============================================================================

(defn- ingest-at
  "Ingest PATH as SID against projects ROOT with CALLER into a MemStore."
  [{:keys [sid path root caller opted-in]}]
  (let [rows (atom [])]
    {:rows rows
     :res  (ing/ingest! (or sid session) path
                        {:caller        (or caller own-caller)
                         :projects-root root
                         :opted-in      (or opted-in #{"p"})
                         :cursor-dir    (tmp)
                         :store-fn      (fn [_ _] (r/ok {:store (->MemStore rows) :opened? false}))})}))

(deftest scenario-1-a-read-escape-is-refused
  (let [proj (project-dir! "p")
        {:keys [root]} (write-session! (lines) proj)
        outside (str (tmp) "/" session ".jsonl")]
    (spit outside (slurp fixture))
    (testing "a session-named file outside the projects directory"
      (let [{:keys [res rows]} (ingest-at {:path outside :root root})]
        (is (= :ingest/outside-projects-dir (:error res)))
        (is (empty? @rows))))
    (testing "a path that climbs out with .."
      (is (= :ingest/outside-projects-dir
             (:error (:res (ingest-at {:path (str root "/../" (.getName (.getParentFile (java.io.File. ^String outside)))
                                                  "/" session ".jsonl")
                                       :root root}))))))
    (testing "any other file is refused by name"
      (let [other (str root "/" (confine/project-slug proj) "/notes.jsonl")]
        (spit other (slurp fixture))
        (is (= :ingest/name-mismatch (:error (:res (ingest-at {:path other :root root})))))))
    (testing "a subagent file one level deeper is not a session file"
      (let [d (str root "/" (confine/project-slug proj) "/" session "/subagents")]
        (.mkdirs (java.io.File. d))
        (spit (str d "/" session ".jsonl") (slurp fixture))
        (is (= :ingest/not-a-session-file
               (:error (:res (ingest-at {:path (str d "/" session ".jsonl") :root root})))))))))

(deftest a-symlink-is-judged-by-its-target
  (let [proj (project-dir! "p")
        {:keys [root path]} (write-session! (lines) proj)
        secret (str (tmp) "/credentials")
        link-d (str root "/" (confine/project-slug proj))
        other  "11111111-2222-3333-4444-555555555555"
        link   (str link-d "/" other ".jsonl")]
    (spit secret "aws_secret_access_key=SYNTHETIC")
    (java.nio.file.Files/createSymbolicLink (.toPath (java.io.File. link))
                                            (.toPath (java.io.File. secret))
                                            (make-array java.nio.file.attribute.FileAttribute 0))
    (testing "a session-named link to a file outside the projects directory is refused"
      (let [{:keys [res rows]} (ingest-at {:sid other :path link :root root
                                           :caller {:ling? false :caller-id "coordinator:11111111"}})]
        (is (= :ingest/outside-projects-dir (:error res)))
        (is (empty? @rows))))
    (testing "a link inside the tree to another session's file is refused by its target name"
      (let [l2 (str link-d "/22222222-2222-3333-4444-555555555555.jsonl")]
        (java.nio.file.Files/createSymbolicLink (.toPath (java.io.File. l2)) (.toPath (java.io.File. ^String path))
                                                (make-array java.nio.file.attribute.FileAttribute 0))
        (is (= :ingest/name-mismatch
               (:error (:res (ingest-at {:sid "22222222-2222-3333-4444-555555555555" :path l2 :root root
                                         :caller {:ling? false :caller-id "coordinator:22222222"}})))))))))

(deftest scenario-2-wrong-attribution-is-refused
  (let [proj (project-dir! "p")
        {:keys [root path]} (write-session! (lines) proj)
        b-sid "bbbbbbbb-2345-6789-abcd-ef0123456789"]
    (testing "file A passed with session id B: the name does not match"
      (is (= :ingest/name-mismatch
             (:error (:res (ingest-at {:sid b-sid :path path :root root
                                       :caller {:ling? false :caller-id "coordinator:bbbbbbbb"}}))))))
    (testing "a file named for B whose lines belong to A"
      (let [b-path (str root "/" (confine/project-slug proj) "/" b-sid ".jsonl")]
        (spit b-path (slurp path))
        (let [{:keys [res rows]} (ingest-at {:sid b-sid :path b-path :root root
                                             :caller {:ling? false :caller-id "coordinator:bbbbbbbb"}})]
          (is (= :ingest/foreign-session-line (:error res)))
          (is (empty? @rows)))))
    (testing "a coordinator ingesting another coordinator's session"
      (is (= :ingest/not-own-session
             (:error (:res (ingest-at {:path path :root root
                                       :caller {:ling? false :caller-id "coordinator:99999999"}}))))))
    (testing "a ling, even naming the right session"
      (is (= :ingest/ling-caller
             (:error (:res (ingest-at {:path path :root root
                                       :caller {:ling? true :caller-id "coordinator:abcdef01"}}))))))
    (testing "no caller at all"
      (is (= :ingest/no-caller
             (:error (:res (ingest-at {:path path :root root :caller {:ling? false}}))))))
    (testing "the owner of the session is admitted"
      (is (= 8 (get-in (ingest-at {:path path :root root}) [:res :ok :ingested]))))))

(deftest scenario-3-a-forged-file-cannot-choose-its-project
  (let [victim (project-dir! "victim")
        forger (project-dir! "forger")
        root   (tmp)
        ;; the forged lines claim the victim's cwd, but the file sits in the
        ;; directory Claude Code derives from the forger's cwd
        d      (str root "/" (confine/project-slug forger))
        path   (str d "/" session ".jsonl")]
    (.mkdirs (java.io.File. d))
    (spit path (str/join "\n" (map #(json/write-str (cond-> % (contains? % :cwd) (assoc :cwd victim)))
                                   (lines))))
    (let [{:keys [res rows]} (ingest-at {:path path :root root :opted-in #{"victim" "forger"}})]
      (is (= :ingest/cwd-not-the-files-project (:error res)))
      (is (empty? @rows) "nothing is filed under the victim"))
    (testing "the slug rule is Claude Code's: every non-alphanumeric becomes -"
      (is (= "-home-u-PP-hive--worktrees-x" (confine/project-slug "/home/u/PP/hive/.worktrees/x"))))))
