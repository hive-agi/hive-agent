(ns hive-agent.loop.chat-point-disk-test
  "The chat-point disk incident of 2026-11-25 (44G at ~1.2 GB/h, an earlier design decision): the GC policy defaults, the size cap that
   forces a GC, the hard cap that stubs oversized tool results (keeping
   assistant turns whole so resume on a reasoning provider works), one
   transaction per turn, resume and fork across the lower blob threshold
   (runs written under the old one included), and the bytes a turn writes.
   Every store here is a datahike file store in a temp dir."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.config :as config]
            [hive-agent.llm.reasoning :as reasoning]
            [hive-agent.llm.protocol :as proto]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.chat-point.datahike :as cpd]
            [hive-contracts.agent.ports :as agentic])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- tmp-dir []
  (str (Files/createTempDirectory "cp-disk" (into-array FileAttribute []))))

(defn- u [s] {:role "user" :content s})
(defn- a [s] {:role "assistant" :content s})
(defn- a-tool [id]
  {:role "assistant"
   :tool_calls [{:id id :type "function" :function {:name "read" :arguments "{\"path\":\"x\"}"}}]})
(defn- t [id s] {:role "tool" :tool_call_id id :content s})

(defn- blob-count [dir]
  (count (filter #(and (.isFile ^File %) (.endsWith (.getName ^File %) ".edn.gz"))
                 (file-seq (File. (str dir "/blobs"))))))

(def ^:private hour (* 60 60 1000))
(def ^:private day (* 24 hour))

(defn- available? [] (cpd/available?))

;; =============================================================================
;; Policy defaults
;; =============================================================================

(deftest the-store-defaults-collect-everything-and-blob-from-1k
  (is (= 1024 (:blob-threshold cpd/default-opts)))
  (is (= 0 (:gc-keep-days cpd/default-opts)))
  (is (= hour (:gc-min-age-ms cpd/default-opts)))
  (is (= 15 (:size-cap-gb cpd/default-opts)))
  (is (= 25 (:hard-cap-gb cpd/default-opts)))
  (is (<= cpd/recommended-maintenance-interval-ms hour)
      "the maintainer runs at least as often as the host GC interval"))

(deftest the-host-policy-is-hourly-keeps-nothing-and-caps-the-store
  (let [with-cfg (fn [v] (config/resolve-chat-point-gc {:cfg-fn (fn [_] v)}))
        p        (with-cfg nil)]
    (testing "defaults"
      (is (true? (:gc-enabled? p)))
      (is (= 0 (:gc-keep-days p)))
      (is (= hour (:gc-min-age-ms p)))
      (is (= hour (:gc-interval-ms p)) "hourly, not daily")
      (is (= 15 (:size-cap-gb p)))
      (is (= 25 (:hard-cap-gb p))))
    (testing "configurable"
      (let [q (with-cfg {:interval-minutes 120 :keep-days 1 :size-cap-gb 40 :hard-cap-gb 60})]
        (is (= (* 2 hour) (:gc-interval-ms q)))
        (is (= 1 (:gc-keep-days q)))
        (is (= 40 (:size-cap-gb q)))
        (is (= 60 (:hard-cap-gb q)))))
    (testing "bounded"
      (is (= hour (:gc-interval-ms (with-cfg {:interval-minutes 0}))) "0 is no interval: the default")
      (is (= hour (:gc-interval-ms (with-cfg {:interval-minutes "junk"}))))
      (is (nil? (:size-cap-gb (with-cfg {:size-cap-gb 0}))) "0 disables a cap")
      (is (= 30 (:hard-cap-gb (with-cfg {:size-cap-gb 30 :hard-cap-gb 20})))
          "the hard cap is never below the size cap"))))

;; =============================================================================
;; One transaction per turn
;; =============================================================================

(defn- max-tx
  "The store's datahike max-tx, resolved lazily so this ns loads without the
   dependency (and no var is redefined). One transact advances it once."
  [store]
  (let [conn (:conn store)]
    (:max-tx ((requiring-resolve 'datahike.api/db) conn))))

(defn- transact-count
  "Run F against STORE, -> [result n], n the datahike max-tx delta across the
   call. Observes the transaction the store made; redefines nothing."
  [store f]
  (let [t0 (max-tx store)
        r  (f)]
    [r (- (long (max-tx store)) (long t0))]))

(deftest a-turn-is-one-transaction
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [store (cpd/open-store {:dir (tmp-dir)})
          big   (apply str (repeat 3000 "q"))]
      (cp/put-run! store {:run/id "r"})
      (testing "an append of a whole turn, blobs included, is one transact"
        (let [[_ n] (transact-count store
                                    #(cp/append-messages! store "r" (cp/stamp 0 1 [(a-tool "c1") (t "c1" big)
                                                                                    (a-tool "c2") (t "c2" "ok")])))]
          (is (= 1 n))))
      (testing "the recorder appends a turn's fresh messages in one call"
        (let [rec   (cp/recorder store "r" {:base 4 :next-seq 4})
              hist  (vec (concat (repeat 4 (u "old")) [(a-tool "c3") (t "c3" big) (a "done")]))
              [_ n] (transact-count store #(rec hist 2))]
          (is (= 1 n))
          (is (= 7 (count (cp/history store "r")))))))))

;; =============================================================================
;; The size cap forces a GC
;; =============================================================================

(deftest over-the-size-cap-a-keep-days-0-gc-runs-at-once
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          cuts  (atom [])
          gc-fn (fn [_ cutoff _] (swap! cuts conj cutoff) [])
          store (cpd/open-store {:dir dir :gc-interval-ms day :gc-keep-days 30 :gc-fn gc-fn})]
      (cp/put-run! store {:run/id "r"})
      (cp/append-messages! store "r" (cp/stamp 0 1 [(u "hello")]))
      (spit (cpd/gc-stamp-file dir) (str (System/currentTimeMillis)))
      (testing "under the cap a fresh stamp means not due"
        (let [r (cpd/maintain! store {:size-cap-gb 1000})]
          (is (= :not-due (:gc-status r)))
          (is (false? (:gc-forced? r)))
          (is (empty? @cuts))))
      (testing "over the cap the GC runs anyway, and keeps no days"
        (let [before (System/currentTimeMillis)
              r      (cpd/maintain! store {:size-cap-gb 1.0E-9})]
          (is (true? (:gc-forced? r)))
          (is (= :done (:gc-status r)) (pr-str r))
          (is (pos? (:size-gb r)))
          (is (= 1 (count @cuts)))
          (is (<= (- before 1000) (.getTime ^java.util.Date (first @cuts)))
              "remove-before is now, not now minus the 30 configured days")))
      (testing "a nil cap never forces"
        (is (false? (:gc-forced? (cpd/maintain! store {:size-cap-gb nil}))))))))

(deftest a-forced-gc-really-collects-a-real-store
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          store (cpd/open-store {:dir dir :gc-interval-ms day})]
      (cp/put-run! store {:run/id "r"})
      (dotimes [i 20] (cp/append-messages! store "r" (cp/stamp i i [(u (str "turn " i))])))
      (spit (cpd/gc-stamp-file dir) (str (System/currentTimeMillis)))
      (let [r (cpd/maintain! store {:size-cap-gb 1.0E-9 :gc-min-age-ms 0 :blob-min-age-ms 0})]
        (is (true? (:gc-forced? r)))
        (is (= :done (:gc-status r)) (pr-str r))
        (is (pos? (:gc-removed r)) "superseded nodes go"))
      (is (= 20 (count (cp/run-messages store "r"))) "every message survives"))))

;; =============================================================================
;; The hard cap degrades appends
;; =============================================================================

(deftest over-the-hard-cap-large-bodies-become-stubs-until-it-shrinks
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          store (cpd/open-store {:dir dir :gc-enabled? false})
          big   (apply str (repeat 5000 "b"))]
      (cp/put-run! store {:run/id "r"})
      (cp/append-messages! store "r" (cp/stamp 0 1 [(u "task")]))
      (is (false? (cpd/degraded? dir)))
      (let [r (cpd/maintain! store {:hard-cap-gb 1.0E-9 :size-cap-gb nil})]
        (is (true? (:degraded? r)))
        (is (true? (cpd/degraded? dir))))
      (testing "degraded: no blob is written, a stub keeps the tool pairing"
        (cp/append-messages! store "r" (cp/stamp 1 2 [(a-tool "c1") (t "c1" big) (a "small stays")]))
        (is (= 0 (blob-count dir)))
        (let [h  (cp/history store "r")
              tr (nth h 2)]
          (is (= ["user" "assistant" "tool" "assistant"] (mapv :role h))
              "the whole turn is still a consistent history")
          (is (= "small stays" (:content (nth h 3))) "a small message is kept whole")
          (is (= "c1" (:tool_call_id tr)) "the stub still answers its call")
          (is (= "c1" (get-in (nth h 1) [:tool_calls 0 :id])))
          (is (re-find #"not persisted.*5\d{3} chars, sha256 [0-9a-f]{64}" (:content tr)))))
      (testing "back under the hard cap, bodies are persisted again"
        (is (false? (:degraded? (cpd/maintain! store {:hard-cap-gb 1000 :size-cap-gb nil}))))
        (is (false? (cpd/degraded? dir)))
        (cp/append-messages! store "r" (cp/stamp 4 3 [(t "c9" big)]))
        (is (= 1 (blob-count dir)))
        (is (= big (get-in (last (cp/run-messages store "r")) [:message :content])))))))

;; =============================================================================
;; Degraded mode stubs a TOOL RESULT, and nothing else
;; =============================================================================

(def ^:private reasoning-details
  [{:type "reasoning.text" :format "anthropic-claude-v1"
    :text "weigh the options" :signature "sig-abc" :position 0}])

(deftest elide-stubs-only-a-tool-result-and-keeps-everything-else-whole
  (testing "an assistant message is returned untouched: reasoning and arguments kept"
    (let [m {:role "assistant" :content "x"
             :reasoning "why" :reasoning_content "why"
             :reasoning_details reasoning-details
             :tool_calls [{:id "k" :type "function"
                           :function {:name "write" :arguments "{\"huge\":1}"}}]}
          s (pr-str m)]
      (is (= m (cpd/elide m s)) "assistant: every key, the real arguments")))
  (testing "a user message is returned untouched"
    (let [m {:role "user" :content "a question"}]
      (is (= m (cpd/elide m (pr-str m))))))
  (testing "a tool result is stubbed, keeping its call pairing"
    (let [m {:role "tool" :tool_call_id "k" :content "a big result"}
          e (cpd/elide m (pr-str m))]
      (is (= "tool" (:role e)))
      (is (= "k" (:tool_call_id e)) "the stub still answers its call")
      (is (re-find #"tool result not persisted.*\d+ chars, sha256 [0-9a-f]{64}" (:content e)))))
  (testing "pure"
    (let [m {:role "tool" :tool_call_id "k" :content "x"}]
      (is (= (cpd/elide m (pr-str m)) (cpd/elide m (pr-str m)))))))

(defn- degrade! [store]
  (is (true? (:degraded? (cpd/maintain! store {:hard-cap-gb 1.0E-9 :size-cap-gb nil})))))

(deftest a-degraded-append-keeps-an-assistant-message-whole
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          store (cpd/open-store {:dir dir :gc-enabled? false})
          big   (apply str (repeat 2000 "r"))
          asst  {:role "assistant"
                 :content "half done"
                 :reasoning big
                 :reasoning_content big
                 :reasoning_details reasoning-details
                 :tool_calls [{:id "c1" :type "function"
                               :function {:name "write" :arguments "{\"path\":\"x\",\"n\":42}"}}]}]
      (cp/put-run! store {:run/id "r"})
      (cp/append-messages! store "r" (cp/stamp 0 1 [(u "task")]))
      (degrade! store)
      (cp/append-messages! store "r" (cp/stamp 1 2 [asst]))
      (testing "read back, every field is preserved exactly"
        ;; run-messages, not history: the assistant's tool call is unanswered
        ;; here, and history trims an unanswered call. We want the raw row.
        (let [got (:message (nth (cp/run-messages store "r") 1))]
          (is (= asst got))
          (is (= big (:reasoning got)))
          (is (= big (:reasoning_content got)))
          (is (= reasoning-details (:reasoning_details got)))
          (is (= "{\"path\":\"x\",\"n\":42}" (get-in got [:tool_calls 0 :function :arguments])))
          (is (= "half done" (:content got)) "the content is the body, not a stub marker")))
      (cpd/stop-maintenance! store))))

(deftest a-degraded-tool-result-over-the-threshold-is-stubbed-under-it-is-kept
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          store (cpd/open-store {:dir dir :gc-enabled? false :blob-threshold 1024})
          big   (apply str (repeat 5000 "t"))
          small (apply str (repeat 100 "s"))]
      (cp/put-run! store {:run/id "r"})
      (cp/append-messages! store "r" (cp/stamp 0 1 [(u "task")]))
      (degrade! store)
      (cp/append-messages! store "r" (cp/stamp 1 2 [(t "c1" big) (t "c2" small)]))
      (let [h (cp/history store "r")]
        (is (= "c1" (:tool_call_id (nth h 1))))
        (is (re-find #"tool result not persisted.*5\d{3} chars, sha256 [0-9a-f]{64}"
                     (:content (nth h 1)))
            "the oversized result is a stub")
        (is (= small (:content (nth h 2))) "the small result is kept whole"))
      (is (= 0 (blob-count dir)) "no tool body was written")
      (cpd/stop-maintenance! store))))

(deftest a-degraded-run-resumes-and-forks-with-its-assistant-turns-unchanged
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          store (cpd/open-store {:dir dir :gc-enabled? false})
          big   (apply str (repeat 1500 "z"))
          asst  {:role "assistant"
                 :content "half done"
                 :reasoning big
                 :reasoning_content big
                 :reasoning_details reasoning-details
                 :tool_calls [{:id "c1" :type "function"
                               :function {:name "read" :arguments "{\"path\":\"src\"}"}}]}
          res   {:role "tool" :tool_call_id "c1" :content big}]
      (cp/put-run! store {:run/id "r"})
      (cp/append-messages! store "r" (cp/stamp 0 1 [(u "go")]))
      (degrade! store)
      (cp/append-messages! store "r" (cp/stamp 1 2 [asst res]))
      (testing "the history resume hands the model keeps the assistant turn whole"
        (let [seed (cp/seed store {:run-id "r" :notice? false})]
          (is (= asst (nth (:history seed) 1)))
          (is (= "{\"path\":\"src\"}" (get-in (nth (:history seed) 1)
                                                   [:tool_calls 0 :function :arguments])))
          (is (re-find #"tool result not persisted" (:content (nth (:history seed) 2)))
              "while the tool result is the degraded stub")))
      (testing "the reasoning keys reach a reasoning provider's request"
        (is (= big (:reasoning_content (reasoning/outbound-message :moonshot asst)))
            "moonshot/kimi get reasoning_content back")
        (is (= reasoning-details (:reasoning_details (reasoning/outbound-message :openrouter asst)))
            "openrouter gets the signed thinking details back"))
      (testing "fork: a cut child still carries the assistant turn whole"
        (let [fork (cp/seed store {:run-id "r" :at {:turn 2} :prompt "go on"})]
          (is (= asst (nth (:history fork) 1)))
          (is (= "go on" (:content (peek (:history fork)))))))
      (cpd/stop-maintenance! store))))

(deftest the-forced-gc-passes-min-age-and-keep-days-to-gc-storage
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          seen  (atom nil)
          gc-fn (fn [_ cutoff opts] (reset! seen {:cutoff cutoff :opts opts}) [])
          store (cpd/open-store {:dir dir :gc-fn gc-fn :gc-keep-days 0})]
      (cp/put-run! store {:run/id "r"})
      (cp/append-messages! store "r" (cp/stamp 0 1 [(u "hello")]))
      (let [r (cpd/maintain! store {:size-cap-gb 1.0E-9 :gc-min-age-ms 3600000})]
        (is (true? (:gc-forced? r)))
        (is (= :done (:gc-status r)) (pr-str r))
        (is (= 3600000 (get-in @seen [:opts :min-age-ms]))
            "the configured min-age reaches gc-storage")
        (is (instance? java.util.Date (:cutoff @seen))
            "remove-before is a Date")))))

(deftest a-background-gc-clears-degraded-mode-when-it-measures-the-store-under-the-cap
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir    (tmp-dir)
          calls  (atom 0)
          ;; pre-GC measurement (call 1) is over the cap, the GC future's
          ;; after-measurement (call 2) is under it
          stats  (fn [_] (if (= 1 (swap! calls inc))
                           {:gb 1.0 :files 1 :db-gb 1.0 :blob-gb 0.0}
                           {:gb 0.001 :files 1 :db-gb 0.001 :blob-gb 0.0}))
          during (atom nil)
          gc-fn  (fn [_ _ _] (reset! during (cpd/degraded? dir)) [])
          store  (cpd/open-store {:dir dir :gc-fn gc-fn :stats-fn stats})]
      ;; open measures once on its own thread: let it finish, then restart the count
      (deref (:open-measure store) 20000 nil)
      (reset! calls 0)
      (cp/put-run! store {:run/id "r"})
      (cp/append-messages! store "r" (cp/stamp 0 1 [(u "x")]))
      (let [r (cpd/maintain! store {:hard-cap-gb 0.5 :size-cap-gb nil :gc-min-age-ms 0})]
        (is (= :done (:gc-status r)) (pr-str r))
        (is (true? @during) "the store was degraded when the GC started")
        (is (false? (cpd/degraded? dir))
            "the GC's after-measurement (0.001G) cleared degraded mode"))
      (cpd/stop-maintenance! store))))

(deftest the-chat-point-env-vars-parse
  (let [env {"AGENT_CHAT_POINTS_GC"                "off"
             "AGENT_CHAT_POINTS_GC_KEEP_DAYS"       "2"
             "AGENT_CHAT_POINTS_GC_MIN_AGE_MIN"     "30"
             "AGENT_CHAT_POINTS_GC_INTERVAL_MIN"    "15"
             "AGENT_CHAT_POINTS_SIZE_CAP_GB"        "40"
             "AGENT_CHAT_POINTS_HARD_CAP_GB"        "60"}
        p   (config/resolve-chat-point-gc {:cfg-fn (fn [_] nil)
                                          :env-fn (fn [k] (get env k))})]
    (is (false? (:gc-enabled? p)) "AGENT_CHAT_POINTS_GC=off disables the GC")
    (is (= 2 (:gc-keep-days p)))
    (is (= (* 30 60 1000) (:gc-min-age-ms p)))
    (is (= (* 15 60 1000) (:gc-interval-ms p)))
    (is (= 40 (:size-cap-gb p)))
    (is (= 60 (:hard-cap-gb p))))
  (testing "the hard cap is never below the size cap, from env too"
    (let [p (config/resolve-chat-point-gc
             {:cfg-fn (fn [_] nil)
              :env-fn (fn [k] (get {"AGENT_CHAT_POINTS_SIZE_CAP_GB" "50"
                                    "AGENT_CHAT_POINTS_HARD_CAP_GB" "20"} k))})]
      (is (= 50 (:hard-cap-gb p)))))
  (testing "a cap of 0 disables it"
    (let [p (config/resolve-chat-point-gc
             {:cfg-fn (fn [_] nil)
              :env-fn (fn [k] (get {"AGENT_CHAT_POINTS_SIZE_CAP_GB" "0"
                                    "AGENT_CHAT_POINTS_HARD_CAP_GB" "0"} k))})]
      (is (nil? (:size-cap-gb p)))
      (is (nil? (:hard-cap-gb p)))))
  (testing "unparseable env falls back to the default"
    (let [p (config/resolve-chat-point-gc
             {:cfg-fn (fn [_] nil)
              :env-fn (fn [k] (get {"AGENT_CHAT_POINTS_SIZE_CAP_GB" "junk"} k))})]
      (is (= 15 (:size-cap-gb p)))
      (is (= 25 (:hard-cap-gb p))))))

;; =============================================================================
;; Resume and fork across the lower threshold, old runs included
;; =============================================================================

(defn- tool-call [id]
  {:tool_calls [{:id id :type "function" :function {:name "nope" :arguments "{}"}}]})

(defrecord CapturingProvider [script calls]
  proto/ILLMProvider
  (chat-completion [_ params]
    (swap! calls conj (:messages params))
    (let [[head & tail] @script]
      (reset! script (vec tail))
      (or head {:role "assistant" :content "done"})))
  (chat-completion-stream [_ _] (throw (ex-info "no streaming" {}))))

(defn- capturing [script] (->CapturingProvider (atom (vec script)) (atom [])))

(defn- run! [provider cfg]
  (let [loop ((bba/make-bb-loop-factory {:provider provider}) "ling-cp-disk-test" cfg)]
    (agentic/start! loop {})
    (agentic/collect-response! loop {:timeout-ms 20000})))

(deftest a-run-written-under-the-old-threshold-resumes-and-forks-under-the-new-one
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir  (tmp-dir)
          ;; 2000 chars: inline under the old 4096, a blob under 1024
          task (str "do the thing " (apply str (repeat 1990 "t")))
          old  (cpd/open-store {:dir dir :blob-threshold 4096})
          r1   (run! (bbp/->echo [(tool-call "c1") (tool-call "c2") {:content "half done"}])
                     {:task task :turn-budget {:initial 2} :chat-point-store old})
          rid  (get-in r1 [:chat-point :run-id])]
      (is (true? (get-in r1 [:chat-point :resumable?])))
      (is (= 0 (blob-count dir)) "the old run's messages are all inline")
      (let [store (cpd/open-store {:dir dir})]
        (is (= 1024 (get-in store [:opts :blob-threshold])))
        (testing "the old run reads back verbatim"
          (is (= task (:content (first (cp/history store rid))))))
        (testing "resume: the continuation starts from the old run's whole conversation"
          (let [p    (capturing [{:content "finished"}])
                r2   (run! p {:task task :turn-budget {:initial 10} :chat-point-store store
                              :resume {:run-id rid :reason "lease ran out"}})
                seen (first @(:calls p))]
            (is (= task (:content (first seen))))
            (is (some #(= "c2" (:tool_call_id %)) seen))
            (is (= :outcome/completed (:outcome-variant r2)))
            (is (= rid (get-in r2 [:chat-point :parent :run-id])))))
        (testing "fork: a branch with a large new prompt blobs it, and reads both"
          (let [prompt (str "take route B " (apply str (repeat 1990 "b")))
                p      (capturing [{:content "answer B"}])
                r3     (run! p {:task task :chat-point-store store
                                :resume {:run-id rid :at {:turn 1} :prompt prompt}})
                kid    (get-in r3 [:chat-point :run-id])
                seen   (first @(:calls p))]
            (is (= prompt (:content (peek seen))))
            (is (not-any? #(= "c2" (:tool_call_id %)) seen) "nothing after the cut")
            (is (pos? (blob-count dir)) "the new prompt went to a blob")
            (is (= task (:content (first (cp/history store kid)))))
            (is (= "answer B" (:content (peek (cp/history store kid)))))
            (is (= (cp/tip store rid) (get-in r1 [:chat-point :tip])) "the parent is untouched")))
        (testing "after a GC both runs still read"
          (cpd/maintain! store {:gc-min-age-ms 0 :blob-min-age-ms 0})
          (is (= task (:content (first (cp/history store rid))))))))))

;; =============================================================================
;; Bytes written per turn, old threshold against new
;; =============================================================================

(def ^:private words
  ["(defn" "store" "message" "datahike" "index" "leaf" "node" "turn" "blob" "tool"
   "result" "=>" "{:keys" "[conn" "dir]" "src/hive_agent/loop/chat_point.clj:" "42"
   "error" "nil" "true" "README" "assert" "commit" "branch" "the" "a" "of" "to" "in"])

(defn- prose
  "N chars of tool-output-like text, from seed SEED. Not one repeated char,
   so gzip compresses it about as much as real output."
  [^long seed n]
  (let [r  (java.util.Random. seed)
        sb (StringBuilder.)]
    (while (< (.length sb) n)
      (.append sb ^String (nth words (.nextInt r (count words))))
      (.append sb (if (zero? (.nextInt r 9)) "\n" " ")))
    (subs (str sb) 0 n)))

(defn- dir-bytes [dir]
  (reduce + 0 (map #(.length ^File %) (filter #(.isFile ^File %) (file-seq (File. ^String dir))))))

(defn- bytes-per-turn
  "Bytes a turn adds to a fresh store at THRESHOLD: TURNS turns of an
   assistant tool call and a tool result, the results cycling through
   SIZES chars. Nothing is collected, so the growth is what was written."
  [threshold turns sizes]
  (let [dir   (tmp-dir)
        store (cpd/open-store {:dir dir :blob-threshold threshold})
        _     (cp/put-run! store {:run/id "m"})
        _     (cp/append-messages! store "m" (cp/stamp 0 0 [(u "measure")]))
        b0    (dir-bytes dir)]
    (dotimes [i turns]
      (cp/append-messages! store "m"
                           (cp/stamp (inc (* 2 i)) (inc i)
                                     [(a-tool (str "c" i))
                                      (t (str "c" i) (prose i (nth sizes (mod i (count sizes)))))])))
    (/ (double (- (dir-bytes dir) b0)) turns)))

(deftest the-lower-threshold-writes-fewer-bytes-per-turn
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [turns 40
          sizes [300 900 1500 2200 3000 3800 6000]
          old   (bytes-per-turn 4096 turns sizes)
          new   (bytes-per-turn 1024 turns sizes)]
      (println (format "[chat-point bytes/turn] %d turns, tool outputs %s chars: blob-threshold 4096 -> %.0f B/turn, 1024 -> %.0f B/turn (%.1f%%)"
                       turns (pr-str sizes) old new (* 100.0 (/ (- new old) old))))
      (is (< new old)))))

;; =============================================================================
;; Degraded state survives a restart
;; =============================================================================

(defn- gated-stats
  "A :stats-fn that blocks until GATE is delivered, then reports GB."
  [gate gb]
  (fn [_] @gate {:gb gb :files 1 :db-gb gb :blob-gb 0.0}))

(defn- fixed-stats [gb]
  (fn [_] {:gb gb :files 1 :db-gb gb :blob-gb 0.0}))

(deftest open-measures-the-store-off-the-opening-thread-and-flags-it
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          gate  (promise)
          store (cpd/open-store {:dir dir :gc-enabled? false :hard-cap-gb 0.5
                                 :stats-fn (gated-stats gate 1.0)})]
      (testing "open returned although the measurement is still blocked"
        (is (not (realized? (:open-measure store))))
        (is (false? (cpd/degraded? dir)) "nothing is known yet"))
      (deliver gate :go)
      (is (= 1.0 (:gb (deref (:open-measure store) 20000 nil))))
      (testing "the measurement flags the store and is persisted"
        (is (true? (cpd/degraded? dir)))
        (is (= 1.0 (:gb (cpd/read-size-state dir))))
        (is (number? (:at-ms (cpd/read-size-state dir))))))))

(deftest a-restart-starts-from-the-last-known-size
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir (tmp-dir)
          one (cpd/open-store {:dir dir :gc-enabled? false :hard-cap-gb 0.5
                               :stats-fn (fixed-stats 1.0)})]
      (deref (:open-measure one) 20000 nil)
      (is (true? (cpd/degraded? dir)))
      (testing "a JVM restart: in-memory state gone, the file stays"
        (swap! @#'cpd/degraded-dirs disj (.getCanonicalPath (File. ^String dir)))
        (is (false? (cpd/degraded? dir)))
        (let [gate  (promise)
              again (cpd/open-store {:dir dir :gc-enabled? false :hard-cap-gb 0.5
                                     :stats-fn (gated-stats gate 0.1)})]
          (is (true? (cpd/degraded? dir))
              "degraded from the persisted size, before any measurement finished")
          (is (not (realized? (:open-measure again))))
          (testing "the fresh measurement then clears it and is persisted"
            (deliver gate :go)
            (deref (:open-measure again) 20000 nil)
            (is (false? (cpd/degraded? dir)))
            (is (= 0.1 (:gb (cpd/read-size-state dir))))))))))

(deftest a-slow-open-measure-does-not-overwrite-a-newer-pass
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir   (tmp-dir)
          gate  (promise)
          store (cpd/open-store {:dir dir :gc-enabled? false :hard-cap-gb 0.5
                                 :stats-fn (gated-stats gate 1.0)})]
      (Thread/sleep 5)
      (cpd/maintain! store {:hard-cap-gb 0.5 :size-cap-gb nil :stats-fn (fixed-stats 0.1)})
      (deliver gate :go)
      (deref (:open-measure store) 20000 nil)
      (is (false? (cpd/degraded? dir)) "the older, slower measurement was dropped")
      (is (= 0.1 (:gb (cpd/read-size-state dir)))))))

(deftest a-corrupt-size-state-is-ignored
  (if-not (available?)
    (is true "datahike not on the classpath")
    (let [dir (tmp-dir)]
      (spit (File. ^String dir "size.state") "{:gb")
      (is (nil? (cpd/read-size-state dir)))
      (let [store (cpd/open-store {:dir dir :gc-enabled? false :hard-cap-gb 0.5
                                   :stats-fn (fixed-stats 0.1)})]
        (deref (:open-measure store) 20000 nil)
        (is (false? (cpd/degraded? dir)))))))
