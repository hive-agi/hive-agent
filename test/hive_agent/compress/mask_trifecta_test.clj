(ns hive-agent.compress.mask-trifecta-test
  "Trifecta for observation masking (hive-agent.compress.mask) and the
   `context_retrieve` way back (hive-agent.compress.observations).

   The contract pinned here: masking fires only at the trigger, evicts only tool
   results outside the protected tail, oldest first, never touches an assistant
   or user message, and every evicted original comes back byte-for-byte through
   its handle."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.compress.mask :as mask]
            [hive-agent.compress.observations :as obs]
            [hive-agent.loop.turn.tool-step :as tool-step]))

;; =============================================================================
;; Fixtures
;; =============================================================================

(defn- big [label n]
  (str/join "\n" (map #(str label " line " %) (range n))))

(defn- turn
  "One assistant tool call and its result."
  [id tool content]
  [{:role "assistant" :content "" :tool_calls [{:id id :type "function"
                                                :function {:name tool :arguments "{\"path\":\"x\"}"}}]}
   {:role "tool" :tool_call_id id :content content}])

(def history
  "task, then five tool turns of ~2.2k tokens each (11k total)."
  (into [{:role "system" :content "sys"} {:role "user" :content "task"}]
        (mapcat #(turn (str "c" %) "read_file" (big (str "f" %) 400)) (range 5))))

(def params (merge mask/default-params {:protect-tail 2}))

;; =============================================================================
;; plan: golden + property + mutation
;; =============================================================================

(def ^:private original-plan mask/plan)

(defn- ignores-trigger
  "Masks even below the trigger (and so all the way down, since a target above
   the request is otherwise met before anything is masked)."
  [messages p window]
  (original-plan messages (assoc p :trigger 0.0 :target 0.0) window))

(defn- no-protected-tail
  "Lets the newest results be evicted too."
  [messages p window]
  (original-plan messages (assoc p :protect-tail 0 :target 0.0) window))

(defn- newest-first
  "Evicts from the end of history."
  [messages p window]
  (vec (reverse (original-plan messages p window))))

(defn- plan-ok?
  "Indices ascend, name tool messages, sit outside the protected tail, and are
   empty below the trigger."
  [[messages p window]]
  (let [idx   (mask/plan messages p window)
        n     (count messages)
        total (mask/messages-tokens messages)]
    (and (= idx (sort idx))
         (every? #(= "tool" (:role (nth messages %))) idx)
         (every? #(< % (- n (:protect-tail p))) idx)
         (or (empty? idx) (>= total (* (:trigger p) window))))))

(def gen-plan-args
  (gen/let [k      (gen/choose 0 8)
            sizes  (gen/vector (gen/choose 0 600) k)
            window (gen/elements [4000 8000 16000 32000])
            tail   (gen/choose 0 6)]
    [(into [{:role "user" :content "task"}]
           (mapcat (fn [i s] (turn (str "c" i) "bash" (big "x" s))) (range) sizes))
     (assoc params :protect-tail tail)
     window]))

(deftrifecta mask-plan
  hive-agent.compress.mask/plan
  {:golden-path "test/golden/compress/mask-plan.edn"
   :apply?      true
   :cases       {:below-trigger   [history params 40000]
                 :at-trigger      [history params 16000]
                 :tight-window    [history params 8000]
                 :tail-protects   [history (assoc params :protect-tail 10) 8000]
                 :no-tool-results [[{:role "user" :content (big "u" 2000)}] params 8000]}
   :gen         gen-plan-args
   :pred        (fn [idx] (and (vector? idx) (every? nat-int? idx) (= idx (sort idx)) (apply distinct? -1 idx)))
   :num-tests   200
   :mutations   [["ignores the trigger"     ignores-trigger]
                 ["no protected tail"       no-protected-tail]
                 ["evicts newest first"     newest-first]]})

(defspec plan-respects-trigger-tail-and-role 200
  (prop/for-all [args gen-plan-args]
    (plan-ok? args)))

;; =============================================================================
;; render: golden + property + mutation
;; =============================================================================

(def ^:private original-render obs/render)

(defn- off-by-one-start [text o]
  (original-render text (update o :start #(some-> % inc))))

(defn- ignores-pattern [text o]
  (original-render text (dissoc o :pattern)))

(def doc (str/join "\n" ["alpha" "beta FAIL x" "gamma" "delta fail y" "epsilon"]))

(deftrifecta retrieve-render
  hive-agent.compress.observations/render
  {:golden-path "test/golden/compress/observations-render.edn"
   :apply?      true
   :cases       {:whole    [doc {}]
                 :range    [doc {:start 2 :end 3}]
                 :pattern  [doc {:pattern "fail"}]
                 :both     [doc {:start 3 :pattern "FAIL"}]
                 :past-end [doc {:start 9}]
                 :empty    ["" {}]}
   :gen         (gen/tuple (gen/fmap #(str/join "\n" %) (gen/vector gen/string-alphanumeric 0 30))
                           (gen/hash-map :start (gen/choose 1 40) :end (gen/choose 1 40)))
   :pred        (fn [out] (and (string? out) (<= (count out) (+ obs/max-chars 200))))
   :num-tests   200
   :mutations   [["start off by one" off-by-one-start]
                 ["ignores pattern"  ignores-pattern]]})

(def suite-output
  "200 lines of passing verbose test output with one failure in the middle."
  (str/join "\n" (concat (map #(str "=== RUN   TestTotal/order_" %) (range 120))
                         ["    total_test.go:41: got 1705032704, want 20000000000"
                          "--- FAIL: TestTotal/order_120 (0.00s)"]
                         (map #(str "--- PASS: TestTotal/order_" %) (range 78)))))

(def v2 {:whole-text :digest :limit 3000})

(defn- ignores-whole-text [text o]
  (original-render text (dissoc o :whole-text)))

(defn- digests-everything
  "Mutant: answers even a narrow window with a digest."
  [text o]
  (original-render text (cond-> o (:whole-text o) (assoc :start 1 :end 100000 :pattern nil))))

(deftrifecta retrieve-render-v2
  hive-agent.compress.observations/render
  {:golden-path "test/golden/compress/observations-render-v2.edn"
   :apply?      true
   :cases       {:whole-digest   [suite-output v2]
                 :wide-range     [suite-output (assoc v2 :start 50 :end 199)]
                 :narrow-range   [suite-output (assoc v2 :start 119 :end 123)]
                 :pattern        [suite-output (assoc v2 :pattern "fail")]
                 :small-text     [doc v2]
                 :capped-pattern [suite-output (assoc v2 :pattern "run" :limit 200)]}
   :gen         (gen/tuple (gen/fmap #(str/join "\n" %) (gen/vector gen/string-alphanumeric 0 200))
                           (gen/hash-map :start (gen/choose 1 250) :end (gen/choose 1 250)
                                         :whole-text (gen/return :digest) :limit (gen/choose 100 3000)))
   :pred        (fn [out] (and (string? out) (<= (count out) 3600)))
   :num-tests   200
   :mutations   [["ignores :whole-text"       ignores-whole-text]
                 ["digests narrow windows too" digests-everything]]})

(deftest whole-text-requests-get-a-digest-under-the-cap
  (let [whole (obs/render suite-output v2)
        hit   (obs/render suite-output (assoc v2 :pattern "want"))]
    (is (str/includes? whole "digest"))
    (is (str/includes? whole "got 1705032704, want 20000000000") "the failure line survives the digest")
    (is (< (count whole) (count suite-output)))
    (is (str/includes? hit "121:     total_test.go:41: got 1705032704, want 20000000000")
        "a pattern call answers exact numbered lines")))

(defn- no-alternation
  "Mutant: the pre-fix behaviour, the whole pattern as one substring."
  [pattern]
  (some-> pattern str str/lower-case not-empty vector))

(defn- keeps-escapes
  "Mutant: splits on | but leaves backslashes in."
  [pattern]
  (some->> (str/lower-case (str pattern))
           (partition-by #(= \| %))
           (map #(apply str %))
           (remove #(or (str/blank? %) (every? #{\|} %)))
           seq
           vec))

(deftrifecta retrieve-needles
  hive-agent.compress.observations/needles
  {:golden-path "test/golden/compress/observations-needles.edn"
   :cases       {:regex-alternation "FAIL|Total\\(\\)|Error|want"
                 :plain             "want"
                 :empty             ""
                 :none              nil
                 :empty-alternative "a||b|"}
   :gen         (gen/one-of [(gen/return nil) gen/string-ascii])
   :pred        (fn [v] (or (nil? v) (and (vector? v) (seq v) (every? #(and (string? %) (not (str/blank? %))) v))))
   :num-tests   200
   :mutations   [["no alternation" no-alternation]
                 ["keeps escapes"  keeps-escapes]]})

(deftest a-regex-style-pattern-finds-its-lines
  (is (str/includes? (obs/render suite-output {:pattern "FAIL|Total\\(\\)|want"}) "want 20000000000")))

;; =============================================================================
;; Regression witnesses: the round trip and the loop wiring
;; =============================================================================

(def ^:private handle-length
  "o plus 12 hex digits."
  13)

(defn- handle-after
  "The handle that follows `marker` in `s`, or nil."
  [s marker]
  (when-let [i (str/index-of (str s) marker)]
    (let [start (+ i (count marker))]
      (when (<= (+ start handle-length) (count s))
        (subs s start (+ start handle-length))))))

(defn- handle-shaped? [h]
  (and (string? h) (= handle-length (count h)) (str/starts-with? h "o")
       (every? (set "0123456789abcdef") (rest h))))

(deftest evicted-originals-come-back-byte-for-byte
  (let [store  (atom {})
        result (mask/apply-mask history params 8000
                                {:handle-of obs/handle
                                 :put!      (fn [h t] (swap! store assoc h t) h)})
        stubs  (filter #(mask/masked? (:content %)) (:messages result))]
    (testing "something was evicted and the request shrank"
      (is (pos? (:masked result)))
      (is (< (:after result) (:before result))))
    (testing "non-tool messages are untouched and the length is unchanged"
      (is (= (count history) (count (:messages result))))
      (is (= (remove #(= "tool" (:role %)) history)
             (remove #(= "tool" (:role %)) (:messages result)))))
    (testing "every stub names a handle whose original is the evicted content"
      (doseq [m stubs
              :let [h (handle-after (:content m) "[§")
                    orig (some #(when (= (:tool_call_id %) (:tool_call_id m)) (:content %)) history)]]
        (is (handle-shaped? h))
        (is (= orig (get @store h)))))
    (testing "masking is idempotent: a second pass over its own output evicts nothing new"
      (is (zero? (:masked (mask/apply-mask (:messages result) params 8000
                                           {:handle-of obs/handle :put! (fn [h _] h)})))))))

(deftest arrival-compression-names-its-way-back
  (obs/clear! "agent-x")
  (let [content (big "go test" 900)
        calls   [{:id "t1" :function {:name "bash" :arguments "{\"command\":\"go test -v ./...\"}"}}]
        {:keys [results]} (tool-step/compress-results {:retrieve? true} calls
                                                      [{:role "tool" :tool_call_id "t1" :content content}]
                                                      "agent-x")
        text (:content (first results))
        h    (handle-after text "context_retrieve {\"handle\":\"")]
    (is (< (count text) (count content)))
    (is (handle-shaped? h))
    (is (= content (obs/fetch "agent-x" h)))
    (is (str/includes? (:content (obs/tool-handler {:agent-id "agent-x"} {:handle h :pattern "line 450"}))
                       "go test line 450"))
    (testing "without :retrieve? nothing is stored and no marker is added"
      (obs/clear! "agent-x")
      (let [{:keys [results]} (tool-step/compress-results {} calls
                                                          [{:role "tool" :tool_call_id "t1" :content content}]
                                                          "agent-x")]
        (is (not (str/includes? (:content (first results)) "context_retrieve")))
        (is (nil? (obs/fetch "agent-x" (obs/handle "t1"))))))))

(deftest unknown-handle-is-an-error-not-a-throw
  (is (:error (obs/tool-handler {:agent-id "nobody"} {:handle "o00000000"}))))

(deftest typed-block-results-are-never-masked
  (let [blocks  [{:type "text" :text (big "b" 400)}]
        msgs    (into [{:role "user" :content "task"}]
                      (mapcat #(update (vec (turn (str "c" %) "read_file" "x")) 1 assoc :content blocks)
                              (range 5)))]
    (is (= [] (mask/plan msgs params 2000)) "a vector of blocks would be flattened irreversibly")))

(deftest a-firing-that-reclaims-too-little-is-skipped
  (testing "unevictable context dominates: one small aged result is not worth a cache bust"
    (let [msgs (into [{:role "user" :content (big "task" 2000)}]
                     (turn "c0" "bash" (big "x" 30)))]
      (is (= [] (mask/plan (into msgs [{:role "assistant" :content "ok"}])
                           (assoc params :protect-tail 0 :min-tokens 10) 20000))))))

(deftest tool-call-arguments-count-toward-pressure
  (let [write {:role "assistant" :content ""
               :tool_calls [{:id "w" :function {:name "file_write" :arguments (big "doc" 2000)}}]}]
    (is (> (mask/messages-tokens [write]) 5000))))

(defspec handles-are-stable-and-shaped 100
  (prop/for-all [id gen/string-alphanumeric]
    (let [h (obs/handle id)]
      (and (= h (obs/handle id)) (handle-shaped? h)))))
