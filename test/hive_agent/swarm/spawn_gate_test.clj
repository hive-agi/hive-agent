(ns hive-agent.swarm.spawn-gate-test
  "The :agent/spawn-gate: unknown spawn params are refused before any ling
   starts, and a spawn onto a subscription
   that saw a recent HTTP 429 waits or is refused. Clock and sleep are injected; nothing sleeps."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.string :as str]
            [hive-agent.swarm.spawn-gate :as gate]
            [hive-agent.llm.rate-limit-ledger :as ledger]
            [hive-agent.llm.request-fsm :as fsm]
            [malli.core :as m]))

(use-fixtures :each
  (fn [t]
    (ledger/clear!)
    (binding [gate/*host-reading* (constantly {:state :ok :mem-available-gb 32.0})]
      (try (t) (finally (ledger/clear!))))))

;; A spawn that is valid in every respect, so a case that means to exercise one
;; check is not stopped by another: a ling needs a parent now (see
;; parent-required-refusal), so the baseline names one.
(def ^:private base
  {:type "ling" :cwd "/tmp/x" :task "do it" :model "venice:qwen"
   :spawn_mode "headless" :parent "coordinator:test"})

(deftest a-subscription-hold-follows-the-account-not-the-token
  (let [a {:account "account-a" :token-hash "old-token-hash"}
        ledger-value (ledger/record {} :anthropic 0 3600000 30000
                                    {:account-id (:account a) :claim "five_hour"})
        params (assoc base :model "claude-sonnet-4-6")
        verdict (fn [credential]
                  (gate/rate-limit-verdict :spawn params ledger-value 1000 10000
                                           (constantly (:account credential))))]
    (is (nil? (verdict {:account "account-b" :token-hash "another-token-hash"})))
    (is (= "five_hour" (:claim (verdict a))))
    (is (= "five_hour" (:claim (verdict (assoc a :token-hash "refreshed-token-hash")))))
    (is (= "five_hour" (:claim (verdict nil))))))

;;; ------------------------------------------------------------ unknown keys

(deftest a-spawn-with-only-known-keys-passes
  (is (nil? (gate/unknown-params-refusal :spawn base)))
  (is (nil? (gate/unknown-params-refusal
             :spawn (assoc base :prompt "do it" :turn_budget {"initial" 5} :grant {}
                           :resume {:run_id "r"} :chat_run_id "c" :sandbox true
                           :tier "cheap" :token_budget 9 :provider "venice"
                           :parent "p" :kanban_task_id "k" :project_id "pr"
                           :agents {} :max_budget_usd 1.0 :kg_compress false
                           :sliding_window_size 3 :verbose true :llm_retries 2
                           :presets ["a"] :name "n")))))

(deftest a-spawn-with-a-wall-clock-budget-passes
  ;; hive-mcp forwards time_budget_ms on spawn (hive-mcp PR 646)
  (is (nil? (gate/unknown-params-refusal :spawn (assoc base :time_budget_ms 60000)))))

(deftest a-spawn-that-steals-a-claim-passes
  ;; hive-mcp's agent tool advertises [spawn] steal_claim (take over the
  ;; kanban_task_id card another live owner claims) and handle-spawn reads
  ;; it; the gate refused it as unknown, on a single spawn and on every
  ;; batch-spawn operation (friction hypothesis).
  (let [stealing (assoc base :kanban_task_id "k" :steal_claim true)]
    (is (nil? (gate/unknown-params-refusal :spawn stealing)))
    (is (nil? (gate/unknown-params-refusal :batch-spawn {:operations [base stealing]})))
    (is (nil? (gate/unknown-params-refusal :batch-spawn {:operations [base] :steal_claim true}))
        "a spawn key on the outer call is shared into every operation")))

(deftest host-injected-keys-always-pass
  (is (nil? (gate/unknown-params-refusal
             :spawn (assoc base :_caller_id "coordinator:1" :_caller_cwd "/tmp"
                           :_caller_credential "x" :_anything-new 1
                           :directory "/tmp" :command "spawn" :async false
                           :async-timeout-ms 10
                           :agent_id "s-1")))))

(deftest an-unknown-key-is-named-with-the-accepted-list
  (let [msg (gate/unknown-params-refusal :spawn (assoc base :spawn-mode "headless" :colour "red"))]
    (is (string? msg))
    (is (str/includes? msg "nothing was spawned"))
    (is (str/includes? msg "`colour`"))
    (is (str/includes? msg "`spawn-mode` (did you mean `spawn_mode`?)"))
    (is (str/includes? msg "Accepted: agents, chat_run_id, cwd"))
    (testing "every unknown key is listed, not just the first"
      (is (str/includes? msg "parameters")))))

(deftest dry-run-on-a-single-spawn-is-a-plan-mode
  ;; an earlier bug report: a single spawn now has a plan mode (the host
  ;; answers what it would run and starts nothing), so dry_run is accepted;
  ;; the kebab twin is still named, not ignored
  (is (nil? (gate/unknown-params-refusal :spawn (assoc base :dry_run true))))
  (is (str/includes? (str (gate/unknown-params-refusal :spawn (assoc base :dry-run true))) "dry_run")))

(deftest batch-spawn-checks-the-outer-call-and-every-operation
  (testing "outer batch keys, shared spawn keys and batch plumbing pass"
    (is (nil? (gate/unknown-params-refusal
               :batch-spawn {:operations [(assoc base :id "a") (assoc base :depends_on ["a"] :wave 1)]
                             :parallel true :dry_run false :dry-run false :dsl []
                             :model "venice:x" :cwd "/tmp" :_caller_id "coordinator:1"
                             :command "batch-spawn" :directory "/tmp"}))))
  (testing "an unknown key in one operation refuses the whole batch, naming its index"
    (let [msg (gate/unknown-params-refusal
               :batch-spawn {:operations [base (assoc base :modle "x")]})]
      (is (str/includes? msg "agent batch-spawn refused, nothing was spawned"))
      (is (str/includes? msg "operations[1] `modle`"))
      (is (not (str/includes? msg "operations[0]")))))
  (testing "an unknown outer key is named as outer"
    (let [msg (gate/unknown-params-refusal
               :batch-spawn {:operations [base] :paralel true})]
      (is (str/includes? msg "outer `paralel`"))))
  (testing "string-keyed operations are read too"
    (is (str/includes? (gate/unknown-params-refusal
                        :batch-spawn {:operations [{"type" "ling" "spawn-mode" "x"}]})
                       "operations[0] `spawn-mode` (did you mean `spawn_mode`?)"))))

(deftest the-gate-refuses-before-reading-the-ledger
  (is (str/includes? (gate/gate :spawn (assoc base :bogus 1)) "`bogus`")))

;;; --------------------------------------------------------------- vendors

(defn- are-vendor [params expected]
  (is (= expected (gate/spawn-vendor params)) (pr-str params)))

(deftest spawn-vendor-routes-like-the-subscriptions
  (are-vendor {:model "gpt-6-sol"} :openai)
  (are-vendor {:model "chatgpt:gpt-6-sol"} :openai)
  (are-vendor {:model "claude-sonnet-5-5"} :anthropic)
  (are-vendor {:model "opus"} :anthropic)
  (are-vendor {:model "kimi-k3"} :moonshot)
  (are-vendor {:provider "codex" :model "whatever"} :openai)
  (are-vendor {:provider "venice" :model "claude-sonnet-5-5"} nil)
  (are-vendor {:provider "openai" :model "gpt-5.5"} nil)
  (are-vendor {:model "venice:qwen3"} nil)
  (are-vendor {:model "openai/gpt-oss-120b"} nil)
  (are-vendor {} nil))

(def ^:private t0 1800000000000)

;;; ------------------------------------------------------------ rate limit

(defn- ledger-at [vendor at wait-ms]
  (ledger/record {} vendor at wait-ms))

(deftest a-recent-429-refuses-then-delays-then-clears
  (let [l (ledger-at :openai t0 1000)
        gpt (assoc base :model "gpt-6-sol")]
    (testing "inside the window and more than the max delay away: refuse"
      (let [v (gate/rate-limit-verdict :spawn gpt l (+ t0 5000))]
        (is (= 25 (:retry-after-s v)))
        (is (re-find #"ChatGPT \(openai\) subscription is rate-limited .* retry after 25 s"
                     (gate/rate-limit-refusal :spawn v)))))
    (testing "near the end of the window: a bounded delay"
      (is (= 5000 (:delay-ms (gate/rate-limit-verdict :spawn gpt l (+ t0 25000))))))
    (testing "past the window: nothing"
      (is (nil? (gate/rate-limit-verdict :spawn gpt l (+ t0 31000)))))
    (testing "another vendor is unaffected"
      (is (nil? (gate/rate-limit-verdict :spawn (assoc base :model "claude-sonnet-5-5") l (+ t0 5000))))
      (is (nil? (gate/rate-limit-verdict :spawn base l (+ t0 5000)))))))

(def ^:private sao-paulo (java.time.ZoneId/of "America/Sao_Paulo"))

(deftest a-refusal-says-which-claim-model-and-reset-and-how-out
  (let [reset (+ t0 (* 6 24 3600 1000))
        l (ledger/record {} :anthropic t0 (- reset t0) 30000
                         {:claim "seven_day" :model "claude-opus-5-5" :reset-ms reset
                          :extra-usage :disabled})
        v (gate/rate-limit-verdict :spawn (assoc base :model "claude-sonnet-5-5") l (+ t0 1000))
        why (gate/rate-limit-why v sao-paulo)
        msg (gate/rate-limit-refusal :spawn v sao-paulo)]
    (is (= {:vendor :anthropic :claim "seven_day" :model "claude-opus-5-5"
            :recorded-at "2027-01-15 05:00 -03:00" :opens-at "2027-01-21 05:00 -03:00"
            :opens-by :provider-reset :extra-usage :disabled :count 1 :scope :vendor
            :clear-with "(hive-agent.llm.rate-limit-ledger/operator-clear! :anthropic \"seven_day\")"}
           (dissoc why :retry-after-s)))
    (doseq [s ["claim seven_day" "from model claude-opus-5-5" "recorded 2027-01-15 05:00 -03:00"
               "opens at 2027-01-21 05:00 -03:00" "the provider's reset" "extra usage is OFF"
               "refuses EVERY Claude (anthropic) model" "token refresh does not help"
               "rate-limit-ledger/operator-clear! :anthropic \"seven_day\""]]
      (is (str/includes? msg s) s))
    (is (not (re-find #"(?i)token [a-z0-9]{20}|bearer|sk-" msg)) "no credential in it")))

(deftest a-refusal-with-no-claim-says-unknown
  (let [v (gate/rate-limit-verdict :spawn (assoc base :model "gpt-6-sol")
                                   (ledger/record {} :openai t0 nil) t0)
        why (gate/rate-limit-why v sao-paulo)]
    (is (= ["unknown" "unknown" :unknown :cooldown] ((juxt :claim :model :extra-usage :opens-by) why)))
    (is (= "(hive-agent.llm.rate-limit-ledger/operator-clear! :openai)" (:clear-with why)))
    (is (str/includes? (gate/rate-limit-refusal :spawn v sao-paulo) "on claim unknown"))))

(deftest no-entry-no-refusal
  (is (nil? (gate/rate-limit-verdict :spawn (assoc base :model "claude-opus-5-5") {} t0)))
  (is (nil? (gate/rate-limit-why nil sao-paulo)))
  (is (nil? (gate/rate-limit-refusal :spawn nil sao-paulo))))

(deftest the-request-fsm-records-the-429s-evidence
  (let [reset-s (quot (+ t0 (* 6 24 3600 1000)) 1000)
        responses (atom [{:status 429 :headers {"retry-after" "1"
                                                "anthropic-ratelimit-unified-representative-claim" "seven_day"
                                                "anthropic-ratelimit-unified-reset" (str reset-s)
                                                "anthropic-ratelimit-unified-overage-disabled-reason" "org_level_disabled"
                                                "authorization" "Bearer secret"}
                          :body "{}"}
                         {:status 200 :headers {} :body "{}"}])]
    (binding [ledger/*now* (constantly t0)
              fsm/*http-post* (fn [_ _] (let [r (first @responses)] (swap! responses rest) r))]
      (fsm/do-request {} {:model "claude-opus-5-5"} false {:sleep-fn (fn [_])})
      (is (= {:at t0 :until (+ t0 30000) :count 1 :claim "seven_day" :model "claude-opus-5-5"
              :reset-ms (* 1000 reset-s) :extra-usage :disabled}
             (:anthropic (ledger/snapshot)))))))

(deftest a-success-leaves-the-ledger-alone
  (binding [ledger/*now* (constantly t0)
            fsm/*http-post* (fn [_ _] {:status 200 :headers {} :body "{}"})]
    (ledger/record-429! :anthropic (* 6 24 3600 1000) {:claim "seven_day"})
    (let [before (ledger/snapshot)]
      (fsm/do-request {} {:model "claude-opus-5-5"} false {:sleep-fn (fn [_])})
      (is (= before (ledger/snapshot))))))

(deftest a-malformed-reset-is-no-reset-and-never-throws
  (doseq [raw ["99999999999999999999" "9223372036854775807" "-5" "soon" "" "1e9"]]
    (let [resp {:status 429 :headers {"anthropic-ratelimit-unified-reset" raw
                                      "anthropic-ratelimit-unified-representative-claim" "five_hour"}}]
      (is (= {:claim "five_hour"} (fsm/rate-limit-evidence resp {})) raw)))
  (is (= {} (fsm/rate-limit-evidence nil nil)))
  (is (= {} (fsm/rate-limit-evidence {:headers {nil 1}} {:model nil}))))

(deftest a-batch-takes-the-worst-vendor-of-its-operations
  (let [l (-> {} (ledger/record :anthropic t0 1000) (ledger/record :openai (- t0 22000) 1000))
        params {:operations [(assoc base :model "gpt-6-sol") {:type "ling" :cwd "/tmp"}]
                :model "claude-sonnet-5-5"}]
    (testing "op 1 inherits the outer model (anthropic, refusing); op 0 openai would only delay"
      (is (= 30 (:retry-after-s (gate/rate-limit-verdict :batch-spawn params l t0)))))))

(deftest gate-reads-the-live-ledger-through-the-clock-port
  (let [now (atom t0)
        slept (atom [])]
    (binding [ledger/*now* (fn [] @now)
              gate/*sleep* (fn [ms] (swap! slept conj ms))]
      (ledger/record-429! :openai 2000)
      (reset! now (+ t0 1000))
      (let [msg (gate/gate :spawn (assoc base :model "gpt-6-sol"))]
        (is (str/includes? msg "retry after 29 s"))
        (is (str/includes? msg "HTTP 429 seen 1 time, last 1 s ago")))
      (reset! now (+ t0 22000))
      (is (nil? (gate/gate :spawn (assoc base :model "gpt-6-sol"))))
      (is (= [8000] @slept) "waited out the remainder instead of refusing")
      (is (nil? (gate/gate :batch-spawn {:operations [(assoc base :model "gpt-6-sol")] :dry_run true}))
          "a dry run is never held back")
      (is (= [8000] @slept)))))

(deftest the-request-fsm-feeds-the-ledger-on-429
  (let [responses (atom [{:status 429 :headers {"retry-after" "3"} :body "{}"}
                         {:status 200 :headers {} :body "{}"}])]
    (binding [ledger/*now* (constantly t0)
              fsm/*http-post* (fn [_ _] (let [r (first @responses)] (swap! responses rest) r))]
      (fsm/do-request {} {} false {:url "https://example.invalid" :vendor :openai
                                   :sleep-fn (fn [_])})
      (is (= {:at t0 :until (+ t0 30000) :count 1} (:openai (ledger/snapshot)))))
    (testing "no :url means the Anthropic subscription"
      (reset! responses [{:status 429 :headers {"retry-after" "40"} :body "{}"}
                         {:status 200 :headers {} :body "{}"}])
      (binding [ledger/*now* (constantly t0)
                fsm/*http-post* (fn [_ _] (let [r (first @responses)] (swap! responses rest) r))]
        (fsm/do-request {} {} false {:sleep-fn (fn [_])})
        (is (= (+ t0 40000) (:until (:anthropic (ledger/snapshot)))))))
    (testing "a keyed provider with a :url and no :vendor records nothing"
      (ledger/clear!)
      (reset! responses [{:status 429 :headers {} :body "{}"} {:status 200 :headers {} :body "{}"}])
      (binding [fsm/*http-post* (fn [_ _] (let [r (first @responses)] (swap! responses rest) r))]
        (fsm/do-request {} {} false {:url "https://example.invalid" :sleep-fn (fn [_])})
        (is (= {} (ledger/snapshot)))))))

;;; ------------------------------------------- recursion: a parent is required

(deftest a-ling-spawn-with-no-parent-is-refused
  (let [msg (gate/parent-required-refusal :spawn {:type "ling" :cwd "/tmp/x"})]
    (is (string? msg))
    (is (str/includes? msg "nothing was spawned"))
    (is (str/includes? msg "a ling needs a parent"))
    (testing "it says what to pass"
      (is (str/includes? msg "parent=\"<coordinator-id or ling-id>\"")))
    (testing "and why it matters"
      (is (str/includes? msg "ds-rev-domain13"))
      (is (str/includes? msg "ds-rev-spi45")))))

(deftest a-blank-parent-counts-as-no-parent
  (doseq [blank [nil "" "   "]]
    (is (string? (gate/parent-required-refusal :spawn (assoc base :parent blank))) (pr-str blank))
    (is (nil? (gate/spawn-parent (assoc base :parent blank))))))

(deftest a-coordinator-id-or-a-ling-id-both-count-as-a-parent
  (doseq [p ["coordinator:381888cc" "swarm-worker-17" "lead-swarm-hierarchy"]]
    (is (nil? (gate/parent-required-refusal :spawn (assoc base :parent p))) p)))

(deftest the-host-stamped-caller-is-a-parent
  (let [bare (dissoc base :parent)]
    (testing "a lane that names itself needs no explicit parent"
      (is (nil? (gate/parent-required-refusal :spawn (assoc bare :_caller_id "coordinator:381888cc"))))
      (is (nil? (gate/parent-required-refusal :spawn (assoc bare "_caller_id" "ling-7")))))
    (testing "a blank caller is nobody"
      (is (string? (gate/parent-required-refusal :spawn (assoc bare :_caller_id "  ")))))
    (testing "the caller is never a parent when the parent param names one"
      (is (= "lead" (gate/spawn-parent (assoc base :parent "lead" :_caller_id "coordinator:1")))))))

(deftest a-non-ling-spawn-needs-no-parent
  (is (nil? (gate/parent-required-refusal :spawn (dissoc base :type)))
      "no type names no ling")
  (is (nil? (gate/parent-required-refusal :spawn {:cwd "/tmp/x" :type "coordinator"}))))

(deftest a-batch-refuses-the-whole-thing-when-one-op-has-no-parent
  (let [msg (gate/parent-required-refusal
             :batch-spawn {:operations [(assoc base :parent "coordinator:1")
                                        (dissoc base :parent)
                                        (dissoc base :parent)]})]
    (is (string? msg))
    (is (str/includes? msg "agent batch-spawn refused, nothing was spawned"))
    (is (str/includes? msg "operations[1], operations[2]"))
    (is (not (str/includes? msg "operations[0]")))))

(deftest a-batch-whose-outer-call-names-the-parent-passes
  (is (nil? (gate/parent-required-refusal
             :batch-spawn {:parent "coordinator:1" :operations [(dissoc base :parent)]})))
  (testing "a batch with no parentless op passes"
    (is (nil? (gate/parent-required-refusal
               :batch-spawn {:operations [(assoc base :parent "l-1") (assoc base :parent "l-2")]})))))

(deftest a-dry-run-is-still-held-to-the-parent-rule
  (is (string? (gate/parent-required-refusal
                :batch-spawn {:dry_run true :operations [(dissoc base :parent)]}))
      "a plan that cannot be attributed should say so before it is reviewed"))

;;; ------------------------------------------------ recursion: depth and fan-out

(def ^:private bounds (gate/limits nil))

(defn- chain-of
  "Registry rows for IDS given ROOT FIRST, answered as `parent-chain` answers
   them: NEAREST FIRST, each row at its recorded depth (the root at 0) and
   pointing at the row above it.

   (chain-of [\"c\" \"lead\" \"w1\"]) =>\n     [{:slave/id \"w1\" :slave/depth 2 :slave/parent \"lead\"}\n      {:slave/id \"lead\" :slave/depth 1 :slave/parent \"c\"}\n      {:slave/id \"c\" :slave/depth 0}]"
  [ids]
  (let [ids (vec ids)]
    (->> ids
         (map-indexed (fn [i id]
                        (cond-> {:slave/id id :slave/depth i}
                          (pos? i) (assoc :slave/parent (nth ids (dec i))))))
         reverse
         vec)))

(deftest the-defaults-are-three-deep-and-six-wide
  (is (= {:max-depth 3 :max-children 6} bounds))
  (testing "a configured value is read, a nonsense one falls back"
    (is (= {:max-depth 5 :max-children 8} (gate/limits {:max-depth 5 :max-children 8})))
    (is (= bounds (gate/limits {:max-depth 0 :max-children -2})))
    (is (= bounds (gate/limits {:max-depth "4" :max-children nil})))))

(deftest depth-is-read-from-the-chain
  (is (= 0 (gate/parent-depth [])) "no row is root-level: no evidence, no refusal")
  (is (= 1 (gate/parent-depth [{:slave/id "lead" :slave/depth 1}])))
  (testing "a row without a depth is derived from an ancestor that has one"
    (is (= 3 (gate/parent-depth [{:slave/id "w" :slave/parent "l"}
                                 {:slave/id "l" :slave/depth 2}]))))
  (testing "a chain with no depth anywhere is a ling's floor, never the coordinator"
    (is (= 1 (gate/parent-depth [{:slave/id "w" :slave/parent "l"}
                                 {:slave/id "l"}])))))

(deftest a-spawn-at-the-depth-limit-is-allowed
  (testing "parent at depth 2 -> child at 3, which is the bound"
    (is (nil? (gate/depth-refusal {:type "ling" :name "w2"}
                                  (chain-of ["coordinator:1" "lead" "w1"])
                                  bounds))))
  (testing "a parent with no row at all is depth 0"
    (is (nil? (gate/depth-refusal {:type "ling"} [] bounds)))))

(deftest a-spawn-over-the-depth-limit-is-refused
  (let [v (gate/depth-refusal {:type "ling" :name "w3"}
                              (chain-of ["coordinator:1" "lead" "w1" "w2"])
                              bounds)]
    (is (map? v))
    (is (= :max-depth (:limit v)))
    (is (= 3 (:parent-depth v)))
    (is (= 4 (:child-depth v)))
    (is (= 3 (:max-depth v)))
    (testing "the refusal names the chain, root first"
      (is (= ["coordinator:1" "lead" "w1" "w2"] (:chain v)))
      (is (str/includes? (:message v) "coordinator:1 -> lead -> w1 -> w2 -> w3")))
    (testing "and the limit, and how to raise it"
      (is (str/includes? (:message v) "past the bound of 3"))
      (is (str/includes? (:message v) "raise the bound with"))
      (is (str/includes? (:message v) ":max-depth 4")))))

(deftest fan-out-at-the-limit-is-refused-and-over-too
  (let [p {:type "ling" :name "w7" :parent "lead"}]
    (testing "five children: room for one more"
      (is (nil? (gate/fanout-refusal p "lead" 5 bounds))))
    (testing "six children: the bound"
      (let [v (gate/fanout-refusal p "lead" 6 bounds)]
        (is (= :max-children (:limit v)))
        (is (= 6 (:child-count v)))
        (is (= "lead" (:parent v)))
        (is (str/includes? (:message v) "already holds 6 live children, the bound of 6 per parent"))
        (is (str/includes? (:message v) "this spawn of w7 would be one more"))
        (is (str/includes? (:message v) "raise the bound with"))
        (is (str/includes? (:message v) ":max-children 7"))))
    (testing "seven children is still over"
      (is (= 7 (:child-count (gate/fanout-refusal p "lead" 7 bounds)))))
    (testing "no count is no evidence"
      (is (nil? (gate/fanout-refusal p "lead" nil bounds))))))

(deftest the-verdict-checks-depth-before-fan-out
  (let [deep (chain-of ["c" "lead" "w1" "w2"])]
    (is (= :max-depth (:limit (gate/depth-and-fanout-verdict
                               {:type "ling"} "w2" deep 99 bounds))))
    (is (= :max-children (:limit (gate/depth-and-fanout-verdict
                                  {:type "ling"} "lead" (chain-of ["lead" "c"]) 6 bounds))))
    (is (nil? (gate/depth-and-fanout-verdict
               {:type "ling"} "lead" (chain-of ["lead" "c"]) 5 bounds)))))

(deftest parent-chain-walks-nearest-first-and-terminates-on-a-cycle
  (let [rows {"c" {:slave/id "c" :slave/depth 0}
              "lead" {:slave/id "lead" :slave/depth 1 :slave/parent "c"}
              "w" {:slave/id "w" :slave/depth 2 :slave/parent "lead"}}]
    (let [rs (vals rows)]
      (is (= ["w" "lead" "c"]
             (map :slave/id (gate/parent-chain (gate/rows->index rs) (gate/rows->parents rs) "w"))))
      (is (= [] (gate/parent-chain {} {} "ghost")) "no row: no chain, no evidence"))
    (testing "a cycle cannot spin"
      (let [loop-rows [{:slave/id "a" :slave/parent "b"}
                       {:slave/id "b" :slave/parent "a"}]]
        (is (= 2 (count (gate/parent-chain (gate/rows->index loop-rows)
                                          (gate/rows->parents loop-rows) "a"))))))
    (testing "the walk is bounded"
      (let [long-rows (for [i (range 20)]
                        {:slave/id (str i) :slave/parent (str (inc i))})]
        (is (= gate/max-chain
               (count (gate/parent-chain (gate/rows->index long-rows)
                                         (gate/rows->parents long-rows) "0"))))))))

(deftest the-parent-link-is-read-in-every-shape-the-registry-uses
  ;; the lead's point: get-all-slaves rows carry :slave/parent-id, and
  ;; :slave/parent as an id OR a nested entity. A reader understanding only one
  ;; shape ends the chain early, UNDER-counts depth, and lets a spawn through.
  (let [rows [{:slave/id "c" :slave/depth 0}
              {:slave/id "lead" :slave/depth 1 :slave/parent-id "c"}
              {:slave/id "w1" :slave/depth 2 :slave/parent {:slave/id "lead"}}]
        by-id (gate/rows->index rows)
        parents (gate/rows->parents rows)]
    (testing ":slave/parent-id is walked"
      (is (= ["lead" "c"] (map :slave/id (gate/parent-chain by-id parents "lead")))))
    (testing "a nested-entity :slave/parent is walked"
      (is (= ["w1" "lead" "c"] (map :slave/id (gate/parent-chain by-id parents "w1")))))
    (testing "so the depth is NOT under-counted"
      (is (= 1 (gate/parent-depth (gate/parent-chain by-id parents "lead"))))
      (is (= 2 (gate/parent-depth (gate/parent-chain by-id parents "w1")))))))

;;; ------------------------------------------------------------- reserved ports

(def ^:private reserved #{7924 8131 8132 9641 7931})

(deftest every-bind-shape-of-a-reserved-port-is-refused
  (doseq [[label task] [["nrepl"                 "clojure -M:nrepl --port 7924"]
                        ["clj -M:nrepl"           "clj -M:nrepl :port 7924"]
                        ["lein repl"             "lein repl :port 7924"]
                        ["-e start-server"        "clojure -M -e \"(start-server :port 7924)\""]
                        ["--port"                "start a repl --port 7924"]
                        ["--port="               "start a repl --port=7924"]
                        [":port"                 "start a repl :port 7924"]
                        ["-Dnrepl.port"          "java -Dnrepl.port=7924 clojure.main"]
                        ["bare after :port-ish"  "start-server :port 7924 junk"]]]
    (let [v (gate/reserved-port-refusal {:type "ling" :task task} reserved)]
      (is (map? v) label)
      (is (= 7924 (:port v)) label)
      (is (str/includes? (:message v) "7924")))
    (testing (str label " names the port and how out")
      (let [m (:message (gate/reserved-port-refusal {:type "ling" :task task} reserved))]
        (is (str/includes? m "RESERVED"))
        (is (str/includes? m "7960 or above"))))))

(deftest every-reserved-port-is-caught-not-just-7924
  (doseq [p [7924 8131 8132 9641 7931]]
    (let [v (gate/reserved-port-refusal {:type "ling" :task (str "nrepl --port " p)} reserved)]
      (is (= p (:port v)) (str p)))))

(deftest a-read-of-a-reserved-port-passes
  (doseq [task ["ss reply 7924"
                "ss -ltnp | grep 7924"
                "curl localhost:7924"
                "curl -s http://127.0.0.1:7924/health"
                "nc -z 127.0.0.1 7924"
                "lsof -i :7924"
                "ps aux | grep 7924"
                "the 7924 bind incident is written up in the card"]]
    (is (nil? (gate/reserved-port-refusal {:type "ling" :task task} reserved)) task)))

(deftest a-free-port-in-the-ling-band-passes
  (doseq [task ["nrepl --port 7962" "clojure -M:nrepl :port 7964"
                "java -Dnrepl.port=7970 clojure.main"]]
    (is (nil? (gate/reserved-port-refusal {:type "ling" :task task} reserved)) task)))

(deftest a-brief-the-gate-cannot-read-passes
  (testing "fail-open: never deny a spawn for a task the gate could not parse"
    (doseq [params [{:type "ling"}
                    {:type "ling" :task nil}
                    {:type "ling" :task ""}
                    {:type "ling" :task "   "}
                    {:type "ling" :task 42}
                    {:type "ling" :task ["--port" 7924]}]]
      (is (nil? (gate/reserved-port-refusal params reserved)) (pr-str params)))))

(deftest the-prompt-is-read-when-there-is-no-task
  (is (= 7924 (:port (gate/reserved-port-refusal
                      {:type "ling" :prompt "nrepl --port 7924"} reserved)))))

(deftest the-reserved-set-comes-from-config-and-falls-back
  (is (= #{7924 8131 8132 9641 7931} (gate/reserved-ports nil)))
  (is (= #{7000} (gate/reserved-ports [7000])) "an operator override wins")
  (is (= #{7000 7001} (gate/reserved-ports [7000 "7001"])) "strings are read too")
  (is (= #{7924 8131 8132 9641 7931} (gate/reserved-ports [])) "empty is the defaults")
  (is (= #{7924 8131 8132 9641 7931} (gate/reserved-ports ["nonsense"]))))

(deftest a-batch-cannot-smuggle-a-reserved-bind-into-one-op
  (let [msg (gate/reserved-port-refusal-verb
             :batch-spawn
             {:operations [{:type "ling" :task "do docs"}
                           {:type "ling" :task "nrepl --port 7924"}]}
             reserved)]
    (is (= 7924 (:port msg)))))

(deftest the-gate-refuses-a-reserved-bind-through-the-live-port
  (binding [gate/*reserved-ports* (constantly reserved)]
    (let [msg (gate/gate :spawn {:type "ling" :parent "coordinator:1"
                                 :task "nrepl --port 7924"})]
      (is (string? msg))
      (is (str/includes? msg "RESERVED"))
      (is (str/includes? msg "7960 or above")))))

;;; ------------------------------------- recursion through the gate boundary

(defn- gate-with
  "`(gate verb params)` against ROWS. The registry port answers the ROWS as one
   read, which is how the boundary reads it. Host memory, the resume check and
   the ledger are all made silent: this is about recursion only."
  [rows verb params]
  (let [rs (if (map? rows) (vals rows) rows)]
    (binding [gate/*slave-rows* (constantly rs)
              gate/*limits* (constantly bounds)
              gate/*check-resume* (constantly nil)
              gate/*reserved-ports* (constantly #{})
              gate/*host-reading* (constantly nil)]
      (gate/gate verb params))))

(deftest the-gate-refuses-a-depth-past-the-bound-through-the-registry
  (let [rows {"c" {:slave/id "c" :slave/depth 0}
              "lead" {:slave/id "lead" :slave/depth 1 :slave/parent "c"}
              "w1" {:slave/id "w1" :slave/depth 2 :slave/parent "lead"}
              "w2" {:slave/id "w2" :slave/depth 3 :slave/parent "w1"}}]
    (testing "spawning under w2 would be depth 4"
      (let [msg (gate-with rows :spawn {:type "ling" :parent "w2" :name "w3"})]
        (is (string? msg))
        (is (str/includes? msg "past the bound of 3"))
        (is (str/includes? msg "c -> lead -> w1 -> w2 -> w3"))
        (is (str/includes? msg "raise the bound with"))))
    (testing "spawning under w1 is depth 3: allowed"
      (is (nil? (gate-with rows :spawn {:type "ling" :parent "w1" :name "w2b"}))))))

(deftest the-gate-refuses-fan-out-past-the-bound-through-the-registry
  (let [rows (into {"lead" {:slave/id "lead" :slave/depth 1}}
                   (for [i (range 6)]
                     [(str "k" i) {:slave/id (str "k" i) :slave/parent "lead" :slave/depth 2}]))]
    (let [msg (gate-with rows :spawn {:type "ling" :parent "lead" :name "k7"})]
      (is (string? msg))
      (is (str/includes? msg "already holds 6 live children"))
      (is (str/includes? msg ":max-children 7")))))

(deftest a-batch-cannot-walk-past-the-bound-one-op-at-a-time
  (let [five (for [i (range 5)] {:slave/id (str "k" i) :slave/parent "lead" :slave/depth 2})
        rows (into {"lead" {:slave/id "lead" :slave/depth 1}}
                   (map (fn [r] [(:slave/id r) r]) five))
        params {:operations [{:type "ling" :parent "lead"}   ; 6th: allowed
                             {:type "ling" :parent "lead"}]}] ; 7th: over
    (let [msg (gate-with rows :batch-spawn params)]
      (is (string? msg))
      (is (str/includes? msg "already holds 6 live children")))))

(deftest an-unreadable-registry-fails-open
  (testing "no registry port and no hive-mcp: no evidence, so the spawn is allowed"
    (binding [gate/*slave-rows* nil
              gate/*limits* (constantly bounds)]
      (with-redefs [gate/registry-slave-rows (constantly nil)]
        (is (nil? (gate/depth-and-fanout-refusal :spawn {:type "ling" :parent "w"}))))))
  (testing "a registry that throws is no evidence either"
    (binding [gate/*slave-rows* (fn [] (throw (ex-info "store down" {})))
              gate/*limits* (constantly bounds)]
      (is (nil? (gate/depth-and-fanout-refusal :spawn {:type "ling" :parent "w"})))))
  (testing "a parent with no row is not refused"
    (binding [gate/*slave-rows* (constantly [{:slave/id "lead" :slave/depth 1}])
              gate/*limits* (constantly bounds)]
      (is (nil? (gate/depth-and-fanout-refusal :spawn {:type "ling" :parent "ghost"})))))
  (testing "an empty registry is no evidence"
    (binding [gate/*slave-rows* (constantly [])
              gate/*limits* (constantly bounds)]
      (is (nil? (gate/depth-and-fanout-refusal :spawn {:type "ling" :parent "lead"}))))))

(deftest the-recursion-contracts-hold
  (is (m/validate gate/Limits bounds))
  (is (m/validate gate/Chain (chain-of ["lead" "c"])))
  (is (m/validate gate/Chain nil))
  (is (m/validate gate/RecursionRefusal nil))
  (is (m/validate gate/RecursionRefusal
                  (gate/depth-refusal {:type "ling"} (chain-of ["w2" "w1" "l" "c"]) bounds))))
