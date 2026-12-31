(ns hive-agent.tools.tool-decision-test
  "GAP-TFLOW-TOOL-DECISION: every tool-call observation carries the guard or
   permission decision for that call (:decision/verdict :decision/source
   :decision/wait-ms :decision/reason), refused calls included.

   Fixtures are live decisions: `live-deny` is what the serving guard
   (hive-knowledge.guard.addon/decide, :mcp harness) answered on 2026-12-17
   for a ling's `bash grep -rn` over a source tree; `answered-ask` is the
   shape hive-knowledge.guard.ask/resolve-ask returns after the operator's
   yes (`granted`: :guard/verdict :allow, :guard/granted channel,
   :guard/would-verdict :ask); `shadowed-deny` is the :shadow-mode shape
   (:guard/shadowed? true, :guard/would-verdict :deny). Every call goes
   through the production entry `bridge/execute-tool-call` with the wire
   (OpenRouter JSON) arguments a model sends."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.guard-gate :as gate]
            [hive-agent.tools.observation :as observation]
            [hive-agent.sandbox.port]))

(def live-deny
  "Verbatim from the live :guard/decide seam (reason truncated by the probe)."
  {:guard/verdict    :deny
   :guard/reason     (str "this shell command is a TEXT SEARCH OVER SOURCE CODE: a recursive grep or rg over a source tree "
                          "or a repository, one narrowed to source files, one run with no path inside a repository, or a search of "
                          "one source file.\n\nRun instead: carto multi-search")
   :guard/rule-id    :guard/carto-first-no-shell-source-search
   :guard/citations  ["20260529133309-1805d6d4"]
   :guard/enforcing? true
   :guard/phase      :pre-tool})

(def answered-ask
  {:guard/verdict       :allow
   :guard/granted       :hivemind
   :guard/would-verdict :ask
   :guard/reason        "this call needs the operator's permission: push to a shared branch"
   :guard/rule-id       :guard/ask-before-push
   :guard/consent       {:approved-via :hivemind}
   :guard/approved-via  :hivemind
   :guard/enforcing?    true})

(def shadowed-deny
  {:guard/verdict       :allow
   :guard/shadowed?     true
   :guard/would-verdict :deny
   :guard/reason        "would refuse"
   :guard/rule-id       :guard/x})

(defn- wire-call [tool args]
  {:id "call_td" :function {:name tool :arguments (json/write-str args)}})

(defn- ctx [sink decide]
  (assoc (bridge/make-context {:cwd "/tmp" :agent-id "ling-td"})
         :grant-refusal nil
         :guard-decide decide
         :emit-observation #(swap! sink conj %)))

(deftest a-real-rule-denying-a-real-call-is-observed-with-its-decision
  (let [sink   (atom [])
        marker "/tmp/tool-decision-test-must-not-exist"
        out    (bridge/execute-tool-call
                (ctx sink (fn [_ _] live-deny))
                (wire-call "bash" {:command (str "grep -rn foo /home/alice/PP/hive/hive-agent/src; touch " marker)}))
        [o & more] @sink]
    (is (str/includes? (:content out) "REFUSED by the hive guard: bash"))
    (is (not (.exists (java.io.File. marker))) "the denied call never ran")
    (is (nil? more) "one observation for the refused call")
    (is (= "bash" (:tool o)))
    (is (= :deny (:decision/verdict o)))
    (is (= :guard/carto-first-no-shell-source-search (:decision/source o) (:decision/rule-id o)))
    (is (int? (:decision/wait-ms o)))
    (is (str/starts-with? (:decision/reason o) "this shell command is a TEXT SEARCH"))
    (is (<= (count (:decision/reason o)) gate/reason-limit) "a short reason, never the whole text")
    (is (not (str/includes? (:decision/reason o) "\n")) "first line only")))

(deftest an-answered-ask-records-the-user-and-the-consent-wait
  (let [sink (atom [])
        slow (fn [_ _] (Thread/sleep 40) answered-ask)
        out  (bridge/execute-tool-call (ctx sink slow) (wire-call "bash" {:command "echo pushed"}))
        [o]  @sink]
    (is (str/includes? (:content out) "pushed") "an answered ask runs")
    (is (= :answered (:decision/verdict o)))
    (is (= :user (:decision/source o)))
    (is (= :ask (:decision/would-verdict o)))
    (is (= :hivemind (:decision/granted o)))
    (is (<= 40 (:decision/wait-ms o)) "the consent wait is the seam's time")
    (is (<= (:decision/wait-ms o) (- (:at o) (:started-at o)))
        "the wait is inside the call's span, measured apart from execution")))

(deftest allow-warn-and-shadow-are-observed
  (testing "allow"
    (let [sink (atom [])]
      (bridge/execute-tool-call (ctx sink (fn [_ _] {:guard/verdict :allow})) (wire-call "bash" {:command "echo a"}))
      (is (= {:decision/verdict :allow :decision/source :guard}
             (dissoc (select-keys (first @sink) observation/decision-keys) :decision/wait-ms)))))
  (testing "warn runs and names its rule"
    (let [sink (atom [])]
      (bridge/execute-tool-call (ctx sink (fn [_ _] {:guard/verdict :warn :guard/reason "heads up" :guard/rule-id :guard/w}))
                                (wire-call "bash" {:command "echo w"}))
      (is (= [:warn :guard/w "heads up"]
             ((juxt :decision/verdict :decision/source :decision/reason) (first @sink))))))
  (testing "a shadowed refusal ran: allow, its would-be verdict kept, the rule as source"
    (let [sink (atom [])]
      (bridge/execute-tool-call (ctx sink (fn [_ _] shadowed-deny)) (wire-call "bash" {:command "echo s"}))
      (is (= [:allow :deny :guard/x]
             ((juxt :decision/verdict :decision/would-verdict :decision/source) (first @sink)))))))

(deftest hive-agent-gates-and-unjudged-calls-are-observed
  (testing "a grant refusal is a :deny from :grant with no guard wait"
    (let [sink (atom [])
          c    (assoc (ctx sink (fn [_ _] (throw (ex-info "must not be asked" {}))))
                      :grant-refusal (fn [_ _ _] "REFUSED by grant: bash is not in this ling's grant"))]
      (bridge/execute-tool-call c (wire-call "bash" {:command "ls"}))
      (is (= [:deny :grant 0 "REFUSED by grant: bash is not in this ling's grant"]
             ((juxt :decision/verdict :decision/source :decision/wait-ms :decision/reason) (first @sink))))))
  (testing "a seam that throws: the call ran unjudged, and says so"
    (let [sink (atom [])]
      (bridge/execute-tool-call (ctx sink (fn [_ _] (throw (ex-info "boom" {})))) (wire-call "bash" {:command "echo u"}))
      (is (= [:unjudged :seam-threw] ((juxt :decision/verdict :decision/source) (first @sink))))))
  (testing "no seam at all"
    (is (= {:decision/verdict :unjudged :decision/source :no-seam :decision/wait-ms 0}
           (:decision (gate/judge nil {} "bash" {}))))))

(deftest decision-of-is-pure-and-total
  (is (= {:decision/verdict :deny :decision/source :guard/r :decision/wait-ms 7
          :decision/reason "no" :decision/rule-id :guard/r}
         (gate/decision-of {:guard/verdict :deny :guard/reason "no" :guard/rule-id :guard/r} 7)))
  (is (= :hook (:decision/source (gate/decision-of (assoc answered-ask :guard/granted :harness-prompt) 0))))
  (is (= :permission (:decision/source (gate/decision-of (assoc answered-ask :guard/granted :session) 0))))
  (is (= :user (:decision/source (gate/decision-of {:guard/verdict :deny :guard/would-verdict :ask
                                                    :guard/reason "asked, refused" :guard/rule-id :guard/a} 0)))
      "an ask the operator refused is a :deny settled by the user")
  (testing "the builder keeps only :decision/* keys"
    (let [o (observation/tool-observation {} {:tool "t" :input {} :started-at 1 :at 2
                                              :decision {:decision/verdict :deny :secret "x"}}
                                          "refused")]
      (is (= :deny (:decision/verdict o)))
      (is (not (contains? o :secret))))))

(deftest a-refused-call-reaches-the-execute-tool-span
  ;; The production path of the loop: bridge/execute-tool-calls (what
  ;; hive-agent.loop.turn.llm/execute-tools calls) -> loop.observe/
  ;; tool-result-record (what turn.tool-step/process! hands the observers) ->
  ;; sixth-sense.otel/tool-result-span.
  (let [c     (assoc (bridge/make-context {:cwd "/tmp" :agent-id "ling-td"})
                     :grant-refusal nil :emit-observation nil
                     :guard-decide (fn [_ _] live-deny))
        calls [(wire-call "bash" {:command "grep -rn foo src"})]
        [res] (bridge/execute-tool-calls c calls)
        rec   ((requiring-resolve 'hive-agent.loop.observe/tool-result-record)
               {:agent-id "ling-td" :run-id "run-1" :turn 1} (first calls) res)
        span  ((requiring-resolve 'hive-agent.sixth-sense.otel/tool-result-span)
               rec {:agent-name "ling-td" :end-ns 1})
        attrs (:attributes span)]
    (is (not (contains? res :tool/decision)) "the wire message carries no extra key")
    (is (= :deny (get-in rec [:decision :decision/verdict])))
    (is (= "ERROR" (:status span)))
    (is (= "guard_refused" (get attrs "error.type")))
    (is (= "deny" (get attrs "hive.tool.decision.verdict")))
    (is (= "guard/carto-first-no-shell-source-search"
           (get attrs "hive.tool.decision.rule_id") (get attrs "hive.tool.decision.source")))
    (is (int? (get attrs "hive.tool.decision.wait_ms")))
    (is (not-any? #(str/includes? (str %) "TEXT SEARCH") (vals attrs))
        "no reason text (it may quote the call) in span attributes")
    (testing "an allowed call is not an error span"
      (let [c2    (assoc c :guard-decide (fn [_ _] {:guard/verdict :allow}))
            calls [(wire-call "bash" {:command "echo ok"})]
            [res] (bridge/execute-tool-calls c2 calls)
            rec   ((requiring-resolve 'hive-agent.loop.observe/tool-result-record) {} (first calls) res)
            span  ((requiring-resolve 'hive-agent.sixth-sense.otel/tool-result-span) rec {:end-ns 1})]
        (is (= "UNSET" (:status span)))
        (is (= "allow" (get-in span [:attributes "hive.tool.decision.verdict"])))
        (is (nil? (get-in span [:attributes "error.type"])))))))

(deftest an-error-in-the-seam-or-a-gate-still-carries-a-decision
  (testing "the seam throws an Error (not an Exception)"
    (let [sink  (atom [])
          c     (ctx sink (fn [_ _] (throw (StackOverflowError. "deep"))))
          [res] (bridge/execute-tool-calls c [(wire-call "bash" {:command "echo e"})])
          [o & more] @sink]
      (is (nil? more))
      (is (= [:unjudged :gate-threw] ((juxt :decision/verdict :decision/source) o)))
      (is (= :gate-threw (:decision/source (:tool/decision (meta res)))))))
  (testing "the sandbox gate throws before any decision"
    (let [sink  (atom [])
          c     (assoc (ctx sink (fn [_ _] {:guard/verdict :allow})) :sandbox {:backend :x}
                       :sandbox-runner :not-a-runner)
          [res] (bridge/execute-tool-calls c [(wire-call "bash" {:command "echo g"})])
          [o]   @sink]
      (is (= :error (:outcome o)))
      (is (= [:unjudged :gate-threw] ((juxt :decision/verdict :decision/source) o)))
      (is (map? (:tool/decision (meta res)))))))

(deftest unresolved-ask-nil-verdict-and-redacted-reason
  (is (= [:unjudged :ask-unresolved]
         ((juxt :decision/verdict :decision/source)
          (gate/decision-of {:guard/verdict :ask :guard/rule-id :guard/a} 0)))
      "an :ask nobody answered ran without consent: not an :ask row")
  (is (= :unjudged (:decision/verdict (gate/decision-of {} 0))) "no nil-valued verdict")
  (let [r (:decision/reason (gate/decision-of {:guard/verdict :deny
                                               :guard/reason "curl -H \"Authorization: Bearer abcdefghijklmnopqrstuvwxyz0123\" x"}
                                              0))]
    (is (not (str/includes? r "abcdefghijklmnopqrstuvwxyz0123")) "a bearer token never reaches the observation")
    (is (str/includes? r "<redacted>"))))

(deftest a-consent-wait-cut-by-the-batch-never-dispatches
  ;; The seam blocks like an operator ask (on a latch nobody opens); the
  ;; batch's wait (500 ms) is shorter, so await-call cancels the worker
  ;; (interrupt). The call must not run, its observation must say
  ;; :interrupted (not :seam-threw), and the ling-facing stand-in must carry
  ;; a decision.
  (let [sink     (atom [])
        marker   (str "/tmp/tool-decision-interrupt-" (System/nanoTime))
        observed (promise)
        never    (java.util.concurrent.CountDownLatch. 1)
        blocking (fn [_ _] (.await never) {:guard/verdict :allow})
        c        (assoc (ctx sink blocking) :tool-timeout-ms 500
                        :emit-observation #(do (swap! sink conj %) (deliver observed %)))
        [res]    (bridge/execute-tool-calls c [(wire-call "bash" {:command (str "touch " marker) :timeout_ms 100})])]
    (is (str/includes? (:content res) "timed out"))
    (is (map? (:tool/decision (meta res))) "the timed-out stand-in carries a decision")
    (let [o (deref observed 5000 nil)
          d (:tool/decision (meta res))]
      (is (some? o) "the cancelled call was observed")
      ;; Whichever side records first (the batch's :timeout or the
      ;; interrupted worker's :interrupted) wins, and both agree on it.
      (is (= :unjudged (:decision/verdict o)))
      (is (contains? #{:timeout :interrupted} (:decision/source o)) "never :seam-threw")
      (is (= (select-keys o [:decision/verdict :decision/source])
             (select-keys d [:decision/verdict :decision/source]))
          "the stand-in and the observation agree"))
    (is (not (.exists (java.io.File. marker))) "the call never dispatched after the interrupt")
    (is (= 1 (count @sink)) "one observation")
    (testing "judge itself keeps the interrupt flag and answers a deny"
      (let [out     (promise)
            entered (java.util.concurrent.CountDownLatch. 1)
            t       (Thread. #(deliver out [(gate/judge (fn [_ _] (.countDown entered) (.await never))
                                                        {} "bash" {})
                                            (.isInterrupted (Thread/currentThread))]))]
        (.start t) (.await entered) (.interrupt t)
        (let [[j flag?] (deref out 5000 nil)]
          (is (= :deny (:verdict j)))
          (is (= gate/interrupted-text (:text j)))
          (is (= :interrupted (get-in j [:decision :decision/source])))
          (is flag? "the interrupt flag is set again, never consumed"))))))

(defn- flag-restoring-seam
  "A seam in the canonical Java idiom: it catches the InterruptedException,
   restores the flag and RETURNS an allow (what a gap/total seam does).
   `entered` is counted down once the seam blocks."
  [^java.util.concurrent.CountDownLatch entered]
  (fn [_ _]
    (.countDown entered)
    (try (Thread/sleep 3000) {:guard/verdict :allow}
         (catch InterruptedException _
           (.interrupt (Thread/currentThread))
           {:guard/verdict :allow}))))

(defn- interrupted-call-in-thread
  "Run `execute-tool-call` of CALL under SEAM on a fresh thread, interrupt it
   once the seam blocks, and answer [result observations flag-after?]."
  [call]
  (let [sink    (atom [])
        entered (java.util.concurrent.CountDownLatch. 1)
        out     (promise)
        t       (Thread. #(deliver out [(bridge/execute-tool-call (ctx sink (flag-restoring-seam entered)) call)
                                        (.isInterrupted (Thread/currentThread))]))]
    (.start t) (.await entered) (.interrupt t)
    (let [[res flag?] (deref out 5000 nil)]
      [res @sink flag?])))

(deftest a-seam-that-returns-with-the-interrupt-flag-set-never-dispatches
  ;; Verdict finding 1: the seam catches the
  ;; interrupt, restores the flag and returns :allow. `judge` must read the
  ;; flag after the seam returns and answer the :interrupted deny, so
  ;; run-gated never dispatches. The observation is emitted only after
  ;; run-call returned (after any dispatch), so waiting on it is waiting for
  ;; the worker to be done: the marker check after it is not a race.
  (doseq [[tool args-of] [["bash" #(hash-map :command (str "touch " %) :timeout_ms 100)]
                          ["file_write" #(hash-map :file_path % :content "written")]]]
    (testing (str tool ": a lone call whose worker is interrupted while the seam blocks")
      (let [marker (str "/tmp/tool-decision-flag-" tool "-" (System/nanoTime))
            [res obs flag?] (interrupted-call-in-thread (wire-call tool (args-of marker)))
            [o & more] obs]
        (is (not (.exists (java.io.File. marker))) "the call never dispatched")
        (is (= gate/interrupted-text (:content res)))
        (is (nil? more) "one observation")
        (is (= [:unjudged :interrupted] ((juxt :decision/verdict :decision/source) o)))
        (is (= :interrupted (:decision/source (:tool/decision (meta res)))))
        (is flag? "the interrupt flag is never cleared")))
    (testing (str tool ": under execute-tool-calls, the batch's wait cut by :tool-timeout-ms 300")
      (let [sink     (atom [])
            marker   (str "/tmp/tool-decision-batch-flag-" tool "-" (System/nanoTime))
            observed (promise)
            entered  (java.util.concurrent.CountDownLatch. 1)
            c        (assoc (ctx sink (flag-restoring-seam entered)) :tool-timeout-ms 300
                            :emit-observation #(do (swap! sink conj %) (deliver observed %)))
            [res]    (bridge/execute-tool-calls c [(wire-call tool (args-of marker))])
            o        (deref observed 5000 nil)]
        (is (str/includes? (:content res) "timed out"))
        (is (some? o) "the cancelled call was observed (its worker is done)")
        (is (not (.exists (java.io.File. marker))) "the call never ran after the batch gave up")
        (is (= 1 (count @sink)) "one observation")
        (is (= [:error gate/interrupted-text] ((juxt :outcome :error) o))
            "the worker answered the interrupted refusal, never an :ok")
        ;; First decision wins: the batch's :timeout or the worker's
        ;; :interrupted, the stand-in and the observation agreeing on it.
        (is (= :unjudged (:decision/verdict o)))
        (is (contains? #{:timeout :interrupted} (:decision/source o)))
        (is (= (select-keys o [:decision/verdict :decision/source])
               (select-keys (:tool/decision (meta res)) [:decision/verdict :decision/source]))))))
  (testing "judge itself: the seam returned :allow, the flag is set, so a deny"
    (let [entered (java.util.concurrent.CountDownLatch. 1)
          out     (promise)
          t       (Thread. #(deliver out [(gate/judge (flag-restoring-seam entered) {} "bash" {})
                                          (.isInterrupted (Thread/currentThread))]))]
      (.start t) (.await entered) (.interrupt t)
      (let [[j flag?] (deref out 5000 nil)]
        (is (= :deny (:verdict j)))
        (is (= gate/interrupted-text (:text j)))
        (is (= (gate/unjudged :interrupted (get-in j [:decision :decision/wait-ms])) (:decision j)))
        (is flag? "the flag is read, never cleared")))))

(deftest sandbox-and-carto-redirect-refusals-carry-their-gate-source
  (testing "a sandbox with no available runner refuses, observed as :deny :sandbox"
    (let [sink (atom [])
          c    (assoc (ctx sink (fn [_ _] (throw (ex-info "must not be asked" {}))))
                      :sandbox {:backend :nope}
                      :sandbox-runner (reify hive-agent.sandbox.port/ISandbox
                                        (available? [_] false)
                                        (exec! [_ _ _] (throw (ex-info "must not run" {})))))
          out  (bridge/execute-tool-call c (wire-call "bash" {:command "echo boxed"}))
          [o & more] @sink]
      (is (str/includes? (:content out) "sandbox backend unavailable"))
      (is (nil? more))
      (is (= [:deny :sandbox 0] ((juxt :decision/verdict :decision/source :decision/wait-ms) o)))
      (is (= :sandbox (:decision/source (:tool/decision (meta out)))))))
  (testing "file_write on existing Clojure source redirects to carto: :deny :carto-redirect"
    (let [sink (atom [])
          f    (java.io.File/createTempFile "tool-decision" ".clj")
          _    (spit f "(ns x)")
          c    (ctx sink (fn [_ _] (throw (ex-info "must not be asked" {}))))
          out  (bridge/execute-tool-call c (wire-call "file_write" {:file_path (str f) :content "(ns y)"}))
          [o]  @sink]
      (is (= "(ns x)" (slurp f)) "the redirected write ran nothing")
      (is (= [:deny :carto-redirect 0] ((juxt :decision/verdict :decision/source :decision/wait-ms) o)))
      (is (= :carto-redirect (:decision/source (:tool/decision (meta out)))))
      (.delete f))))

(deftest a-first-class-carto-tool-with-bad-args-is-a-carto-translate-deny
  ;; Verdict finding 3 (mutation M5): read_form
  ;; without :file cannot be translated into its `code` call; it is refused
  ;; before any gate, and the observation names :carto-translate.
  (let [sink (atom [])
        c    (ctx sink (fn [_ _] (throw (ex-info "must not be asked" {}))))
        out  (bridge/execute-tool-call c (wire-call "read_form" {:name "foo"}))
        [o & more] @sink]
    (is (str/starts-with? (:content out) "Error: "))
    (is (nil? more) "one observation")
    (is (= "read_form" (:tool o)))
    (is (= [:deny :carto-translate 0] ((juxt :decision/verdict :decision/source :decision/wait-ms) o)))
    (is (string? (:decision/reason o)))
    (is (= :carto-translate (:decision/source (:tool/decision (meta out)))))))
