;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.errors
  "Semantic classification of LLM provider errors.

   Ported from eca.llm-providers.errors (clones-ref/eca). Decouples
   error classification from retry orchestration: providers report
   structured `{:status :body :message :exception}` maps; this ns
   maps them to a stable `:error/type` enum that retry policies and
   UI surfaces can dispatch on.

   Types:
     :context-overflow  — prompt exceeds model context window
     :rate-limited      — 429 or rate-limit pattern in body/message
     :overloaded        — provider overloaded (503, 529, transient)
     :auth              — 401/403 — token rejected
     :retryable-custom  — matched a user-configured retry rule
     :unknown           — unclassified

   Replaces the opaque `#{429 529 402}` status set in
   `hive-agent.llm.request-fsm` with a typed taxonomy that also
   handles SSE-stream errors where HTTP status is unavailable
   (status nil, body/message carry the signal).

   Reference: clones-ref/eca/src/eca/llm_providers/errors.clj."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Pattern banks — case-insensitive matchers shared across providers
;; =============================================================================

(def context-overflow-patterns
  "Regex bank for context-window overflow across providers. Public: the one
   place that knows how providers word a context overflow, so a module that
   must recognise one in free text (a shout, a transcript line) reuses this
   bank instead of keeping a copy that drifts. Note: hive-agent.sixth-sense
   .classes still carries its own copy (context-death-patterns) and should
   switch to this var."
  [#"(?i)prompt is too long"
   #"(?i)too many tokens"
   #"(?i)context.length.exceeded"
   #"(?i)maximum context length"
   #"(?i)content.*?too.*?large"
   #"(?i)request too large"
   #"(?i)token limit"
   #"(?i)input is too long"
   #"(?i)exceeds? the? ?(?:max(?:imum)?|model).{0,20}(?:token|context)"])

(def ^:private rate-limited-patterns
  "Regex bank for rate-limit signals across providers."
  [#"(?i)rate.*?limit"
   #"(?i)too many requests"
   #"(?i)throttl"
   #"(?i)overloaded_error"])

(def ^:private overloaded-patterns
  "Regex bank for transient infrastructure errors."
  [#"(?i)remote host terminated the handshake"
   #"(?i)host is unreachable"
   #"(?i)connection error"
   #"(?i)internal server error"
   #"(?i)connection refused"
   #"(?i)UnresolvedAddressException"])

(defn- matches-any?
  [text patterns]
  (when (string? text)
    (some #(re-find % text) patterns)))

;; =============================================================================
;; Classification — three-tier fallback
;; =============================================================================

(defn- classify-by-status
  "Map HTTP status + body patterns to error type. Returns nil if no rule fires."
  [{:keys [status body]}]
  (cond
    (and (= 400 status)
         (matches-any? body context-overflow-patterns))
    {:error/type :context-overflow}

    (= 413 status)
    {:error/type :context-overflow}

    (= 429 status)
    {:error/type :rate-limited}

    (and (#{500 502 503 529} status)
         (matches-any? body rate-limited-patterns))
    {:error/type :rate-limited}

    (#{401 403} status)
    {:error/type :auth}

    (#{500 502 503 529} status)
    {:error/type :overloaded}

    :else nil))

(defn- classify-by-message
  "Pattern-match unstructured message strings (SSE-stream errors etc.)."
  [{:keys [message]}]
  (when (string? message)
    (cond
      (matches-any? message context-overflow-patterns)
      {:error/type :context-overflow}

      (matches-any? message rate-limited-patterns)
      {:error/type :rate-limited}

      (matches-any? message overloaded-patterns)
      {:error/type :overloaded}

      :else nil)))

(defn- classify-by-custom-rules
  "User-configured rule matching. Each rule may carry :status, :error-pattern
   (regex string, case-insensitive, matched against body/message/exception),
   and :label. Returns {:error/type :retryable-custom :error/label label}
   on first hit."
  [{:keys [status body message exception]} retry-rules]
  (when (seq retry-rules)
    (some (fn [{rule-status :status rule-error-pattern :error-pattern rule-label :label}]
            (let [status-matches?     (if rule-status (= rule-status status) true)
                  pattern-matches?    (if rule-error-pattern
                                        (let [pat (re-pattern (str "(?i)" rule-error-pattern))]
                                          (or (when (string? body)
                                                (re-find pat body))
                                              (when (string? message)
                                                (re-find pat message))
                                              (when exception
                                                (some-> (ex-message exception)
                                                        (->> (re-find pat))))))
                                        true)
                  has-condition?      (or rule-status rule-error-pattern)]
              (when (and has-condition? status-matches? pattern-matches?)
                (cond-> {:error/type :retryable-custom}
                  rule-label (assoc :error/label rule-label)))))
          retry-rules)))

(defn classify-error
  "Classify an error map into a semantic error type.

   Accepts the standard error shape: {:status :body :message :exception}.
   Optional `retry-rules` seq is checked BEFORE built-in classification so
   users can promote any signal to retryable.

   Returns a map with :error/type set to one of:
     :retryable-custom  — matched a user retry rule (+ optional :error/label)
     :context-overflow  — prompt exceeds model context window
     :rate-limited      — 429 or rate-limit pattern
     :overloaded        — transient provider overload
     :auth              — 401/403
     :unknown           — unclassified"
  ([error-data] (classify-error error-data nil))
  ([{:keys [status exception] :as error-data} retry-rules]
   (or (when-let [pre-type (:error/type error-data)]
         {:error/type pre-type})
       (classify-by-custom-rules error-data retry-rules)
       (when status
         (classify-by-status error-data))
       (classify-by-message error-data)
       (when exception
         (classify-by-message {:message (ex-message exception)}))
       {:error/type :unknown})))

;; =============================================================================
;; Predicates
;; =============================================================================

(defn context-overflow?
  "True if the error is a context-window overflow."
  [error-data]
  (= :context-overflow (:error/type (classify-error error-data))))

(def ^:private retryable-error-types
  "Error types that warrant a retry by default."
  #{:rate-limited :overloaded :retryable-custom :premature-stop})

(defn retryable?
  "True if the error is transient and the request can be retried."
  ([error-data] (retryable? error-data nil))
  ([error-data retry-rules]
   (contains? retryable-error-types
              (:error/type (classify-error error-data retry-rules)))))

(defn auth-error?
  "True if the error indicates authentication failure (401/403). Callers
   should clear the OAuth cache and surface a re-login prompt."
  [error-data]
  (= :auth (:error/type (classify-error error-data))))

(defn- rate-limited?
  "True if the error is a rate limit. Callers may want to consult the
   `Retry-After` response header and surface extra-usage guidance."
  [error-data]
  (= :rate-limited (:error/type (classify-error error-data))))

;; =============================================================================
;; Rate-limit guidance — surfaces actionable next steps to the user
;; =============================================================================

(def ^:private claude-ai-usage-url
  "Where Claude.ai exposes the per-account extra-usage toggle."
  "https://claude.ai/settings/usage")

(defn rate-limit-guidance
  "Compose actionable guidance for a rate-limit error given the
   authenticated user's `creds` (as persisted in credentials.json).

   Pattern matches claude-code-haha's `/rate-limit-options` UX
   (src/commands/rate-limit-options/rate-limit-options.tsx):

     - hasExtraUsageEnabled = true  → quota overflows to extra-usage;
       suggest waiting briefly OR adding funds if overflow itself caps.
     - hasExtraUsageEnabled = false → enabling extra-usage on Claude.ai
       unlocks pay-per-token overflow. Same OAuth token, no client
       changes needed.
     - unknown (no profile fetch yet) → suggest running `whoami` to
       populate the flag.

   Returns nil if the error is NOT a rate limit."
  ([error-data] (rate-limit-guidance error-data nil))
  ([error-data creds]
   (when (rate-limited? error-data)
     (let [extra? (:hasExtraUsageEnabled creds)
           sub    (:subscriptionType creds)]
       (cond
         (true? extra?)
         {:type :rate-limit-guidance
          :state :extra-usage-active
          :hint (str "Plan quota exhausted but extra-usage is enabled — "
                     "Anthropic should auto-overflow on retry. If errors "
                     "persist, add funds at " claude-ai-usage-url ".")
          :action-url claude-ai-usage-url
          :subscription sub}

         (false? extra?)
         {:type :rate-limit-guidance
          :state :extra-usage-disabled
          :hint (str "Rate limit hit on the " (or sub "plan") " account "
                     "and extra-usage is OFF. Enable it at "
                     claude-ai-usage-url " to allow pay-per-token "
                     "overflow on the same OAuth token (no client "
                     "changes needed). Alternatively `auth switch` to "
                     "another logged-in profile.")
          :action-url claude-ai-usage-url
          :subscription sub}

         :else
         {:type :rate-limit-guidance
          :state :unknown
          :hint (str "Rate limit hit but extra-usage state is unknown "
                     "for this profile. Run `auth whoami` to populate "
                     "subscription + hasExtraUsageEnabled.")
          :subscription sub})))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ErrorType
  "The classified error type. A caller-supplied :error/type rides through
   unchanged, so the set is open beyond the built-in taxonomy."
  [:or [:enum :context-overflow :rate-limited :overloaded :auth :retryable-custom :unknown]
   :keyword])

(def ErrorData
  "The standard provider error shape (open: providers attach more)."
  [:maybe
   [:map
    [:status {:optional true} [:maybe :int]]
    [:body {:optional true} :any]
    [:message {:optional true} :any]
    [:exception {:optional true} [:maybe [:fn {:gen/elements [(ex-info "rate limit exceeded" {})
                                                             (ex-info "boom" {})]}
                                          #(instance? Throwable %)]]]
    [:error/type {:optional true} :keyword]]])

(def RetryRule
  [:map
   [:status {:optional true} [:maybe :int]]
   [:error-pattern {:optional true} [:maybe [:string {:gen/elements ["overload" "quota" "timeout"]}]]]
   [:label {:optional true} :any]])

(def RetryRules [:maybe [:sequential RetryRule]])

(def Classification
  [:map {:closed true} [:error/type ErrorType] [:error/label {:optional true} :any]])

(def Guidance
  [:map
   [:type [:= :rate-limit-guidance]]
   [:state [:enum :extra-usage-active :extra-usage-disabled :unknown]]
   [:hint [:string {:min 1}]]
   [:action-url {:optional true} :string]
   [:subscription {:optional true} :any]])

(def Creds
  [:maybe [:map [:hasExtraUsageEnabled {:optional true} [:maybe :boolean]]
           [:subscriptionType {:optional true} [:maybe :string]]]])

(m/=> classify-error [:function
                      [:=> [:cat ErrorData] Classification]
                      [:=> [:cat ErrorData RetryRules] Classification]])
(m/=> context-overflow? [:=> [:cat ErrorData] :boolean])
(m/=> retryable? [:function
                  [:=> [:cat ErrorData] :boolean]
                  [:=> [:cat ErrorData RetryRules] :boolean]])
(m/=> auth-error? [:=> [:cat ErrorData] :boolean])
(m/=> rate-limit-guidance [:function
                           [:=> [:cat ErrorData] [:maybe Guidance]]
                           [:=> [:cat ErrorData Creds] [:maybe Guidance]]])
