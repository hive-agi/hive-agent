(ns hive-agent.events.taxonomy
  "Closed event taxonomy for hive-agent bounded contexts.")

(def bounded-contexts
  {:loop       {:description "Agent lifecycle, turns, outcomes, constraints"}
   :llm        {:description "Provider calls, retry, fallback, response receipt"}
   :tools      {:description "Tool execution requests and results"}
   :transcript {:description "Transcript entries and session persistence"}
   :kg         {:description "KG compression, reconstruction, seed context"}
   :headless   {:description "Headless dispatch, status, shouts, notifications"}
   :budget     {:description "Cost accumulation and budget constraints"}
   :presence   {:description "Peer discovery, coordination, task-board state"}})

(def event-taxonomy
  {:loop/session-started      :loop
   :loop/session-ended        :loop
   :loop/turn-started         :loop
   :loop/outcome-finalized    :loop
   :loop/message-queued       :loop
   :loop/message-delivered    :loop
   :loop/message-dropped      :loop
   :llm/request-started       :llm
   :llm/response-received     :llm
   :llm/request-failed        :llm
   :llm/retry-scheduled       :llm
   :llm/model-fallback        :llm
   :llm/auth-refreshed        :llm
   :llm/request-malformed     :llm
   :tools/execution-requested :tools
   :tools/execution-completed :tools
   :transcript/entry-recorded :transcript
   :transcript/embed-pending  :transcript
   :transcript/embed-ready    :transcript
   :transcript/embed-failed   :transcript
   :kg/compression-requested  :kg
   :kg/compression-completed  :kg
   :kg/compaction-repaired    :kg
   :headless/status-changed   :headless
   :headless/spawn-completed  :headless
   :headless/spawn-failed     :headless
   :headless/dispatch-completed :headless
   :headless/dispatch-timed-out :headless
   :headless/dispatch-failed  :headless
   :budget/cost-accumulated   :budget
   :budget/extension-decided  :budget
   :presence/announced        :presence
   :presence/departed         :presence})
