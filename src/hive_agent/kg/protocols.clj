(ns hive-agent.kg.protocols
  "Protocol for conversational KG stores in hive-agent.

   Abstracts the store behind a protocol so we can swap backends:
   - AtomStore   — In-memory, fast, no persistence (default for tests)
   - DatalevinConvStore — Persistent, survives agent restarts

   All implementations are per-agent (no shared state).
   Each agent gets its own store instance.")

;; =============================================================================
;; IConversationalKGStore Protocol
;; =============================================================================

(defprotocol IConversationalKGStore
  "Per-agent conversational Knowledge Graph store.

   Nodes represent facts extracted from tool results and LLM reasoning.
   Edges represent relationships between nodes (supersedes, depends-on, etc.).

   Thread-safe: all mutation operations are atomic."

  ;; --- Mutations ---
  (add-node!
    [store type content turn]
    [store type content turn meta]
    "Add a node to the KG. Returns node-id string.
     type    — Keyword (:file-state, :reasoning, :decision, etc.)
     content — String content
     turn    — Integer turn number
     meta    — Optional metadata map")

  (add-edge! [store from-id to-id relation]
    "Add a directed edge between two nodes.
     relation — Keyword (:derived-from, :modifies, :depends-on, :supersedes)")

  (mark-turn-compressed! [store]
    "Increment the turns-compressed counter.")

  (gc-superseded! [store]
    "Remove nodes that have been superseded. Returns count of removed nodes.")

  ;; --- Queries ---
  (get-node [store node-id]
    "Get a single node by ID. Returns nil if not found.")

  (get-all-nodes [store]
    "Get all nodes as a sequence of node maps.")

  (get-nodes-by-type [store node-type]
    "Get all nodes of a specific type, sorted by turn (most recent first).")

  (get-nodes-since-turn [store min-turn]
    "Get all nodes from turn N onwards, sorted by turn.")

  (get-recent-nodes [store n]
    "Get the N most recent nodes across all types.")

  (get-latest-file-states [store]
    "Get the most recent :file-state node for each unique file path.
     Returns a map of {path -> node}.")

  (get-edges-from [store node-id]
    "Get all edges originating from a node.")

  (get-edges-to [store node-id]
    "Get all edges pointing to a node.")

  (get-superseded-nodes [store]
    "Get node IDs that have been superseded by newer nodes.")

  (store-stats [store]
    "Get store statistics map.")

  ;; --- Lifecycle ---
  (close! [store]
    "Release resources. For Datalevin: close DB. For Atom: no-op."))
