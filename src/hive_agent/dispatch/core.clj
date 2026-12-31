(ns hive-agent.dispatch.core
  "KG-based task dispatch & orchestration.

   Uses KG structure (dependency edges, abstraction levels, staleness)
   to determine optimal task assignment, priority ranking, and
   parallelization strategies for the forge belt.

   Algorithms: DAG scheduling, dependency-aware wave planning,
   KG-informed task decomposition.")
