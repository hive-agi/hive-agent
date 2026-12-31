(ns hive-agent.compress.observation-store-trifecta-test
  "Trifecta for the bounded observation store behind `context_retrieve`
   (hive-agent.compress.observations): per-agent handle and char caps with
   oldest-first eviction, and collision-safe handles.

   The contract: the newest original is always kept and fetchable under the
   handle `put!` answers; the slot never exceeds its caps unless one original
   alone does; two different texts never share a handle; a finished run leaves
   nothing behind."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.compress.observations :as obs]
            [hive-agent.loop.bb-agentic :as bb-agentic]))

;; =============================================================================
;; store-text: golden + property + mutation
;; =============================================================================

(def small {:max-handles 3 :max-chars 10})

(defn- fill
  "The slot after storing `puts` ([h text] ...) in order under `limits`."
  [puts limits]
  (reduce (fn [slot [h t]] (obs/store-text slot h t limits)) nil puts))

(def ^:private original-store obs/store-text)

(defn- never-evicts [slot h text _limits]
  (original-store slot h text {:max-handles Long/MAX_VALUE :max-chars Long/MAX_VALUE}))

(defn- evicts-newest [slot h text limits]
  (let [s (original-store slot h text {:max-handles Long/MAX_VALUE :max-chars Long/MAX_VALUE})]
    (if (or (> (count (:handles s)) (:max-handles limits)) (> (:chars s) (:max-chars limits)))
      (or slot {:handles [] :texts {} :chars 0})
      s)))

(defn- forgets-chars [slot h text limits]
  (assoc (original-store slot h text limits) :chars 0))

(defn- slot-ok?
  "Caps hold unless one original alone breaks them; the newest is kept; the
   char count is the sum of what is kept; handles and texts agree."
  [puts limits]
  (let [s       (fill puts limits)
        [h t]   (last puts)
        handles (:handles s)]
    (and (= (set handles) (set (keys (:texts s))))
         (apply distinct? ::sentinel handles)
         (= (:chars s) (reduce + 0 (map count (vals (:texts s)))))
         (= t (get (:texts s) h))
         (or (= 1 (count handles))
             (and (<= (count handles) (:max-handles limits))
                  (<= (:chars s) (:max-chars limits)))))))

(def gen-puts
  (gen/let [n     (gen/choose 1 12)
            texts (gen/vector (gen/fmap #(apply str (repeat % "x")) (gen/choose 0 8)) n)]
    (mapv (fn [i t] [(str "o" i) t]) (range) texts)))

(deftrifecta store-text
  hive-agent.compress.observations/store-text
  {:golden-path "test/golden/compress/observation-store-text.edn"
   :apply?      true
   :cases       {:first        [nil "o1" "abc" small]
                 :within       [(fill [["o1" "ab"] ["o2" "cd"]] small) "o3" "ef" small]
                 :over-handles [(fill [["o1" "a"] ["o2" "b"] ["o3" "c"]] small) "o4" "d" small]
                 :over-chars   [(fill [["o1" "aaaa"] ["o2" "bbbb"]] small) "o3" "cccc" small]
                 :one-too-big  [(fill [["o1" "a"]] small) "o2" "zzzzzzzzzzzzzzz" small]
                 :restore      [(fill [["o1" "a"]] small) "o1" "a" small]}
   :gen         (gen/let [puts gen-puts] [(fill (butlast puts) small) (first (last puts)) (second (last puts)) small])
   :pred        (fn [s] (and (vector? (:handles s)) (map? (:texts s)) (nat-int? (:chars s))))
   :num-tests   200
   :mutations   [["never evicts"   never-evicts]
                 ["evicts newest"  evicts-newest]
                 ["forgets chars"  forgets-chars]]})

(defspec store-respects-caps-and-keeps-the-newest 300
  (prop/for-all [puts gen-puts]
    (slot-ok? puts small)))

;; =============================================================================
;; free-handle: golden + property + mutation
;; =============================================================================

(def ^:private original-free obs/free-handle)

(defn- overwrites [_texts h _text] h)

(defn- always-suffixes [texts h text]
  (original-free (assoc texts h ::taken) h text))

(deftrifecta free-handle
  hive-agent.compress.observations/free-handle
  {:golden-path "test/golden/compress/observation-free-handle.edn"
   :apply?      true
   :cases       {:empty      [{} "o1" "a"]
                 :same-text  [{"o1" "a"} "o1" "a"]
                 :collision  [{"o1" "a"} "o1" "b"]
                 :second-hit [{"o1" "a" "o1-2" "b"} "o1" "c"]
                 :back-again [{"o1" "a" "o1-2" "b"} "o1" "b"]}
   :gen         (gen/let [texts (gen/map (gen/elements ["o1" "o1-2" "o1-3"]) (gen/elements ["a" "b" "c"]))
                          text  (gen/elements ["a" "b" "c" "d"])]
                  [texts "o1" text])
   :pred        string?
   :num-tests   200
   :mutations   [["overwrites a collision"     overwrites]
                 ["re-keys an identical text"  always-suffixes]]})

(defspec free-handle-never-shares-a-handle 300
  (prop/for-all [texts (gen/map (gen/elements ["o1" "o1-2" "o1-3"]) (gen/elements ["a" "b" "c"]))
                 text  (gen/elements ["a" "b" "c" "d"])]
    (let [h (obs/free-handle texts "o1" text)]
      (contains? #{nil text} (get texts h)))))

;; =============================================================================
;; Regression witnesses: put!/fetch round trip, collisions, run exit
;; =============================================================================

(deftest a-collision-keeps-both-originals
  (obs/clear! "coll")
  (let [h1 (obs/put! "coll" "o000000000000" "first")
        h2 (obs/put! "coll" "o000000000000" "second")]
    (is (= "o000000000000" h1))
    (is (not= h1 h2))
    (is (= "first" (obs/fetch "coll" h1)))
    (is (= "second" (obs/fetch "coll" h2)))
    (is (= h1 (obs/put! "coll" "o000000000000" "first")) "re-storing the same text keeps its handle"))
  (obs/clear! "coll"))

(deftest handles-are-48-bits
  (is (= 13 (count (obs/handle "call_abc")))))

(deftest the-store-is-bounded-per-agent
  (obs/clear! "big")
  (let [n  (+ 10 (:max-handles obs/limits))
        hs (mapv #(obs/put! "big" (obs/handle (str "c" %)) (str "text " %)) (range n))]
    (is (nil? (obs/fetch "big" (first hs))) "the oldest originals are dropped")
    (is (= (str "text " (dec n)) (obs/fetch "big" (peek hs))) "the newest is kept")
    (is (:error (obs/retrieve "big" {:handle (first hs)}))
        "a dropped handle answers an error, not a throw"))
  (obs/clear! "big"))

(deftest a-finished-run-drops-its-observations
  (obs/clear! "ling-done")
  (let [h (obs/put! "ling-done" (obs/handle "c1") "kept until the run ends")]
    (is (some? (obs/fetch "ling-done" h)))
    ;; The minimal run map below has no session outcome, so the session-state
    ;; step after the clear may throw. Only the clear is under test here, and it
    ;; runs before that step, so the throw is irrelevant to the assertion.
    (try
      (#'bb-agentic/finish-run! {:finished? (atom false) :state* (atom {}) :result* (promise)
                                 :agent-id "ling-done" :scope {} :started? false}
                                {})
      (catch Throwable t
        (is (instance? Throwable t) "a later finish step failed after the clear")))
    (is (nil? (obs/fetch "ling-done" h)))))
