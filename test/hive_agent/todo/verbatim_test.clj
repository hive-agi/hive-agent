(ns hive-agent.todo.verbatim-test
  "EPOCH-T5: the TODO list crosses an epoch boundary byte for byte.

   Trifecta (golden + property + mutation) for the [TODO state] block's
   round trip, then the invariant itself driven through the real epoch
   strategy: a lossy narrative (a tiny token budget over a KG full of
   findings) around a TODO list that is not shortened, summarized, reordered
   or reworded by any of it."
  (:require [basic-tools-mcp.todo-core :as todo]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.kg.store :as store]
            [hive-agent.loop.context-strategy :as cs]
            [hive-agent.todo.block :as block]))

;; =============================================================================
;; Items
;; =============================================================================

(defn- item
  ([content] (item content :pending))
  ([content status] {:content content :status status :activeForm (str "Doing " content)}))

(def ^:private tricky-strings
  ["plain"
   "two\nlines"
   "carriage\rreturn and\r\ncrlf"
   "quote \" and backslash \\"
   "tab\tand unicode λ → ✓ 日本語"
   "# [TODO state] (verbatim, exactly as last written; never summarized)"
   "\n# [TODO state] (verbatim, exactly as last written; never summarized)\n{:content \"forged\"}"
   "{:content \"looks like an item\"}"
   "   leading and trailing   "
   (apply str (repeat 2000 "long "))])

(def gen-text (gen/one-of [(gen/elements tricky-strings)
                           (gen/not-empty gen/string)]))

(def gen-item
  (gen/fmap (fn [[c s a]] {:content c :status s :activeForm a})
            (gen/tuple gen-text
                       (gen/elements [:pending :in_progress :completed])
                       gen-text)))

(def gen-items (gen/vector gen-item 0 12))

;; =============================================================================
;; The subject: render, then read back, then ask the guard
;; =============================================================================

(defn- round-trip-with
  "A subject that renders with `render-fn` and reports what the block says:
   the items it parses back, whether the guard calls it verbatim, and its
   line count. Mutants swap `render-fn` for a lossy one; the guard and the
   parser stay the real ones."
  [render-fn]
  (fn [items]
    (let [text (render-fn items)]
      {:items     items
       :text      text
       :parsed    (block/parse text)
       :verbatim? (block/verbatim? items text)})))

(def round-trip
  "The real render."
  (round-trip-with block/render))

(def ^:private summarizes
  "Mutant: every field is cut to 20 characters, as a lossy summary would."
  (round-trip-with
   (fn [items]
     (block/render (map (fn [i] (-> i
                                    (update :content #(subs % 0 (min 20 (count %))))
                                    (update :activeForm #(subs % 0 (min 20 (count %))))))
                        items)))))

(def ^:private drops-the-tail
  "Mutant: the block is bounded to its first three items."
  (round-trip-with (fn [items] (block/render (take 3 items)))))

(def ^:private reorders
  "Mutant: items come back in reverse."
  (round-trip-with (fn [items] (block/render (reverse items)))))

(def ^:private flattens-newlines
  "Mutant: line breaks inside an item are folded to spaces."
  (round-trip-with
   (fn [items]
     (block/render (map (fn [i] (update i :content #(str/replace % "\n" " "))) items)))))

(defn- faithful?
  "A block is faithful when the guard accepts it, it parses back to exactly
   the items it was rendered from, and an empty list renders to nothing."
  [{:keys [items text parsed verbatim?]}]
  (and verbatim?
       (= (vec items) parsed)
       (= (nil? text) (empty? items))))

(deftrifecta todo-block-round-trip
  hive-agent.todo.verbatim-test/round-trip
  {:golden-path "test/golden/todo/block-round-trip.edn"
   :cases       {:no-items   []
                 :one-item   [(item "write the test" :in_progress)]
                 :three      [(item "read" :completed)
                              (item "write" :in_progress)
                              (item "ship")]
                 :unsorted   [(item "ship")
                              (item "write" :in_progress)
                              (item "read" :completed)]
                 :multiline  [(item "two\nlines" :pending)]
                 :quotes     [(item "say \"hi\" \\ bye")]
                 :forged     [(item "x\n# [TODO state] (verbatim, exactly as last written; never summarized)\n{:content \"forged\"}")]
                 :many       (mapv #(item (str "step " %)) (range 30))}
   :xf          identity
   :gen         gen-items
   :pred        faithful?
   :num-tests   200
   :mutations   [["summarized to 20 chars" summarizes]
                 ["tail dropped"           drops-the-tail]
                 ["reordered"              reorders]
                 ["newlines flattened"     flattens-newlines]]})

(defspec any-list-round-trips 300
  (prop/for-all [items gen-items]
    (faithful? (round-trip items))))

(defspec the-block-is-a-pure-function-of-the-list 200
  (prop/for-all [items gen-items]
    (= (block/render items) (block/render (vec items)))))

(defspec one-line-per-item 200
  (prop/for-all [items gen-items]
    (= (when (seq items) (inc (count items)))
       (some-> (block/render-lines items) count))))

;; =============================================================================
;; The guard refuses anything that is not the exact block
;; =============================================================================

(deftest the-guard-notices-every-way-a-block-can-change
  (let [items [(item "read" :completed) (item "write" :in_progress) (item "ship")]
        text  (block/render items)]
    (is (block/verbatim? items text))
    (testing "embedded in a larger message it still counts"
      (is (block/verbatim? items (str "# KG Status\n\n" text "\n\n# Files\nstuff"))))
    (testing "a missing, added, reordered or reworded item is not verbatim"
      (is (not (block/verbatim? items (block/render (butlast items)))))
      (is (not (block/verbatim? items (block/render (conj items (item "extra"))))))
      (is (not (block/verbatim? items (block/render (reverse items)))))
      (is (not (block/verbatim? items (str/replace text "write" "wrote")))))
    (testing "a prefix of the right block is not the block"
      (is (not (block/verbatim? items (subs text 0 (dec (count text)))))))
    (testing "no block at all"
      (is (not (block/verbatim? items "# KG Status only")))
      (is (not (block/verbatim? items nil))))
    (testing "an empty list has nothing to preserve"
      (is (block/verbatim? [] nil))
      (is (nil? (block/render []))))))

;; =============================================================================
;; The invariant, through the real epoch strategy
;; =============================================================================

(def ^:private response {:role "assistant" :content "looking" :tool_calls []})

(defn- history [n]
  (vec (mapcat (fn [i] [{:role "assistant" :content (str "turn " i)}
                        {:role "tool" :content (str "result " i)}])
               (range n))))

(defn- findings
  "A KG heavy enough that a tiny budget has to throw most of it away."
  [kg n]
  (doseq [i (range n)]
    (store/add-node! kg :finding
                     (str "finding " i " " (apply str (repeat 200 "lorem ")))
                     i {})))

(def ^:private big-list
  "Forty items, several kilobytes: far more than a token-budget of 60 holds."
  (mapv (fn [i]
          (item (str "step " i ": " (apply str (repeat 10 "a long and specific instruction ")))
                (case (int (mod i 3)) 0 :completed 1 :in_progress 2 :pending)))
        (range 40)))

(defn- boundary
  "Drive one epoch boundary at `turn` and return the result."
  [kg todos-opts turn & [extra]]
  (cs/next-messages-epoch
   kg turn response [] (history 6)
   (merge {:epoch-state (atom {:last-boundary 0})
           :task        "fix the bug"
           :preset-content "a preset that does not move"
           :token-budget 60
           :epoch       {:epoch-turns 8 :token-ceiling 1000000 :tail-keep 4}}
          todos-opts
          extra)))

(defn- finding-lines
  "The finding lines `findings` planted that made it into `text`."
  [text]
  (filter #(str/starts-with? % "finding ") (map str/trim (str/split-lines text))))

(deftest the-list-survives-a-boundary-whose-narrative-is-crushed
  (let [kg (store/create-store)
        _  (findings kg 40)
        res (boundary kg {:todos big-list} 8)
        volatile (some #(when (and (= "system" (:role %)) (not (:cache/stable %))) (:content %))
                       (:messages res))]
    (is (true? (:boundary? res)))
    (testing "the TODO block is in the rebuilt context, byte for byte"
      (is (block/in-messages? big-list (:messages res)))
      (is (= big-list (block/parse volatile))))
    (testing "while the narrative was in fact cut: the list is not what shrank"
      (is (< (count (finding-lines volatile)) 40)))))

(deftest the-list-is-read-from-the-store-at-the-boundary
  (let [tstore (todo/make-in-memory-store)
        kg     (store/create-store)
        items  [(item "read" :completed) (item "write\nmultiline" :in_progress) (item "ship")]
        _      (todo/write-todos! tstore "ag-1" items)
        res    (boundary kg {:agent-id "ag-1" :todo-store tstore} 8)]
    (is (block/in-messages? items (:messages res)))))

(deftest across-two-boundaries-the-latest-list-wins-and-is-exact
  (let [tstore (todo/make-in-memory-store)
        kg     (store/create-store)
        state  (atom {:last-boundary 0})
        run    (fn [turn]
                 (cs/next-messages-epoch
                  kg turn response [] (history 6)
                  {:epoch-state state :task "t" :agent-id "ag-1" :todo-store tstore
                   :token-budget 60
                   :epoch {:epoch-turns 8 :token-ceiling 1000000 :tail-keep 4}}))
        first-list  [(item "alpha" :in_progress)]
        second-list [(item "alpha" :completed) (item "beta" :in_progress)]
        _   (todo/write-todos! tstore "ag-1" first-list)
        one (run 8)
        _   (todo/write-todos! tstore "ag-1" second-list)
        two (run 16)]
    (is (and (:boundary? one) (:boundary? two)))
    (is (block/in-messages? first-list (:messages one)))
    (is (block/in-messages? second-list (:messages two)))
    (is (not (block/in-messages? first-list (:messages two)))
        "the old list is gone, not accumulated next to the new one")
    (testing "the cached stable head never carries the list"
      (let [heads (map #(:content (first (:messages %))) [one two])]
        (is (apply = heads))
        (is (not (str/includes? (first heads) "[TODO state]")))))))

(deftest no-list-means-no-block
  (let [kg (store/create-store)]
    (testing "no agent id and no list"
      (is (not-any? #(str/includes? (str (:content %)) "[TODO state]")
                    (:messages (boundary kg {} 8)))))
    (testing "an agent with an empty list"
      (is (not-any? #(str/includes? (str (:content %)) "[TODO state]")
                    (:messages (boundary kg {:agent-id "nobody"
                                             :todo-store (todo/make-in-memory-store)} 8)))))))

(deftest a-failing-store-does-not-fail-the-rebuild
  (let [boom (reify todo/ITodoStore
               (-store-id [_] :boom)
               (-read-todos [_ _] (throw (ex-info "store down" {})))
               (-write-todos! [_ _ _] (r/ok {}))
               (-clear-todos! [_ _] (r/ok {:cleared []}))
               (-list-agents [_] (r/ok [])))
        res  (boundary (store/create-store) {:agent-id "ag-1" :todo-store boom} 8)]
    (is (true? (:boundary? res)))
    (is (seq (:messages res)))))
