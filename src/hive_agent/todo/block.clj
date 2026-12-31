(ns hive-agent.todo.block
  "The [TODO state] block of a reconstructed context (EPOCH-T5).

   Compression may be arbitrarily lossy about the narrative because the TODO
   list is not part of the narrative: it is the run's continuity, and it
   crosses every epoch boundary BYTE FOR BYTE. This namespace is the pure
   half of that invariant. `render` turns a list of TodoItems into the block
   text, `parse` reads the items back out of any text that contains a block,
   and `verbatim?` is the guard: does `text` carry exactly the block that
   `items` render to.

   Nothing here summarizes, truncates, budgets or KG-compresses. Each item is
   one line of EDN (`pr-str` escapes newlines, quotes and control characters,
   so an item can never span or forge a line), with the keys in a fixed
   order, so a block is a pure function of the list and two renders of one
   list are the same string. An empty list renders to nil: no block, rather
   than an empty header the model has to interpret.

   The list itself is read at the boundary (hive-agent.loop.context-strategy)
   from an ITodoStore; this namespace never touches a store."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))

(def header
  "First line of the block. `parse` and `verbatim?` find the block by it."
  "# [TODO state] (verbatim, exactly as last written; never summarized)")

(def ^:private item-prefix "{:content ")

(defn- item-line
  "One TodoItem as its single EDN line, keys in a fixed order. Printer
   limits are lifted so a long or deep value is never elided."
  [{:keys [content status activeForm]}]
  (binding [*print-length*         nil
            *print-level*          nil
            *print-meta*           false
            *print-namespace-maps* false]
    (pr-str (array-map :content content :status status :activeForm activeForm))))

(defn render-lines
  "The lines of the block for `items` (header first), or nil when there are
   none. Pure and deterministic."
  [items]
  (when (seq items)
    (into [header] (map item-line) items)))

(defn render
  "The [TODO state] block for `items`, or nil when there are none. Pure and
   deterministic: the same list is always the same string."
  [items]
  (some->> (render-lines items) (str/join "\n")))

(defn block-lines
  "The lines of the first block in `text` (header first, then the item lines
   that follow it), or nil when `text` holds none. The block ends at the first
   line that does not open an item."
  [text]
  (when (string? text)
    (let [from-header (drop-while #(not= header %) (str/split-lines text))]
      (when (seq from-header)
        (into [header]
              (take-while #(str/starts-with? % item-prefix))
              (rest from-header))))))

(defn parse
  "The items of the first block in `text`, in order, or [] when `text` holds
   none."
  [text]
  (->> (rest (block-lines text))
       (mapv edn/read-string)))

(defn verbatim?
  "Whether `text` carries, line for line and byte for byte, exactly the block
   that `items` render to: no item missing, added, reordered or reworded. True
   for an empty list (there is nothing to preserve). This is the guard the
   reconstructor and the tests share."
  [items text]
  (let [want (render-lines items)]
    (or (nil? want)
        (= want (block-lines text)))))

(defn in-messages?
  "`verbatim?` over a message vector: some message's string :content carries
   the block for `items`."
  [items messages]
  (or (nil? (render-lines items))
      (boolean (some #(verbatim? items (:content %)) messages))))
