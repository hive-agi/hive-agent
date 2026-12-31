(ns hive-agent.compress.tool-output
  "Live-zone compression of ONE tool result, applied once, when the result is
   produced and before it is appended to history. Nothing already sent is
   touched, so the cached prefix survives.

   Pure. Every threshold is a parameter (see `Params`); `starting-levels` is the
   first point of a sweep, not a measured default."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.compress.dictionary :as dictionary]
            [malli.core :as m]
            [hive-agent.compress.schema :as schema]))

(def Kind
  "How a result is treated. :passthrough is never rewritten (source code a model
   is about to edit, search hits it will act on); :log is line-oriented output;
   :json is structured output with a long collection in it."
  [:enum :passthrough :log :json])

(def Params
  [:map {:closed true}
   [:min-tokens :int]
   [:head-lines :int]
   [:tail-lines :int]
   [:anomaly-lines :int]
   [:collapse-repeats? :boolean]
   [:json-head :int]
   [:json-tail :int]
   [:kinds [:map-of :string Kind]]
   [:strategy {:optional true} [:enum :live-zone :dictionary]]
   [:anomaly-set {:optional true} [:enum :default :extended]]
   [:query-aware? {:optional true} :boolean]
   [:query-lines {:optional true} :int]])

(def starting-levels
  "First sweep point, taken from prior art (Headroom's 300-token skip, head and
   tail windows). Not evidence."
  {:min-tokens        300
   :head-lines        20
   :tail-lines        20
   :anomaly-lines     20
   :collapse-repeats? true
   :json-head         5
   :json-tail         5
   :kinds             {"read_file"  :passthrough
                       "Read"       :passthrough
                       "grep"       :passthrough
                       "Grep"       :passthrough
                       "glob_files" :passthrough
                       "Glob"       :passthrough}})

(defn estimate-tokens
  "Four characters per token, the estimate hive-agent's loop already uses."
  [s]
  (quot (count (or s "")) 4))

(def ^:private anomaly-re
  #"(?i)\b(error|errors|fail|failed|failure|exception|panic|fatal|warning|expected|assert|traceback|caused by)\b")

(def anomaly-patterns
  "Named vocabularies for a failure-looking line. :extended adds the words test
   runners use for a mismatch without saying error (Go's `got X, want Y`)."
  {:default  anomaly-re
   :extended #"(?i)\b(error|errors|fail|failed|failure|exception|panic|fatal|warning|expected|assert|assertion|traceback|caused by|want|got|mismatch|timeout|not ok)\b"})

(defn collapse-repeats
  "Consecutive identical lines become one line with a repeat count."
  [lines]
  (->> (partition-by identity lines)
       (mapv (fn [run]
               (let [n (count run)]
                 (if (> n 1)
                   (str (first run) "  [x" n "]")
                   (first run)))))))

(def ^:private shell-words
  #{"grep" "echo" "head" "tail" "then" "done" "true" "false" "null" "find" "type"
    "sort" "uniq" "awk" "sed" "cat" "xargs" "with" "from" "into" "this" "that"})

(defn query-terms
  "Terms a result line may share with the call that produced it: tokens of four or
   more characters from `strings` (the call's argument values), lower-cased, minus
   common shell words."
  [strings]
  (->> strings
       (mapcat #(re-seq #"[A-Za-z0-9_][A-Za-z0-9_./:-]{3,}" (str %)))
       (map str/lower-case)
       (remove shell-words)
       set))

(defn query-matcher
  "Predicate over a line: does it contain any of `terms`? nil when there are none."
  [terms]
  (when (seq terms)
    (fn [line]
      (let [l (str/lower-case line)]
        (boolean (some #(str/includes? l %) terms))))))

(defn elide-middle
  "Keep the first `head` and last `tail` lines, plus, from the middle: up to
   `anomalies` lines matching `pattern` (a failure-looking line, default
   `anomaly-re`) and up to `matches` lines satisfying `match?`. Kept lines stay
   in their original order, with one marker per elided run."
  ([lines head tail anomalies]
   (elide-middle lines {:head head :tail tail :anomalies anomalies}))
  ([lines head tail anomalies match? matches]
   (elide-middle lines {:head head :tail tail :anomalies anomalies :match? match? :matches matches}))
  ([lines {:keys [head tail anomalies pattern match? matches]
           :or {anomalies 0 matches 0}}]
   (let [n       (count lines)
         pattern (or pattern anomaly-re)]
     (if (<= n (+ head tail))
       (vec lines)
       (let [middle   (subvec (vec lines) head (- n tail))
             m        (count middle)
             pick     (fn [pred k] (->> (map-indexed vector middle)
                                        (filter (fn [[_ l]] (pred l)))
                                        (take k)
                                        (map first)))
             kept-idx (into (set (pick #(re-find pattern %) anomalies))
                            (when match? (pick match? matches)))
             rendered (loop [i 0 gap 0 out []]
                        (if (= i m)
                          (cond-> out (pos? gap) (conj (str "[... " gap " lines elided ...]")))
                          (if (kept-idx i)
                            (recur (inc i) 0
                                   (-> out
                                       (cond-> (pos? gap) (conj (str "[... " gap " lines elided ...]")))
                                       (conj (nth middle i))))
                            (recur (inc i) (inc gap) out))))]
         (into (into (subvec (vec lines) 0 head) rendered)
               (subvec (vec lines) (- n tail))))))))

(defn- json-collection
  "The parsed value when `s` is JSON whose top level is a collection, else nil."
  [s]
  (let [t (str/triml s)]
    (when (and (seq t) (#{\[ \{} (first t)))
      (try (let [v (json/read-str t)]
             (when (coll? v) v))
           (catch Exception _ nil)))))

(defn trim-json
  "Every vector longer than head+tail keeps its first `head` items, its last
   `tail`, every item in between whose rendering looks like a failure, and a
   count of what was dropped."
  [v head tail]
  (cond
    (map? v)    (into {} (map (fn [[k x]] [k (trim-json x head tail)])) v)
    (vector? v) (let [n (count v)]
                  (if (<= n (+ head tail))
                    (mapv #(trim-json % head tail) v)
                    (let [mid       (subvec v head (- n tail))
                          anomalies (filterv #(re-find anomaly-re (json/write-str %)) mid)]
                      (-> (mapv #(trim-json % head tail) (subvec v 0 head))
                          (into anomalies)
                          (conj {"_elided" (- (count mid) (count anomalies))})
                          (into (map #(trim-json % head tail)) (subvec v (- n tail)))))))
    :else v))

(defn kind-of
  [params tool-name content]
  (or (get (:kinds params) tool-name)
      (when (json-collection content) :json)
      :log))

(defn compress
  "Compress one tool result. Answers
   {:content s :kind k :compressed? bool :before-tokens n :after-tokens n}.
   A result under :min-tokens, or of kind :passthrough, is returned unchanged; a
   rewrite that is not smaller is discarded. `call-args` are the argument values
   of the call that produced the result; with :query-aware? a middle line sharing
   a term with them is kept, up to :query-lines. :anomaly-set names the
   failure-line vocabulary in `anomaly-patterns`."
  ([params tool-name content] (compress params tool-name content nil))
  ([params tool-name content call-args]
   (let [content (or content "")
         before  (estimate-tokens content)
         kind    (kind-of params tool-name content)
         keep    (fn [] {:content content :kind kind :compressed? false
                         :before-tokens before :after-tokens before})]
     (if (or (< before (long (:min-tokens params))) (= :passthrough kind))
       (keep)
       (let [out (if (= :dictionary (:strategy params))
                   (dictionary/encode content)
                   (let [match? (when (:query-aware? params) (query-matcher (query-terms call-args)))]
                     (case kind
                       :json (json/write-str (trim-json (json-collection content)
                                                        (:json-head params) (:json-tail params)))
                       :log  (let [lines (str/split-lines content)
                                   lines (if (:collapse-repeats? params) (collapse-repeats lines) lines)]
                               (str/join "\n" (elide-middle lines {:head      (:head-lines params)
                                                                  :tail      (:tail-lines params)
                                                                  :anomalies (:anomaly-lines params)
                                                                  :pattern   (get anomaly-patterns (or (:anomaly-set params) :default))
                                                                  :match?    match?
                                                                  :matches   (or (:query-lines params) 0)}))))))
             after (estimate-tokens out)]
         (if (< after before)
           {:content out :kind kind :compressed? true :before-tokens before :after-tokens after}
           (keep)))))))

(m/=> estimate-tokens [:=> [:cat [:maybe :string]] schema/Tokens])

(m/=> collapse-repeats [:=> [:cat schema/Lines] [:vector :string]])

(m/=> query-terms [:=> [:cat [:maybe [:or [:sequential :any] [:set :any]]]] [:set :string]])

(m/=> query-matcher [:=> [:cat [:maybe [:set :string]]] [:maybe ifn?]])

(m/=> elide-middle
      [:function
       [:=> [:cat schema/Lines [:int {:min 0}] [:int {:min 0}] :int] [:vector :string]]
       [:=> [:cat schema/Lines [:int {:min 0}] [:int {:min 0}] :int [:maybe ifn?] :int]
        [:vector :string]]
       [:=> [:cat schema/Lines
             [:map [:head [:int {:min 0}]] [:tail [:int {:min 0}]]
                   [:anomalies {:optional true} :int]
                   [:pattern {:optional true}
                    [:maybe [:fn {:gen/elements [#"(?i)error" #"fail" #"x"]}
                             #(instance? java.util.regex.Pattern %)]]]
                   [:match? {:optional true} [:maybe ifn?]]
                   [:matches {:optional true} :int]]]
        [:vector :string]]])

(m/=> trim-json [:=> [:cat :any [:int {:min 0}] [:int {:min 0}]] :any])

(m/=> kind-of [:=> [:cat [:map [:kinds {:optional true} [:maybe [:map-of :string Kind]]]]
                   [:maybe :string] [:maybe :string]]
              Kind])

(m/=> compress [:function
                [:=> [:cat Params [:maybe :string] [:maybe :string]] [:map [:content :string] [:kind Kind]]]
                [:=> [:cat Params [:maybe :string] [:maybe :string] [:maybe [:sequential :any]]]
                 [:map [:content :string] [:kind Kind] [:compressed? :boolean]
                  [:before-tokens :int] [:after-tokens :int]]]])
