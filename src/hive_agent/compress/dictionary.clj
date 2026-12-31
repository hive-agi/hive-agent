(ns hive-agent.compress.dictionary
  "Lossless, per-result line dictionary for repeated tool-output lines."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [malli.core :as m]))

(def ^:private marker-stem "\u001eHIVE-DICT-")

(defn- fresh-marker [text]
  (some (fn [n]
          (let [marker (str marker-stem n ":")]
            (when-not (str/includes? text marker) marker)))
        (range)))

(defn- dictionary [lines]
  (->> lines
       frequencies
       (filter (fn [[line n]] (and (>= n 2) (>= (count line) 16))))
       (sort-by (fn [[line n]] [(- (* (dec n) (count line))) line]))
       (take 64)
       (mapv first)))

(defn encode
  "Replace repeated whole lines with meta-tokens, followed by a per-result EDN
   dictionary. The marker is chosen outside the input; return the raw string if
   the entire encoded result (including dictionary) is not shorter."
  [text]
  (let [text    (or text "")
        lines   (str/split text #"\n" -1)
        entries (dictionary lines)]
    (if (empty? entries)
      text
      (let [marker (fresh-marker text)
            ids    (zipmap entries (range))
            body   (str/join "\n" (map (fn [line]
                                          (if-let [id (get ids line)]
                                            (str marker id ";")
                                            line)) lines))
            output (str marker "BODY;" body marker "TABLE;" (pr-str entries))]
        (if (< (count output) (count text)) output text)))))

(defn- expand-body [body marker entries]
  (let [size (count marker)]
    (loop [from 0 out (StringBuilder.)]
      (if-let [start (str/index-of body marker from)]
        (let [end (str/index-of body ";" (+ start size))
              id  (when end (parse-long (subs body (+ start size) end)))]
          (when-not (and id (<= 0 id) (< id (count entries)))
            (throw (ex-info "Invalid dictionary reference" {:offset start})))
          (.append out (subs body from start))
          (.append out ^String (nth entries id))
          (recur (inc end) out))
        (str (.append out (subs body from)))))))

(defn decode
  "Expand a per-result dictionary encoding; leave unencoded text unchanged."
  [text]
  (if-not (and (string? text) (str/starts-with? text marker-stem))
    text
    (try
      (let [end    (str/index-of text ":" (count marker-stem))
            marker (subs text 0 (inc end))
            header (str marker "BODY;")
            footer (str marker "TABLE;")]
        (if-not (and (str/starts-with? text header) (str/last-index-of text footer))
          text
          (let [at      (str/last-index-of text footer)
                entries (edn/read-string (subs text (+ at (count footer))))]
            (if (and (vector? entries) (every? string? entries))
              (expand-body (subs text (count header) at) marker entries)
              text))))
      (catch Exception _ text))))

(m/=> encode [:=> [:cat [:maybe :string]] :string])

(m/=> decode [:=> [:cat [:maybe :string]] [:maybe :string]])
