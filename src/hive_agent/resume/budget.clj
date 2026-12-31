;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.resume.budget
  "Pure budget trimmer and renderer for `project resume`.

   A report is a map: header keys (:resume/parent :plan :at :receptor
   :sense-log), row sections (:orphaned :running :ended :branches
   :worktrees-unnamed, each a vector of maps), :cards {status [[id title
   since]] :next-wave [ids]}, :waiting {:asks [maps] :cards [[id title]]},
   :residue {:id :text} and :unavailable [{:section :reason}]. Any other
   keyword key holding a vector of rows renders as its own section.

   `trim` applies the caps per section, then the drop order while the
   rendered text is over the budget. Every cut is counted in :dropped.
   Never dropped: the orphaned agent ids and their resume calls, :waiting,
   the receptor line and :unavailable. When those alone exceed the budget
   the answer carries :over-budget? true and still lists them.

   The character count compared with the budget is the count of the
   rendered text (`render` with no format)."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))

(declare render edn-string ^:private edn-row ^:private print-bounded)

(def default-budget
  "Characters allowed when the caller names no budget."
  9000)

(def caps
  "Caps per section. :rows caps the row count, :chars the rendered
   characters of the section, :row-chars one rendered row. :rest is the
   call that lists what a cut left out."
  {:header            {:chars 300}
   :orphaned          {:row-chars 260}
   :running           {:rows 7 :row-chars 110 :rest "swarm ss pulse"}
   :ended             {:rows 10 :row-chars 100 :rest "swarm ss recent"}
   :cards             {:rows 12 :row-chars 90 :rest "project kanban list"}
   :next-wave         {:rows 5 :rest "project kanban list"}
   :branches          {:chars 1400 :row-chars 120 :rest "git ship status"}
   :worktrees-unnamed {:row-chars 120 :rest "git ship status"}
   :waiting           {:row-chars 100}
   :residue           {:chars 1200 :keep-chars 600 :rest "memory get"}
   :unavailable       {:row-chars 120}})

(def drop-order
  "What goes first when the render is over the budget, in order."
  [:next-wave :ended :merged-branches :card-titles :residue-beyond-keep])

(def fallback-order
  "Applied after `drop-order` when the render is still over the budget:
   everything that is not a never-dropped row."
  [:residue :running :branches :worktrees-unnamed :cards :extra-sections
   :orphaned-detail :sense-log])

(def never-dropped
  "Rows no step removes."
  #{:orphaned-ids :orphaned-resume :waiting :receptor :unavailable})

(def ^:private RowMap [:map-of :keyword :any])

(def builtin-key-specs
  "Key specs of the designed report keys: what a section's own key spec
   falls back to, field by field. A key outside this table falls back to
   `generic-key-spec`."
  {:receptor          {:schema :any}
   :sense-log         {:schema :any}
   :orphaned          {:schema [:sequential [:and RowMap [:map [:agent :any]]]]
                       :never-drop? true}
   :running           {:schema [:sequential RowMap]}
   :ended             {:schema [:sequential RowMap]}
   :branches          {:schema [:sequential RowMap]}
   :worktrees-unnamed {:schema [:sequential RowMap]}
   :cards             {:schema [:map-of :keyword [:sequential [:or :string :keyword :int [:sequential :any]]]]}
   :waiting           {:schema [:map {:closed true}
                                [:asks {:optional true} [:sequential RowMap]]
                                [:cards {:optional true} [:sequential [:sequential :any]]]]
                       :never-drop? true}
   :residue           {:schema [:map [:id :any] [:text {:optional true} [:maybe :string]]]}})

(def generic-key-spec
  "What a provided key outside `builtin-key-specs` gets for a field its
   section does not declare: rows of anything, 200 rows, 120 characters a
   row, dropped first."
  {:schema    [:sequential :any]
   :cap       {:rows 200 :row-chars 120}
   :drop-rank 0})

(defn key-spec
  "The effective key spec of report key K whose section declared SPEC
   (nil when none): SPEC's fields first, the built-in table second, the
   generic defaults last. :cap merges field by field."
  [k spec]
  (let [base (get builtin-key-specs k generic-key-spec)
        caps (merge (when-not (contains? builtin-key-specs k) (:cap generic-key-spec))
                    (get caps k) (:cap base) (:cap spec))]
    (cond-> (merge (when-not (contains? builtin-key-specs k) generic-key-spec) base spec)
      (seq caps) (assoc :cap caps))))

(def ^:dynamic *specs*
  "The key specs the sections declared, {report-key key-spec}, each with
   the :order and :section of its section, bound while a report trims or
   renders (taken from the report's metadata, see `with-specs`)."
  nil)

(def ^:dynamic ^:private *clips*
  "An atom counting the rows clipped to their :row-chars, bound while a
   text render is measured."
  nil)

(def ^:dynamic ^:private *render-fails*
  "An atom holding the keys whose :render threw, bound while a text render
   is measured."
  nil)

(defn with-specs
  "REPORT carrying SPECS ({report-key key-spec}) in its metadata, so the
   trim and the render read them."
  [report specs]
  (vary-meta report assoc ::specs specs))

(defn- specs-of [r] (::specs (meta r)))

(defn- spec-of [k] (key-spec k (get *specs* k)))

(defn- row-chars-of [k] (get-in (spec-of k) [:cap :row-chars]))

(defn- clip-row
  "S clipped to N like `clip`, the cut counted in `*clips*`."
  [s n]
  (if (and n (> (count s) n))
    (do (when *clips* (swap! *clips* inc))
        (str (subs s 0 (max 0 (dec n))) "…"))
    s))

(def ^:private key-order
  {:orphaned          [:agent :run :turn :termination :worktree :branch :head
                       :dirty :unpushed :repl :note]
   :running           [:agent :state :idle-ms :run :card]
   :ended             [:agent :class :run :line]
   :branches          [:repo :branch :sha :pushed? :ahead :merged?]
   :worktrees-unnamed [:path :owner :dirty]
   :asks              [:ask-id :agent :q]
   :unavailable       [:section :reason]})

(def rest-calls
  "The call that lists what a cut left out, per :dropped key."
  {:next-wave         "project kanban list"
   :ended             "swarm ss recent"
   :running           "swarm ss pulse"
   :branches          "git ship status"
   :worktrees-unnamed "git ship status"
   :cards             "project kanban list"
   :card-titles       "project kanban get"
   :residue           "memory get"
   :residue-chars     "memory get"
   :orphaned-detail   "swarm ss recent"
   :sense-log         "swarm ss recent"})

(def ^:private known-sections
  #{:resume/parent :plan :at :chars :budget :receptor :sense-log :orphaned
    :running :ended :cards :branches :worktrees-unnamed :waiting :residue
    :unavailable :dropped :rest :over-budget? :budget-clamped})

(defn- val-str [v]
  (cond (nil? v)     "-"
        (string? v)  v
        (keyword? v) (name v)
        :else        (binding [*print-length* 50 *print-level* 8] (pr-str v))))

(defn clip
  "S cut to at most N characters, ending in an ellipsis when cut."
  [s n]
  (if (and n (> (count s) n))
    (str (subs s 0 (max 0 (dec n))) "…")
    s))

(defn- one-line [s]
  (str/replace (str s) #"[\r\n]+" " "))

(defn- ordered-keys [order-key row]
  (let [pref (get key-order order-key [])]
    (concat (filter #(contains? row %) pref)
            (sort-by str (remove (set pref) (keys row))))))

(defn- fields [order-key row skip]
  (->> (ordered-keys order-key row)
       (remove skip)
       (map (fn [k] (str (name k) "=" (one-line (val-str (get row k))))))
       (str/join " ")))

(defn- generic-line [section row]
  (str "- " (if (map? row) (fields section row #{}) (one-line (val-str row)))))

(def ^:dynamic ^:private *memo*
  "An atom memoising rendered lines and printed sizes while `trim`
   estimates: each row is rendered once per trim. Unbound in the final
   render, where clips and render failures are counted."
  nil)

(defn- memo [k f]
  (if-let [m *memo*]
    (if-let [[_ v] (find @m k)]
      v
      (let [v (f)] (swap! m assoc k v) v))
    (f)))

(defn row-line
  "One rendered row, clipped to the :row-chars of CAP-KEY (default SECTION).
   A :render of SECTION's key spec makes the line; when it throws, the
   generic line stands in and SECTION is noted in `*render-fails*`. A clip
   is counted in `*clips*`, also when the line comes from the memo."
  ([section row] (row-line section section row))
  ([section cap-key row]
   (let [[line clipped? failed?]
         (memo [:row section cap-key row]
               (fn []
                 (let [render       (:render (get *specs* section))
                       [raw failed?] (if render
                                       (try [(str "- " (one-line (str (render row)))) false]
                                            (catch Throwable _ [(generic-line section row) true]))
                                       [(generic-line section row) false])
                       n            (row-chars-of cap-key)]
                   [(binding [*clips* nil] (clip-row raw n))
                    (boolean (and n (> (count raw) n)))
                    failed?])))]
     (when (and clipped? *clips*) (swap! *clips* inc))
     (when (and failed? *render-fails*) (swap! *render-fails* conj section))
     line)))

(defn orphan-lines
  "An orphaned row: its detail line (clipped, the agent id kept whole) and
   its resume call on a line of its own, never clipped. Memoised like
   `row-line`, the clip counted in `*clips*` also on a memo hit."
  [row]
  (let [[lines clipped?]
        (memo [:orphan row]
              (fn []
                (let [c      (atom 0)
                      head   (str "- agent=" (one-line (val-str (:agent row))))
                      detail (fields :orphaned row #{:agent :resume})
                      resume (when (:resume row) (str "  resume: " (one-line (:resume row))))
                      room   (max 0 (- (row-chars-of :orphaned) (count head) 1))
                      line   (if (str/blank? detail) head (str head " " (binding [*clips* c] (clip-row detail room))))]
                  [(cond-> [line] resume (conj resume)) (pos? @c)])))]
    (when (and clipped? *clips*) (swap! *clips* inc))
    lines))

(def max-orphaned
  "Orphaned rows kept whole; the rest are named by one line and a call."
  50)

(defn orphaned-rest-call
  "The call that lists every orphaned ling of PARENT, the complete source."
  [parent]
  (str "project transcript list parent=" (val-str parent)))

(defn- card-line [status [id title since]]
  (row-line :cards (str/join " " (remove nil? [(name status) id title since]))))

(defn- section-block
  "Title line plus LINES, or nothing when LINES is empty."
  [title lines]
  (when (seq lines) (into [title] lines)))

(defn extra-sections
  "Keys of REPORT outside the known sections that hold a value, sorted by
   the :order of the section that provides them (100 when none), then by
   name: a section a later slice registers renders without a change here."
  [report]
  (->> (keys report)
       (filter #(and (keyword? %) (not (contains? known-sections %))
                     (some? (get report %))))
       (sort-by (juxt #(:order (get *specs* %) 100) str))))

(defn- rows-of
  "The rows of an extra section value V: V itself when sequential, else V
   as one row."
  [v]
  (if (sequential? v) v [v]))

(defn- header-lines [r]
  (let [hdr (str "resume parent=" (val-str (:resume/parent r))
                 " plan=" (val-str (:plan r)) " at=" (val-str (:at r))
                 " chars=" (val-str (:chars r)) " budget=" (val-str (:budget r)))
        rec (:receptor r)
        sl  (:sense-log r)]
    (cond-> [(clip hdr 150)
             (clip (str "receptor: " (if (map? rec) (fields :receptor rec #{}) (val-str rec))) 150)]
      sl (conj (clip (str "sense-log: " (if (map? sl) (fields :sense-log sl #{}) (val-str sl))) 120)))))

(defn- cards-lines [cards]
  (let [statuses (sort-by str (remove #{:next-wave} (keys cards)))
        rows     (mapcat (fn [s] (map #(card-line s %) (get cards s))) statuses)
        nw       (:next-wave cards)]
    (cond-> (vec rows)
      (seq nw) (conj (str "- next-wave " (str/join " " (map val-str nw)))))))

(defn- waiting-lines [{:keys [asks cards]}]
  (concat (map #(row-line :asks :waiting %) asks)
          (map (fn [[id title]] (row-line :waiting (str/join " " (remove nil? ["card" id title])))) cards)))

(defn- dropped-lines [{:keys [dropped rest over-budget?]}]
  (cond-> []
    (seq dropped)
    (conj (str "dropped: " (str/join " " (map (fn [[k n]] (str (name k) "=" n)) (sort-by (comp str key) dropped)))))
    (seq rest)
    (conj (str "rest: " (str/join ", " (distinct (vals (into (sorted-map) rest))))))
    over-budget?
    (conj "over-budget: the never-dropped rows alone exceed the budget; all of them are listed")))

(defn- orphaned-lines [r]
  (let [more (get-in r [:dropped :orphaned])]
    (cond-> (vec (mapcat orphan-lines (:orphaned r)))
      (and more (pos? more))
      (conj (str "- " more " more orphaned; complete list: "
                 (orphaned-rest-call (:resume/parent r)))))))

(defn- blocks
  "The rendered blocks of R in order: [id deps thunk], where THUNK answers
   the block's lines and DEPS is all of R it reads (so a block whose deps
   did not change need not be rendered again)."
  [r]
  (let [blk (fn [title k f] (fn [] (section-block (str title " (" (count (get r k)) ")") (map f (get r k)))))]
    (concat
     [[:header nil #(header-lines r)]
      [:orphaned [(:orphaned r) (get-in r [:dropped :orphaned]) (:resume/parent r)]
       #(section-block (str "ORPHANED (" (count (:orphaned r)) ")") (orphaned-lines r))]
      [:running (:running r) (blk "RUNNING" :running #(row-line :running %))]
      [:ended (:ended r) (blk "ENDED" :ended #(row-line :ended %))]
      [:cards (:cards r) #(section-block "CARDS" (cards-lines (:cards r)))]
      [:branches (:branches r) (blk "BRANCHES" :branches #(row-line :branches %))]
      [:worktrees-unnamed (:worktrees-unnamed r)
       (blk "WORKTREES-UNNAMED" :worktrees-unnamed #(row-line :worktrees-unnamed %))]
      [:waiting (:waiting r) #(section-block "WAITING" (waiting-lines (:waiting r)))]]
     (for [k (extra-sections r)]
       [k (get r k) #(let [rows (rows-of (get r k))]
                       (section-block (str (str/upper-case (name k)) " (" (count rows) ")")
                                      (map (fn [row] (row-line k row)) rows)))])
     [[:residue (:residue r) #(when-let [{:keys [id text]} (:residue r)]
                                [(str "RESIDUE " (val-str id)) (one-line (or text ""))])]
      [:unavailable (:unavailable r)
       #(section-block "UNAVAILABLE" (map (fn [u] (row-line :unavailable u)) (:unavailable r)))]
      [:dropped nil #(dropped-lines r)]])))

(defn render-lines
  "Every rendered line of REPORT, in section order."
  [r]
  (mapcat (fn [[_ _ thunk]] (thunk)) (blocks r)))

(defn- text-of [r]
  (str/join "\n" (render-lines r)))

(defn- fmt-of [fmt]
  (let [fmt (if (map? fmt) (:format fmt) fmt)]
    (if (= :edn (keyword (name (or fmt :text)))) :edn :text)))

(defn- string-of
  "The string `render` answers for R in format FMT (:text or :edn)."
  [r fmt]
  (binding [*specs* (or (specs-of r) *specs*)
            *memo*  (or *memo* (atom (or (::prints (meta r)) {})))]
    (if (= :edn fmt) (edn-string r) (text-of r))))

(defn- print-row!
  "Every string ROW of report key K can render to, computed into `*memo*`:
   its text line (clipped to its :row-chars) and its edn string (bounded)."
  [k row]
  (case k
    :orphaned (orphan-lines row)
    :waiting  nil
    :cards    nil
    (row-line k row))
  (edn-row k row))

(defn- print-rows
  "[v' failed?]: V, the value of report key K, its rows printed into
   `*memo*` one by one; a row that fails to print is removed from V."
  [k v]
  (let [failed? (volatile! false)
        rows    (fn [ctx-k xs]
                  (into (empty xs)
                        (filter (fn [row]
                                  (try (print-row! ctx-k row)
                                       (when (= ctx-k :waiting) (row-line :asks :waiting row))
                                       true
                                       (catch Throwable _ (vreset! failed? true) false))))
                        xs))]
    [(cond
       (sequential? v) (vec (rows k v))
       (map? v)        (reduce-kv (fn [m mk mv]
                                    (assoc m mk (if (sequential? mv) (vec (rows k mv)) mv)))
                                  {} v)
       :else           (try (row-line k v) (memo [:edn-leaf v] #(print-bounded v)) v
                            (catch Throwable _ (vreset! failed? true) nil)))
     @failed?]))

(defn pre-print
  "{:value v' :prints memo :failed? b} for value V of report key K with key
   SPEC: each row's text line and edn string printed now (*print-length*
   and *print-level* bound, the row's character cap applied), on the
   calling thread, so the section task prints and the caller only joins
   strings (`with-prints`, `trim`). A row that fails to print is removed
   and :failed? is true (the caller lists \"render failed: <key>\")."
  [k v spec]
  (binding [*specs*        {k spec}
            *memo*         (atom {})
            *render-fails* (atom #{})]
    (let [[v' failed?] (print-rows k v)]
      ;; a :render that threw gave the generic line (the row stays) and is
      ;; listed like a row that could not print
      {:value v' :prints @*memo* :failed? (or failed? (boolean (seq @*render-fails*)))})))

(defn with-prints
  "REPORT carrying PRINTS (the merged :prints of `pre-print`) in its
   metadata; `trim` and `render` start their memo from it."
  [report prints]
  (vary-meta report assoc ::prints prints))

(defn render-string
  "The string the verb answers for REPORT in format FMT: the text, or the
   edn string (`edn-string`, it reads back with clojure.edn). The row
   strings printed inside the section task (`with-prints`) are reused, so
   the caller's thread only joins strings."
  [report fmt]
  (let [fmt (fmt-of fmt)
        r   (render report fmt)]
    (if (= :edn fmt) (string-of r :edn) r)))

(defn with-chars
  "REPORT with :chars set to the length of its own rendered string in
   format FMT (default :text), a fixed point: the count is part of the
   string it counts. :chars counts UTF-16 code units (String/length), not
   code points nor bytes."
  ([r] (with-chars r :text))
  ([r fmt]
   (let [fmt (fmt-of fmt)]
     (loop [r (assoc r :chars 0) n 0]
       (let [c (count (string-of r fmt))]
         (if (or (= c (:chars r)) (> n 4))
           r
           (recur (assoc r :chars c) (inc n))))))))

(defn render
  "The compact text of REPORT, one line per row (the default), or with
   format :edn the report map itself, whose printed string (pr-str) is what
   the verb answers. Each carries :chars = the length of its own string in
   that format (UTF-16 code units)."
  ([report] (render report :text))
  ([report fmt]
   (let [fmt (fmt-of fmt)
         r   (with-chars report fmt)]
     (if (= :edn fmt)
       r
       (string-of r :text)))))

;; ---------------------------------------------------------------------------
;; Trimming
;; ---------------------------------------------------------------------------

(defn- count-cut
  "R with N more cut under :dropped K and the call listing the rest (the
   key spec's :rest-call first, then `rest-calls`)."
  [r k n]
  (if (pos? n)
    (let [call (or (:rest-call (get *specs* k)) (rest-calls k))]
      (-> r
          (update-in [:dropped k] (fnil + 0) n)
          (cond-> call (assoc-in [:rest k] call))))
    r))

(defn- cap-rows
  "Keep the first N rows of section K (rows come newest first), counting
   the rest."
  [r k n]
  (let [rows (get r k)]
    (if (and n (> (count rows) n))
      (-> r (assoc k (vec (take n rows))) (count-cut k (- (count rows) n)))
      r)))

(defn- card-count [cards]
  (reduce + 0 (map count (vals (dissoc cards :next-wave)))))

(defn- cap-cards
  "At most :cards :rows card rows over every status, in status order, and
   at most :next-wave :rows next-wave ids."
  [r]
  (if-let [cards (:cards r)]
    (let [limit    (get-in caps [:cards :rows])
          statuses (sort-by str (remove #{:next-wave} (keys cards)))
          [kept _] (reduce (fn [[acc left] s]
                             (let [rows (vec (get cards s))]
                               [(assoc acc s (vec (take left rows))) (max 0 (- left (count rows)))]))
                           [{} limit] statuses)
          kept     (cond-> kept (contains? cards :next-wave) (assoc :next-wave (vec (:next-wave cards))))
          r        (-> r (assoc :cards kept) (count-cut :cards (- (card-count cards) (card-count kept))))
          nw       (:next-wave kept)
          nw-cap   (get-in caps [:next-wave :rows])]
      (if (> (count nw) nw-cap)
        (-> r (assoc-in [:cards :next-wave] (vec (take nw-cap nw)))
            (count-cut :next-wave (- (count nw) nw-cap)))
        r))
    r))

(defn- section-chars [k rows]
  (reduce + 0 (map #(inc (count (row-line k %))) rows)))

(defn- cap-branches
  "Branch rows within :branches :chars, merged rows cut before the others."
  [r]
  (let [limit (get-in caps [:branches :chars])]
    (loop [r r]
      (let [rows (vec (:branches r))]
        (if (or (empty? rows) (<= (section-chars :branches rows) limit))
          r
          (let [i (or (last (keep-indexed (fn [i b] (when (:merged? b) i)) rows))
                      (dec (count rows)))]
            (recur (-> r
                       (assoc :branches (into (subvec rows 0 i) (subvec rows (inc i))))
                       (count-cut :branches 1)))))))))

(defn- cut-residue
  "Residue text cut to N characters, the cut counted in characters."
  [r n]
  (let [text (get-in r [:residue :text])]
    (if (and (string? text) (> (count text) n))
      (-> r
          (assoc-in [:residue :text] (clip text n))
          (count-cut :residue-chars (- (count text) n)))
      r)))

(defn- cap-orphaned
  "At most `max-orphaned` orphaned rows kept whole; the rest counted under
   :dropped :orphaned with the call that lists them all."
  [r]
  (let [rows (:orphaned r)]
    (if (> (count rows) max-orphaned)
      (-> r
          (assoc :orphaned (vec (take max-orphaned rows)))
          (update-in [:dropped :orphaned] (fnil + 0) (- (count rows) max-orphaned))
          (assoc-in [:rest :orphaned] (orphaned-rest-call (:resume/parent r))))
      r)))

(defn- cap-extra-sections
  "Every extra section within the :rows cap of its key spec (200 at most)."
  [r]
  (reduce (fn [r k]
            (if (sequential? (get r k))
              (cap-rows r k (min 200 (or (get-in (spec-of k) [:cap :rows]) 200)))
              r))
          r (extra-sections r)))

(defn apply-caps
  "REPORT with every section within its cap of `caps`, each cut counted."
  [report]
  (-> report
      cap-orphaned
      (cap-rows :running (get-in caps [:running :rows]))
      (cap-rows :ended (get-in caps [:ended :rows]))
      cap-cards
      cap-branches
      cap-extra-sections
      (cut-residue (get-in caps [:residue :chars]))))

(defn- drop-last-row
  "R with the last row of the vector at PATH removed, counted under K; nil
   when PRED selects no row there."
  ([r path k] (drop-last-row r path k any?))
  ([r path k pred]
   (let [rows (vec (get-in r path))]
     (when-let [i (last (keep-indexed (fn [i x] (when (pred x) i)) rows))]
       (-> r
           (assoc-in path (into (subvec rows 0 i) (subvec rows (inc i))))
           (count-cut k 1))))))

(defn- drop-card-title
  "R with the title of the last titled card removed (its id kept)."
  [r]
  (let [cards (:cards r)
        spots (for [s (sort-by str (remove #{:next-wave} (keys cards)))
                    [i row] (map-indexed vector (get cards s))
                    :when (some? (second row))]
                [s i])]
    (when-let [[s i] (last spots)]
      (-> r
          (update-in [:cards s] vec)
          (assoc-in [:cards s i 1] nil)
          (count-cut :card-titles 1)))))

(defn- drop-residue [r]
  (when (:residue r)
    (-> r (dissoc :residue) (count-cut :residue 1))))

(defn- drop-extra-row
  "R with the last row of an extra section removed: the lowest :drop-rank
   first (ties: the section rendered last first); a :never-drop? key is
   kept. A value that is not a row vector goes whole, counted as 1."
  [r]
  (let [ks (->> (extra-sections r)
                reverse
                (remove #(:never-drop? (spec-of %)))
                (sort-by #(or (:drop-rank (spec-of %)) 0)))]
    (some (fn [k]
            (let [v (get r k)]
              (if (sequential? v)
                (drop-last-row r [k] k)
                (-> r (dissoc k) (count-cut k 1)))))
          ks)))

(defn- strip-orphan-detail
  "R with the detail of the last orphaned row that still has any removed:
   its agent id and resume call stay."
  [r]
  (let [rows (vec (:orphaned r))
        i    (last (keep-indexed (fn [i o] (when (seq (dissoc o :agent :resume)) i)) rows))]
    (when i
      (-> r
          (assoc-in [:orphaned i] (select-keys (rows i) [:agent :resume]))
          (count-cut :orphaned-detail 1)))))

(defn- drop-sense-log [r]
  (when (:sense-log r)
    (-> r (dissoc :sense-log) (count-cut :sense-log 1))))

(def ^:private steps
  "The step fn per entry of `drop-order` and `fallback-order`: R -> a
   smaller R, or nil when the step has nothing left to remove."
  {:next-wave           #(drop-last-row % [:cards :next-wave] :next-wave)
   :ended               #(drop-last-row % [:ended] :ended)
   :merged-branches     #(drop-last-row % [:branches] :branches :merged?)
   :card-titles         drop-card-title
   :residue-beyond-keep #(let [r' (cut-residue % (get-in caps [:residue :keep-chars]))]
                           (when-not (= r' %) r'))
   :residue             drop-residue
   :running             #(drop-last-row % [:running] :running)
   :branches            #(drop-last-row % [:branches] :branches)
   :worktrees-unnamed   #(drop-last-row % [:worktrees-unnamed] :worktrees-unnamed)
   :cards               #(some (fn [s] (drop-last-row % [:cards s] :cards))
                               (reverse (sort-by str (remove #{:next-wave} (keys (:cards %))))))
   :extra-sections      drop-extra-row
   :orphaned-detail     strip-orphan-detail
   :sense-log           drop-sense-log})

(defn- block-stats
  "{:chars :lines :clips :fails} of one block of `blocks`, memoised by its
   id and deps while `*memo*` is bound: a drop step re-measures only the
   block it changed, and each row's line is rendered once per trim."
  [[id deps thunk]]
  (let [f (fn []
            (let [c (atom 0) fl (atom #{})
                  lines (binding [*clips* c *render-fails* fl] (doall (thunk)))]
              {:chars (reduce + 0 (map count lines)) :lines (count lines)
               :clips @c :fails @fl}))]
    (if (some? deps) (memo [:block id deps] f) (f))))

(defn- text-stats
  "{:size :clips :fails} of R's text: the sum of its line lengths plus the
   newlines between them, equal to (count (render R))."
  [r]
  (let [ss (map block-stats (blocks r))
        n  (reduce + 0 (map :lines ss))]
    {:size  (+ (reduce + 0 (map :chars ss)) (max 0 (dec n)))
     :clips (reduce + 0 (map :clips ss))
     :fails (reduce into #{} (map :fails ss))}))

(def edn-row-min-chars
  "The character cap of one printed edn row is the larger of this and the
   key's :row-chars."
  2000)

(defn- print-bounded
  "X printed as edn with *print-length* and *print-level* bound."
  [x]
  (binding [*print-length* 50 *print-level* 8 *print-meta* false *print-namespace-maps* false]
    (pr-str x)))

(defn- edn-row
  "[s clipped?]: ROW of key K printed as edn, memoised. A row whose print
   is longer than its cap, or does not read back equal (an elided level or
   length), is replaced by its print clipped to the cap, as an edn string:
   the answer always reads back with clojure.edn."
  [k row]
  (memo [:edn-row k row]
        (fn []
          (let [s (print-bounded row)
                n (max edn-row-min-chars (or (row-chars-of k) 0))]
            (if (and (<= (count s) n)
                     (= row (try (edn/read-string s) (catch Exception _ ::unreadable))))
              [s false]
              [(pr-str (clip s n)) true])))))

(defn- edn-of
  "The edn string of value V of key K, joined from the printed rows: a
   sequential value from each row's `edn-row`, a map entry by entry, a
   leaf printed once (memoised)."
  [k v]
  (cond
    (sequential? v) (str "["
                         (str/join " " (map (fn [row]
                                              (let [[s c?] (edn-row k row)]
                                                (when (and c? *clips*) (swap! *clips* inc))
                                                s))
                                            v))
                         "]")
    (map? v)        (str "{"
                         (str/join ", " (map (fn [[mk mv]] (str (print-bounded mk) " " (edn-of k mv))) v))
                         "}")
    :else           (memo [:edn-leaf v] #(print-bounded v))))

(defn- edn-entry
  "The printed entry \"k v\" of report entry [K V], memoised per entry; the
   rows it clipped are counted in `*clips*` also on a memo hit."
  [[k v]]
  (let [[s clips] (memo [:edn k v]
                        (fn []
                          (let [c (atom 0)
                                s (binding [*clips* c] (str (print-bounded k) " " (edn-of k v)))]
                            [s @c])))]
    (when (and *clips* (pos? clips)) (swap! *clips* + clips))
    s))

(defn edn-string
  "The edn answer of R: its entries' printed strings joined; reads back
   with clojure.edn."
  [r]
  (str "{" (str/join ", " (map edn-entry r)) "}"))

(defn- edn-size
  "(count (edn-string R)) from the memoised entry strings."
  [r]
  (let [n (count r)]
    (+ 2 (* 2 (max 0 (dec n)))
       (reduce + 0 (map (comp count edn-entry) r)))))

(defn- note-render-fails
  "R with one :unavailable entry \"render failed: <key>\" per key in FAILS
   not yet listed."
  [r fails]
  (reduce (fn [r k]
            (let [row {:section k :reason (str "render failed: " k)}]
              (if (some #{row} (:unavailable r)) r (update r :unavailable (fnil conj []) row))))
          r (sort-by str fails)))

(defn- settle
  "R measured in format FMT: :dropped :clipped set to the rows its text
   clips (text only), render failures listed under :unavailable, and
   :chars set to the measured length (a fixed point)."
  [r fmt]
  (loop [r r n 0]
    (let [{:keys [size clips fails]} (if (= :edn fmt)
                                         (let [c (atom 0) size (binding [*clips* c] (edn-size r))]
                                           {:size size :clips @c})
                                         (text-stats r))
          r' (-> r
                 (note-render-fails fails)
                 (cond-> (pos? (or clips 0)) (assoc-in [:dropped :clipped] clips)
                         (zero? (or clips 0)) (update :dropped #(not-empty (dissoc % :clipped))))
                 (cond-> (nil? (:dropped r)) (dissoc :dropped))
                 (assoc :chars size))]
      (if (or (= r' r) (> n 6)) r' (recur r' (inc n))))))

(def min-budget "The smallest budget; a smaller one is clamped up." 300)

(def max-budget "The largest budget; a larger one is clamped down." 50000)

(defn clamp-budget
  "[budget clamped?]: BUDGET within `min-budget`..`max-budget`."
  [budget]
  (let [b (-> budget (max min-budget) (min max-budget))]
    [b (not= b budget)]))

(defn trim
  "REPORT within BUDGET characters of its rendered string in format FMT
   (:text, the default, or :edn): the caps first (`caps`, the sections' key
   specs, at most 50 orphaned rows), then the steps of `drop-order`, then
   `fallback-order`, each taken only while the string is over the budget.
   Every cut is counted in :dropped {key count} with the call listing the
   rest under :rest; a row cut to its :row-chars counts under :dropped
   :clipped. BUDGET is clamped to 300..50000 (:budget-clamped names the
   value asked for). The rows of `never-dropped` stay; an answer longer
   than the budget says :over-budget? true. :budget and :chars are set;
   :chars is the length of the string in UTF-16 code units.

   Linear: every row's line and every entry's printed length is computed
   once and memoised; a drop step re-measures only the block it changed;
   the string itself is built once, by `render`. The key specs are read
   from REPORT's metadata (`with-specs`)."
  ([report] (trim report default-budget))
  ([report budget] (trim report budget :text))
  ([report budget fmt]
   (let [fmt            (fmt-of fmt)
         asked          budget
         [budget clamp?] (clamp-budget budget)
         order          (into drop-order fallback-order)
         specs          (specs-of report)]
     (binding [*specs* specs
               *memo*  (atom (or (::prints (meta report)) {}))]
       (let [start (-> report
                       (assoc :budget budget)
                       (dissoc :over-budget? :budget-clamped)
                       (cond-> clamp? (assoc :budget-clamped asked))
                       apply-caps)
             done  (loop [r start]
                     (let [r (settle r fmt)]
                       (if (<= (:chars r) budget)
                         r
                         (if-let [r' (some (fn [k] ((steps k) r)) order)]
                           (recur r')
                           (settle (assoc r :over-budget? true) fmt)))))]
         (with-specs done specs))))))
