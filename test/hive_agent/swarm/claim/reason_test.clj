(ns hive-agent.swarm.claim.reason-test
  "`reason` against its oracles: `span` for conflicts and warnings, `waits`
   for deadlocks. Git is a stub resolver over a map of worktree roots, the
   call graph is a generated map, so no repository or carto index is needed."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.claim.reason :as reason]
            [hive-agent.swarm.claim.span :as span]
            [hive-agent.swarm.claim.waits :as waits]))

;; =============================================================================
;; Stubs
;; =============================================================================

(def ^:private worktrees
  {"/r"       "/r/.git"
   "/r/.wt/x" "/r/.git"
   "/q"       "/q/.git"})

(defn- stub-resolver
  "Longest worktree root containing `dir` wins, as git's discovery does."
  [dir]
  (when-let [top (->> (keys worktrees)
                      (filter #(or (= dir %) (str/starts-with? dir (str % "/"))))
                      (sort-by count >)
                      first)]
    (let [r (subs dir (count top))]
      {:common-dir (worktrees top)
       :toplevel   top
       :prefix     (if (str/blank? r) "" (str (subs r 1) "/"))})))

(def ^:private ctx {:resolver stub-resolver :cwd "/r"})

(def ^:private f "/r/src/a.clj")

(defn- held [slave s] (assoc (span/span s) :claim/slave slave))

(defn- strip [c] (dissoc c :message :why))

(defn- triples [cs] (set (map (juxt :held-by :qn :reason) cs)))

;; =============================================================================
;; Golden: the contract and the provenance
;; =============================================================================

(deftest signature-vs-caller-cites-the-call-edge
  (let [hs [(held "ling-1" (span/form-span f "app/alpha" :signature))]
        cs (reason/conflicts hs (span/form-span f "app/beta" :body) "ling-2"
                             {:callers-fn {"app/alpha" ["app/beta"]}})
        c  (first cs)]
    (is (= 1 (count cs)))
    (is (= {:file f :qn "app/alpha" :held-qn "app/alpha" :mode :signature
            :held-by "ling-1" :reason :signature-vs-caller :caller "app/beta"
            :changer :held}
           (strip c)))
    (is (= [:blocks :signature-vs-caller] (-> c :why :rules)))
    (is (some #{[:claim/calls "app/beta" "app/alpha"]} (-> c :why :premises)))
    (is (some #{[:claim/holds "ling-1" [:held 0]]} (-> c :why :premises)))
    (is (some #{[:claim/wants "ling-2" [:wanted 0]]} (-> c :why :premises)))
    (is (= (span/explain (strip c)) (:message c)))))

(deftest the-wanted-signature-direction-cites-the-reverse-edge
  (let [hs [(held "ling-1" (span/form-span f "app/beta" :body))]
        c  (first (reason/conflicts hs (span/form-span f "app/alpha" :signature) "ling-2"
                                    {:callers-fn {"app/alpha" ["app/beta"]}}))]
    (is (= {:reason :signature-vs-caller :qn "app/alpha" :caller "app/beta"
            :held-qn "app/beta" :changer :wanted}
           (select-keys c [:reason :qn :caller :held-qn :changer])))
    (is (str/starts-with? (:message c) "ling-1 is editing app/beta, which calls app/alpha")
        "the requester changes the signature, so the message names the held caller")
    (is (some #{[:claim/calls "app/beta" "app/alpha"]} (-> c :why :premises)))))

(deftest same-form-and-file-claim-name-their-rule
  (let [same (first (reason/conflicts [(held "a" (span/form-span f "app/x" :body))]
                                      (span/form-span f "app/x" :body) "b" {}))
        file (first (reason/conflicts [(held "a" (span/file-span f))]
                                      (span/form-span f "app/x" :body) "b" {}))]
    (is (= [:blocks :same-form] (-> same :why :rules)))
    (is (= [:blocks :file-claim] (-> file :why :rules)))
    (is (= "app/x" (:qn file)) "a file claim reports the wanted form, as span does")
    (is (some #{[:claim/span [:held 0] f nil :file]} (-> file :why :premises)))))

(deftest own-claims-never-conflict
  (is (empty? (reason/conflicts [(held "a" (span/form-span f "app/x" :body))]
                                (span/form-span f "app/x" :body) "a" {}))))

(deftest cross-worktree-is-a-warning-with-its-own-rule
  (let [hs [(held "a" "/r/.wt/x/src/a.clj")]
        w  (span/form-span "/r/src/a.clj" "app/x" :body)
        {:keys [conflicts warnings]} (reason/assess hs w "b" {:ctx ctx})]
    (is (empty? conflicts))
    (is (= 1 (count warnings)))
    (is (= {:reason :cross-worktree :underlying :file-claim :severity :warning}
           (select-keys (first warnings) [:reason :underlying :severity])))
    (is (= [:cross-worktree :file-claim] (-> warnings first :why :rules)))
    (is (some #{[:claim/placed [:wanted 0] [:held 0] :cross-worktree]}
              (-> warnings first :why :premises)))))

(deftest a-cold-graph-reports-no-signature-conflict
  (let [hs [(held "a" (span/form-span f "app/alpha" :signature))]
        w  (span/form-span f "app/beta" :body)]
    (is (= 1 (count (reason/conflicts hs w "b" {:callers-fn {"app/alpha" ["app/beta"]}}))))
    (is (empty? (reason/conflicts hs w "b" {})))))

(deftest several-wanted-spans-are-the-union-in-wanted-order
  (let [hs [(held "a" (span/form-span f "app/x" :body))
            (held "c" (span/form-span f "app/y" :body))]
        ws [(span/form-span f "app/y" :body) (span/form-span f "app/x" :body)]]
    (is (= (mapcat #(span/conflicts nil hs % "b") ws)
           (map strip (reason/conflicts hs ws "b" {}))))))

(deftest a-key-deadlock-cites-both-waits
  (let [held    [{:key "k1" :agent "b"} {:key "k2" :agent "a"}]
        waiting [{:key "k1" :agent "a"} {:key "k2" :agent "b"}]
        [d :as ds] (reason/deadlocks held waiting)]
    (is (= 1 (count ds)))
    (is (= ["a" "b"] (:cycle d)))
    (is (= [[:claim/waits-for "a" "b"] [:claim/waits-for "b" "a"]]
           (mapv :fact (-> d :why :edges))))
    (is (= #{[:claim/waits-on "a" "k1"] [:claim/holds-key "k1" "b"]}
           (set (-> d :why :edges first :premises))))
    (is (= "Deadlock: a waits for b waits for a." (:message d)))))

(deftest a-span-block-closes-a-cycle-with-a-key-wait
  (testing "b waits on a key a holds; a wants a span b holds"
    (let [ds (reason/deadlocks [{:key "k1" :agent "a"}]
                               [{:key "k1" :agent "b"}]
                               {:held-spans [(held "b" (span/form-span f "app/x" :body))]
                                :wanted     (span/form-span f "app/x" :body)
                                :slave-id   "a"})
          ab (first (-> ds first :why :edges))]
      (is (= [["a" "b"]] (mapv :cycle ds)))
      (is (= [:waits-for-claim :blocks :same-form] (:rules ab))))))

(deftest no-cycle-no-deadlock
  (is (empty? (reason/deadlocks [{:key "k1" :agent "b"} {:key "k2" :agent "c"}]
                                [{:key "k1" :agent "a"} {:key "k2" :agent "b"}]))))

;; =============================================================================
;; Property: conflicts and warnings against span.clj
;; =============================================================================

(def ^:private files
  ["/r/src/a.clj" "/r/src/./a.clj" "src/a.clj" "/r/.wt/x/src/a.clj"
   "/r/src/b.clj" "/q/src/a.clj"])

(def ^:private qns ["n/a" "n/b" "n/c" "n/d"])
(def ^:private slaves ["l1" "l2" "l3"])

(def ^:private gen-span
  (gen/let [file (gen/elements files)
            qn   (gen/elements qns)
            mode (gen/frequency [[5 (gen/return :body)]
                                 [3 (gen/return :signature)]
                                 [1 (gen/return :file)]])]
    (if (= :file mode)
      (span/file-span file)
      (span/form-span file qn mode))))

(def ^:private gen-held
  (gen/vector (gen/let [s gen-span sl (gen/elements slaves)]
                (assoc s :claim/slave sl))
              0 8))

(def ^:private gen-callers
  (gen/map (gen/elements qns) (gen/vector (gen/elements qns) 0 3)))

(def ^:private gen-case
  (gen/hash-map :held    gen-held
                :wanted  gen-span
                :slave   (gen/elements slaves)
                :callers gen-callers
                :ctx     (gen/elements [nil ctx])))

(defspec conflicts-agree-with-span-exactly 300
  (prop/for-all [{:keys [held wanted slave callers ctx]} gen-case]
    (let [cf   #(get callers % [])
          ours (reason/assess held wanted slave {:callers-fn cf :ctx ctx})]
      (and (= (span/conflicts cf held wanted slave ctx) (mapv strip (:conflicts ours)))
           (= (span/warnings cf held wanted slave ctx) (mapv strip (:warnings ours)))
           (= (triples (span/conflicts cf held wanted slave ctx))
              (triples (reason/conflicts held wanted slave {:callers-fn cf :ctx ctx})))))))

(defspec a-cold-graph-yields-fewer-conflicts-never-wrong-ones 200
  (prop/for-all [{:keys [held wanted slave callers ctx]} gen-case]
    (let [cold (triples (reason/conflicts held wanted slave {:ctx ctx}))
          warm (triples (reason/conflicts held wanted slave
                                          {:callers-fn #(get callers % []) :ctx ctx}))]
      (and (set/subset? cold warm)
           (= cold (triples (span/conflicts nil held wanted slave ctx)))))))

(defspec every-conflict-explains-itself 200
  (prop/for-all [{:keys [held wanted slave callers ctx]} gen-case]
    (let [cf   #(get callers % [])
          seed (reason/facts held wanted {:slave-id slave :callers-fn cf :ctx ctx})]
      (every? (fn [{:keys [reason why message] :as c}]
                (and (string? message)
                     (= :blocks (first (:rules why)))
                     (some #{reason} (:rules why))
                     (every? #(contains? seed %) (:premises why))
                     (or (not= :signature-vs-caller reason)
                         (some #{[:claim/calls (:caller c) (:qn c)]} (:premises why)))))
              (reason/conflicts held wanted slave {:callers-fn cf :ctx ctx})))))

(deftest the-conflict-universe-holds-every-outcome
  (let [sample (gen/sample gen-case 300)
        found  (mapcat (fn [{:keys [held wanted slave callers ctx]}]
                         (let [{:keys [conflicts warnings]}
                               (reason/assess held wanted slave
                                              {:callers-fn #(get callers % []) :ctx ctx})]
                           (concat conflicts warnings)))
                       sample)]
    (is (= #{:file-claim :same-form :signature-vs-caller :cross-worktree}
           (set (map :reason found))))))

;; =============================================================================
;; Property: rules are monotone
;; =============================================================================

(defspec every-rule-is-monotone 100
  (prop/for-all [{:keys [held wanted slave callers ctx]} gen-case
                 k (gen/choose 0 30)]
    (let [all  (reason/facts held wanted {:slave-id slave :ctx ctx
                                          :callers-fn #(get callers % [])})
          fx   (:fixpoint/facts (reason/fixpoint all))
          part (set (take k (sort-by pr-str fx)))]
      (every? (fn [r]
                (set/subset? (set ((:rule/goal r) part))
                             (set ((:rule/goal r) fx))))
              (vals reason/rules)))))

;; =============================================================================
;; Property: deadlocks against claim.waits
;; =============================================================================

(def ^:private agents ["a" "b" "c" "d" "e"])
(def ^:private ks ["k1" "k2" "k3" "k4" "k5" "k6"])

(def ^:private gen-waits
  (gen/let [holders (gen/vector (gen/elements agents) (count ks))
            waiting (gen/vector (gen/tuple (gen/elements agents) (gen/elements ks)) 0 8)]
    {:held    (mapv (fn [k a] {:key k :agent a}) ks holders)
     :waiting (mapv (fn [[a k]] {:key k :agent a}) (distinct waiting))}))

(defspec deadlocks-agree-with-waits-exactly 200
  (prop/for-all [{:keys [held waiting]} gen-waits]
    (= (set (waits/deadlocks held waiting))
       (set (map :cycle (reason/deadlocks held waiting))))))

(defspec every-cycle-edge-is-a-derived-wait 100
  (prop/for-all [{:keys [held waiting]} gen-waits]
    (every? (fn [{:keys [cycle why]}]
              (and (= (count cycle) (count (:edges why)))
                   (every? #(= [:waits-for-key] (:rules %)) (:edges why))))
            (reason/deadlocks held waiting))))

(deftest the-wait-universe-holds-both-outcomes
  (let [found (map #(seq (reason/deadlocks (:held %) (:waiting %)))
                   (gen/sample gen-waits 80))]
    (is (some some? found))
    (is (some nil? found))))
