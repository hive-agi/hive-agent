(ns hive-agent.sixth-sense.git-progress-test
  "Git progress against STUB ports: a scripted IWorktreeLister, a stub
   ICommitInfo and ISpawnSource, a stub clock and a RECORDING sink in front
   of a real sensorium. No thread: tests drive `tick!`."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.sixth-sense.classes :as classes]
            [hive-agent.sixth-sense.collect :as collect]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.git-progress :as gp]
            [hive-agent.sixth-sense.liveness :as liveness]
            [hive-agent.sixth-sense.schema :as schema]
            [hive-agent.sixth-sense.state :as state]))

(defn- w [repo path branch head & {:as more}]
  (merge #:worktree{:repo repo :path path :branch branch :head head}
         (update-keys (or more {}) #(keyword "worktree" (name %)))))

(def a1 (w "/r/hive-agent" "/wt/a" "w1/a" "aaaaaaa1111"))
(def a2 (w "/r/hive-agent" "/wt/a" "w1/a" "aaaaaaa2222"))
(def b1 (w "/r/hive-git" "/wt/b" "w1/b" "bbbbbbb1111" :owner "ling-b"))
(def b2 (w "/r/hive-git" "/wt/b" "w1/b" "bbbbbbb2222" :owner "ling-b"))
(def c1 (w "/r/dirge" "/wt/c" "w1/c" "ccccccc1111"))

(def registry
  [{:agent "ling-a" :parent "coord" :cwd "/wt/a/src"}
   {:agent "ling-b" :parent "coord-b" :cwd "/elsewhere"}
   {:agent "ling-z" :parent "coord" :cwd "/wt/b"}])

;; =============================================================================
;; Pure: commit-senses
;; =============================================================================

(deftrifecta commit-senses
  hive-agent.sixth-sense.git-progress/commit-senses
  {:golden-path "test/golden/ss-commit-senses.edn"
   :apply?      true
   :cases       {:first-poll-seeds    [nil [a1 b1] registry]
                 :no-change           [{"/wt/a" "aaaaaaa1111"} [a1] registry]
                 :head-moved          [{"/wt/a" "aaaaaaa1111" "/wt/b" "bbbbbbb1111"} [a2 b1] registry]
                 :owner-beats-cwd     [{"/wt/b" "bbbbbbb1111"} [b2] registry]
                 :new-worktree        [{"/wt/a" "aaaaaaa1111"} [a1 c1] registry]
                 :removed-is-silent   [{"/wt/a" "aaaaaaa1111" "/wt/c" "ccccccc1111"} [a1] registry]
                 :unattributed        [{} [c1] registry]
                 :ordered-by-repo     [{} [b2 a2 c1] []]
                 :subject-in-text     [{} [(assoc a2 :worktree/subject "feat: x")] registry]}
   :mutations   [["first poll emits"      (fn [prev cur reg] (gp/commit-senses (or prev {}) cur reg))]
                 ["cwd beats owner"       (fn [prev cur reg] (gp/commit-senses prev (map #(dissoc % :worktree/owner) cur) reg))]
                 ["no prev-head"          (fn [prev cur reg] (mapv #(assoc-in % [:detail :prev-head] nil) (gp/commit-senses prev cur reg)))]
                 ["input order"           (fn [prev cur reg] (let [s (gp/commit-senses prev cur reg)]
                                                               (vec (sort-by #(get-in % [:detail :head]) s))))]
                 ["removed emits"         (fn [prev cur reg] (into (gp/commit-senses prev cur reg)
                                                                   (for [[p h] prev :when (not (some #(= p (:worktree/path %)) cur))]
                                                                     {:class :commit :detail {:path p :prev-head h}})))]]})

(def gen-wt
  (gen/let [repo (gen/elements ["/r/x" "/r/y" "/r/z"])
            path (gen/elements ["/wt/1" "/wt/2" "/wt/3" "/wt/4"])
            head (gen/elements ["h1" "h2" "h3"])]
    (w repo path "br" head)))

(def gen-snapshot
  (gen/fmap #(vals (into {} (map (juxt :worktree/path identity)) %)) (gen/vector gen-wt 0 4)))

(defspec first-poll-only-seeds 100
  (prop/for-all [cur gen-snapshot]
    (empty? (gp/commit-senses nil cur registry))))

(defspec one-sense-per-moved-head-in-repo-path-order 200
  (prop/for-all [prev gen-snapshot cur gen-snapshot]
    (let [ph     (gp/heads prev)
          moved  (filter #(not= (:worktree/head %) (get ph (:worktree/path %))) cur)
          senses (gp/commit-senses ph cur [])]
      (and (= (count moved) (count senses))
           (= (set (map :worktree/path moved)) (set (map #(get-in % [:detail :path]) senses)))
           (= senses (sort-by (juxt #(get-in % [:detail :repo]) #(get-in % [:detail :path])) senses))
           (every? #(= :commit (:class %)) senses)))))

(deftest attribution-order-owner-then-registry-then-nil
  (is (= {:agent "ling-b" :parent "coord-b"} (gp/attribute b1 registry)) "owner, parent from its entry")
  (is (= {:agent "ling-a" :parent "coord"} (gp/attribute a1 registry)) "cwd inside the worktree")
  (is (= {:agent "ling-k" :parent "p"}
         (gp/attribute c1 [{:agent "ling-k" :parent "p" :worktree "/wt/c"}])) "kanban worktree")
  (is (= {:agent nil :parent nil} (gp/attribute c1 registry)))
  (is (= {:agent nil :parent nil} (gp/attribute (w "/r" "/wt/ab" "x" "h") [{:agent "a" :cwd "/wt/a"}]))
      "a sibling path with a shared prefix is not inside"))

;; =============================================================================
;; Receptor: commit is opt-in
;; =============================================================================

(def commit-sense
  (core/perceive (classes/registry) nil (gp/commit-shout (first (gp/commit-senses {} [a2] registry)) 5)))

(deftest commit-is-a-class-but-not-in-the-default-receptor
  (is (contains? (classes/class-set classes/default-registry) :sense/commit))
  (is (schema/valid-sense? commit-sense))
  (is (= :sense/commit (:sense/class commit-sense)))
  (testing "the open (default) receptor and a classes-less receptor do not admit it"
    (is (not (core/admits? core/open-receptor commit-sense)))
    (is (not (core/admits? (core/->receptor {:parent "coord"}) commit-sense)))
    (is (nil? (core/perceive (classes/registry) core/open-receptor
                             (gp/commit-shout (first (gp/commit-senses {} [a2] registry)) 5)))))
  (testing "a receptor naming it does"
    (is (core/admits? (core/->receptor {:classes ["commit"]}) commit-sense))
    (is (core/admits? (core/->receptor {:classes ["completed" "commit"]}) commit-sense)))
  (testing "other classes are still admitted by the open receptor"
    (is (core/admits? core/open-receptor (assoc commit-sense :sense/class :sense/completed)))))

;; =============================================================================
;; Boundary: the source over stub ports
;; =============================================================================

(defrecord ScriptedLister [snapshots* calls*]
  gp/IWorktreeLister
  (list-worktrees [_ opts]
    (swap! calls* conj opts)
    (let [[s & more] @snapshots*]
      (reset! snapshots* (or more [s]))
      s)))

(defrecord StubInfo [asked*]
  gp/ICommitInfo
  (subject [_ repo head] (swap! asked* conj [repo head]) (str "subject of " head)))

(defrecord StubSpawns [spawns]
  liveness/ISpawnSource
  (spawns [_] spawns))

(defn- rig [snapshots]
  (let [recorded (atom [])
        asked    (atom [])
        s        (state/->sensorium {:clock (constantly 77) :project-fn (constantly nil)})
        src      (gp/git-progress-source {:lister (->ScriptedLister (atom snapshots) (atom []))
                                          :info (->StubInfo asked)
                                          :spawn-source (->StubSpawns registry)
                                          :clock (constantly 42)
                                          :root "/r"
                                          :interval-ms nil})]
    (collect/attach! src (fn [shout] (swap! recorded conj shout) (state/sense! s shout)))
    {:src src :recorded recorded :asked asked :s s}))

(deftest source-seeds-then-emits-one-shout-per-head-change
  (let [{:keys [src recorded asked s]} (rig [[a1 b1] [a1 b1] [a2 b1 c1] nil [a2]])]
    (is (= :git-progress (collect/source-name src)))
    (is (collect/source-attached? src))
    (is (= [] (gp/tick! src)) "first poll seeds")
    (is (= [] (gp/tick! src)) "nothing moved")
    (let [shouts (gp/tick! src)]
      (is (= ["unknown" "ling-a"] (mapv :agent-id shouts)) "repo order: dirge < hive-agent")
      (is (= ["/r/dirge" "/r/hive-agent"] (mapv (comp :repo :commit :data) shouts))))
    (is (= #{["/r/hive-agent" "aaaaaaa2222"] ["/r/dirge" "ccccccc1111"]} (set @asked))
        "subjects read for moved heads only")
    (is (= [] (gp/tick! src)) "an unlistable fleet changes nothing")
    (is (= [] (gp/tick! src)) "a removed worktree yields nothing")
    (is (= 2 (count @recorded)))
    (let [drained (:senses (state/drain s nil (core/->receptor {:classes ["commit"]}) nil))
          a       (first (filter #(= "ling-a" (:sense/agent %)) drained))]
      (is (= 2 (count drained)) "stored through the same sink as liveness")
      (is (= "w1/a aaaaaaa subject of aaaaaaa2222" (:sense/text a)))
      (is (= "coord" (:sense/parent a)))
      (is (= "hive-agent" (:sense/project a)))
      (is (= {:repo "/r/hive-agent" :branch "w1/a" :head "aaaaaaa2222"
              :prev-head "aaaaaaa1111" :path "/wt/a"}
             (get-in a [:sense/detail :commit])))
      (is (empty? (:senses (state/drain s nil core/open-receptor nil)))
          "the default receptor hears none of it"))
    (collect/detach! src)
    (is (not (collect/source-attached? src)))))

(deftest disabled-by-default
  (is (= {:enabled? false :interval-ms 30000 :root gp/default-root} (gp/read-config nil)))
  (is (= [] (gp/configured-sources (gp/read-config nil))))
  (is (= {:enabled? true :interval-ms 5000 :root "/x"}
         (gp/read-config {:enabled? true :interval-ms 5000 :root "/x"})))
  (is (= [:git-progress]
         (mapv collect/source-name (gp/configured-sources {:enabled? true :interval-ms 0 :root "/x"})))))
