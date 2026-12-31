;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.card-claims-test
  "`agent claim-cards` over a stub store that answers as the host's
   dispatch-claim! does: ok with nothing written for a done card, and ok with
   the holder unchanged for a child of the holder."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.card-claims :as cc]
            [hive-agent.tools.caller :as caller]
            [hive-dsl.resolve :as resolve]
            [hive-agent.swarm.tools.agent.verbs :as verbs]))

;; ── stub store ───────────────────────────────────────────────────────────────

(defn- card
  ([status] {:status status :holder nil :since nil})
  ([status holder] {:status status :holder holder :since "t0"}))

(defn- claimed
  "Card ID after the host judged a claim by OWNER. As on the host, the lineage
   (a child of the holder, or a ling spawned for this card) is asked before
   whether the holder is dead."
  [{:keys [status holder] :as c} {:keys [parents dead spawned-for]} id owner]
  (cond
    (= "done" status)                c
    (nil? holder)                    (assoc c :holder owner :since "now")
    (= holder owner)                 c
    (= holder (get parents owner))   c
    (= id (get spawned-for owner))   c
    (contains? dead holder)          (assoc c :holder owner :since "now")
    :else                            ::refused))

(defn- rig
  "Ports over an atom of CARDS {id card}. WORLD: :parents {child parent},
   :dead #{owner}, :fail-claim? (fn [id owner]) makes that claim an error,
   :before (fn [store op id owner]) is another process path writing just
   before a :claim or :release of ours. A hand-over is a :release and then a
   :claim, as on the host. :writes counts our writes."
  ([cards] (rig cards {}))
  ([cards {:keys [parents dead fail-claim? before] :as world}]
   (let [store    (atom cards)
         writes   (atom 0)
         note!    (fn [op id owner]
                    (swap! writes inc)
                    (when before (before store op id owner)))
         claim!   (fn [{:keys [task-id owner]}]
                    (note! :claim task-id owner)
                    (if (and fail-claim? (fail-claim? task-id owner))
                      {:error :kanban/write-failed :message "store said no"}
                      (let [[old _] (swap-vals! store
                                                (fn [s]
                                                  (let [c (claimed (get s task-id) world task-id owner)]
                                                    (if (= ::refused c) s (assoc s task-id c)))))]
                        (if (= ::refused (claimed (get old task-id) world task-id owner))
                          {:error :kanban/claim-refused :message "claimed"}
                          {:ok {}}))))
         release! (fn [id]
                    (note! :release id nil)
                    (let [[old _] (swap-vals! store update id assoc
                                              :status "todo" :holder nil :since nil)]
                      (when-not (= "todo" (get-in old [id :status]))
                        {:error :card-claims/moved :message "the card was moved"})))]
     {:store  store
      :writes writes
      :ports  {:read-card     (fn [id] (get @store id))
               :holder-live?  (fn [owner] (not (contains? dead owner)))
               :same-session? (fn [_ _] false)
               :parent-of     (fn [id] (get parents id))
               :claim!        claim!
               :hand-over!    (fn [{:keys [task-id to]}]
                                (or (release! task-id)
                                    (if to (claim! {:task-id task-id :owner to}) {:ok {}})))}})))

(defn- call
  ([r caller ids] (call r caller ids {}))
  ([r caller ids more]
   (let [resp (cc/handle-claim-cards* (:ports r) (merge {:task_ids ids :_caller_id caller} more))]
     (try (assoc (json/read-str (:text resp) :key-fn keyword) :error? (boolean (:isError resp)))
          (catch Exception _ {:text (:text resp) :error? (boolean (:isError resp))})))))

(defn- held-by [r owner]
  (into #{} (keep (fn [[id c]] (when (= owner (:holder c)) id))) @(:store r)))

(defn- shape
  "The store without :since: a restored claim gets a new one."
  [cards]
  (update-vals cards #(select-keys % [:status :holder])))

;; ── claiming ─────────────────────────────────────────────────────────────────

(deftest claims-every-free-card
  (let [r (rig {"a" (card "todo") "b" (card "todo") "c" (card "todo")})]
    (is (= {:ok true :claimed ["a" "b"] :refused [] :error? false}
           (call r "ling-1" ["b" "a" "b"]))
        "sorted, each id once")
    (is (= #{"a" "b"} (held-by r "ling-1")))
    (is (nil? (get-in @(:store r) ["c" :holder])))))

(deftest a-card-the-caller-holds-is-claimed-and-never-undone
  (let [r (rig {"a" (card "doing" "ling-1") "b" (card "todo") "c" (card "todo" "other")})]
    (is (= ["a" "b"] (:claimed (call r "ling-1" ["a" "b"]))))
    (is (= "t0" (get-in @(:store r) ["a" :since])) "the claim it had is not rewritten")
    (is (false? (:ok (call r "ling-1" ["a" "b" "c"]))))
    (is (= #{"a" "b"} (held-by r "ling-1")))))

(deftest a-dead-holder-does-not-stop-a-claim
  (let [r (rig {"a" (card "doing" "ghost")} {:dead #{"ghost"}})]
    (is (true? (:ok (call r "ling-1" ["a"]))))
    (is (= #{"a"} (held-by r "ling-1")))
    (is (= "doing" (get-in @(:store r) ["a" :status])))))

;; ── refusals ─────────────────────────────────────────────────────────────────

(deftest a-refusal-known-from-the-read-writes-nothing
  (let [cards {"a" (card "todo") "b" (card "done") "c" (card "todo" "other")}
        r     (rig cards)
        res   (call r "ling-1" ["a" "b" "c" "nope"])]
    (is (false? (:ok res)))
    (is (true? (:error? res)))
    (is (= [] (:claimed res)))
    (is (= ["b" "c" "nope"] (mapv :id (:refused res))) "every refusal is named, not only the first")
    (is (re-find #"done" (:why (first (:refused res)))))
    (is (= {:holder "other" :since "t0"} (select-keys (second (:refused res)) [:holder :since])))
    (is (zero? @(:writes r)))
    (is (= cards @(:store r)))))

(deftest a-card-lost-after-the-read-undoes-the-claims-of-this-call
  (let [cards {"a" (card "todo") "b" (card "todo" "ghost") "c" (card "todo") "d" (card "todo" "ling-1")}
        r     (rig cards {:dead #{"ghost"} :fail-claim? (fn [id owner] (and (= "c" id) (= "ling-1" owner)))})
        res   (call r "ling-1" ["a" "b" "c" "d"])]
    (is (= [{:id "c" :holder nil :since nil :why "store said no"}] (:refused res)))
    (is (= [] (:claimed res)))
    (is (= [{:id "b" :holder "ghost" :since "now"}] (:restored res)) "its new since is said")
    (is (not (contains? res :not_undone)))
    (is (= (shape cards) (shape @(:store r))) "a is free, b is the ghost's again, d stays the caller's")))

(deftest a-claim-in-progress-is-taken-only-when-nothing-else-is
  (testing "its claim could not be undone without a status move"
    (let [r (rig {"a" (card "todo") "b" (card "doing")})]
      (is (= ["b"] (mapv :id (:refused (call r "ling-1" ["a" "b"])))))
      (is (zero? @(:writes r)))
      (is (true? (:ok (call r "ling-1" ["b"]))))
      (is (true? (:ok (call r "ling-1" ["a" "b"]))) "b is the caller's now, so only a is taken"))))

(deftest an-undo-that-cannot-be-done-is-reported
  (testing "the release failed: the caller still holds the card"
    (let [r     (rig {"a" (card "todo") "b" (card "todo")}
                     {:fail-claim? (fn [id _] (= "b" id))})
          ports (assoc (:ports r) :hand-over! (fn [_] {:error :kanban/write-failed :message "no release"}))
          res   (call (assoc r :ports ports) "ling-1" ["a" "b"])]
      (is (= [{:id "a" :holder "ling-1" :since "now" :why "no release"}] (:not_undone res)))))
  (testing "the give-back failed: nobody holds the card"
    (let [r   (rig {"a" (card "todo" "p") "b" (card "todo")}
                   {:parents {"x" "p"} :fail-claim? (fn [id owner] (or (= "b" id) (= "p" owner)))})
          res (call r "x" ["a" "b"] {:take_from_parent true})]
      (is (= [{:id "a" :holder nil :since nil :why "store said no"}] (:not_undone res))))))

(deftest a-throwing-port-is-a-refusal-and-the-rest-is-undone
  (let [cards {"a" (card "todo") "b" (card "todo")}
        r     (rig cards)
        claim (get-in r [:ports :claim!])
        ports (assoc (:ports r) :claim! (fn [{:keys [task-id] :as p}]
                                          (if (= "b" task-id) (throw (ex-info "boom" {})) (claim p))))]
    (is (= "boom" (:why (first (:refused (call (assoc r :ports ports) "ling-1" ["a" "b"]))))))
    (is (= cards @(:store r)))))

;; ── the parent's claim ───────────────────────────────────────────────────────

(deftest a-parents-claim-is-not-the-childs
  (let [world {:parents {"lead-1" "coordinator:7" "lead-2" "coordinator:7"}}
        r     (rig {"a" (card "todo" "coordinator:7")} world)]
    (testing "without the param both leads are refused, by the holder's name"
      (doseq [lead ["lead-1" "lead-2"]]
        (let [refused (first (:refused (call r lead ["a"])))]
          (is (= "coordinator:7" (:holder refused)))
          (is (re-find #"take_from_parent" (:why refused)))))
      (is (zero? @(:writes r))))
    (testing "with it the first lead takes the card, the second finds a sibling there"
      (is (true? (:ok (call r "lead-1" ["a"] {:take_from_parent true}))))
      (is (= "lead-1" (:holder (first (:refused (call r "lead-2" ["a"] {:take_from_parent "true"}))))))
      (is (= #{"a"} (held-by r "lead-1"))))))

(deftest take-from-parent-reaches-the-own-parent-only
  (let [r (rig {"a" (card "todo" "coordinator:8") "b" (card "todo" "grandparent")}
               {:parents {"lead-1" "coordinator:7" "coordinator:7" "grandparent"}})]
    (doseq [id ["a" "b"]]
      (is (false? (:ok (call r "lead-1" [id] {:take_from_parent true})))))
    (is (zero? @(:writes r)))))

(deftest a-parents-card-in-progress-cannot-be-handed-over
  (let [r (rig {"a" (card "doing" "coordinator:7")} {:parents {"lead-1" "coordinator:7"}})]
    (is (re-find #"doing" (:why (first (:refused (call r "lead-1" ["a"] {:take_from_parent true}))))))
    (is (zero? @(:writes r)))))

(deftest an-undo-gives-the-parent-its-claim-back
  (let [cards {"a" (card "todo" "coordinator:7") "b" (card "todo" "coordinator:7") "c" (card "todo")}]
    (doseq [bad ["b" "c"]]
      (let [r (rig cards {:parents {"lead-1" "coordinator:7"}
                          :fail-claim? (fn [id owner] (and (= bad id) (= "lead-1" owner)))})]
        (is (= [bad] (mapv :id (:refused (call r "lead-1" ["a" "b" "c"] {:take_from_parent true})))))
        (is (= (shape cards) (shape @(:store r))))))))

(defn- host
  "The host vars `host-ports` resolves, over the registry row ROW of the caller
   and an atom STORE of {card-id owner}, every card in todo."
  [row store]
  {'hive-mcp.vectordb.kanban-facade/get-entry-by-id        (fn [id] (when (contains? @store id) {:id id :content {:claim {:owner (@store id)}}}))
   'hive-mcp.tools.kanban.predicates/kanban-entry?         (constantly true)
   'hive-mcp.tools.kanban.predicates/normalize-status      identity
   'hive-mcp.tools.kanban.transitions/current-status       (constantly "todo")
   'hive-mcp.tools.kanban.claim/claim-of                   (fn [content] (when (:owner (:claim content)) (:claim content)))
   'hive-mcp.tools.kanban.claim/holder-live?               (constantly true)
   'hive-mcp.tools.kanban.claim/same-session?              (constantly false)
   'hive-mcp.tools.kanban.claim/read-session-records       (constantly [])
   'hive-mcp.tools.kanban.claim/sessions-dir               (atom "/nowhere")
   'hive-mcp.tools.kanban.events/dispatch-claim!           (fn [{:keys [task-id owner]}] (swap! store assoc task-id owner) {:ok {}})
   'hive-mcp.tools.kanban.events/dispatch-move!            (fn [{:keys [task-id]}] (swap! store assoc task-id nil) {:ok {}})
   'hive-mcp.swarm.datascript.queries/get-slave            (fn [id] (when (= id (:slave/id row)) row))})

(deftest only-the-real-spawner-counts-as-the-parent
  (doseq [[spawned-by ok?] [["ling-L" false] ["" false] [nil false] ["coordinator:B" true]]]
    (testing (str "parent coordinator:B is only named by the spawn; it was spawned by " (pr-str spawned-by))
      (let [store (atom {"a" "coordinator:B"})
            row   (cond-> {:slave/id "helper" :slave/parent "coordinator:B"}
                    spawned-by (assoc :slave/spawned-by spawned-by))]
        (with-redefs [resolve/try-resolve (host row store)]
          (let [res (json/read-str (:text (cc/handle-claim-cards {:task_ids ["a"] :take_from_parent true
                                                                  :_caller_id "helper"}))
                                   :key-fn keyword)]
            (is (= ok? (:ok res)))
            (is (= (if ok? "helper" "coordinator:B") (@store "a")))))))))

(deftest a-dead-holder-the-host-keeps-is-called-dead
  (testing "the host keeps the claim for a ling spawned for this very card"
    (let [r   (rig {"a" (card "todo" "ghost")} {:dead #{"ghost"} :spawned-for {"ling-1" "a"}})
          why (:why (first (:refused (call r "ling-1" ["a"]))))]
      (is (re-find #"ghost, which is dead" why))
      (is (= #{"a"} (held-by r "ghost"))))))

(deftest a-list-of-ids-that-cannot-be-used-is-named-as-such
  (let [r     (rig {"a" (card "todo")})
        error (fn [ids] (:text (call r "ling-1" ids)))]
    (is (re-find #"not valid JSON" (error "[\"a\", ")))
    (is (re-find #"not valid JSON" (error "[a, b]")))
    (is (re-find #"required" (error "[]")))
    (is (re-find #"required" (error nil)))
    (is (re-find #"names 51 cards.*at most 50" (error (map #(str "c" %) (range 51)))))
    (is (zero? @(:writes r)))
    (is (true? (:ok (call r "ling-1" (repeat 60 "a")))) "the bound counts cards, not mentions")
    (is (= cc/max-batch (get-in verbs/contributions [:claim-cards :params "task_ids" :maxItems]))
        "the param contract names the same bound")))

;; ── who is calling ───────────────────────────────────────────────────────────

(deftest the-caller-is-never-an-argument
  (testing "a ling's own id wins over ids in its arguments"
    (let [r (rig {"a" (card "todo")})]
      (binding [caller/*ling-id* "ling-real"]
        (call r "ling-forged" ["a"] {:agent_id "ling-forged" :owner "ling-forged"}))
      (is (= #{"a"} (held-by r "ling-real")))))
  (testing "no caller, or a coordinator lane that names no session, claims nothing"
    (doseq [id [nil "" "coordinator" "coordinator-hive"]]
      (let [r (rig {"a" (card "todo")})]
        (is (:error? (call r id ["a"] {:agent_id "ling-forged"})))
        (is (zero? @(:writes r))))))
  (testing "a project suffix or a transport session suffix is the same owner"
    (let [r (rig {"a" (card "todo" "coordinator:7") "b" (card "todo" "ling-1")})]
      (is (true? (:ok (call r "coordinator:7-hive" ["a"]))))
      (is (true? (:ok (call r "ling-1:12345" ["b"])))))))

(deftest one-session-under-two-ids-is-one-owner
  (let [r     (rig {"a" (card "todo" "coordinator:2418990")})
        ports (assoc (:ports r) :same-session? (fn [a b] (= #{"coordinator:2418990" "coordinator:a2f8cfa6"} #{a b})))]
    (is (true? (:ok (call (assoc r :ports ports) "coordinator:a2f8cfa6" ["a"]))))))

(deftest task-ids-are-read-in-every-wire-shape
  (is (= ["a" "b"] (cc/task-ids ["b" " a " "" nil "b"])))
  (is (= ["a" "b"] (cc/task-ids "[\"b\",\"a\"]")))
  (is (= ["a" "b"] (cc/task-ids "b, a")))
  (is (= [] (cc/task-ids nil)))
  (is (= [] (cc/task-ids " ")))
  (is (:error? (call (rig {}) "ling-1" []))))

(deftest a-host-without-claims-is-an-error
  (is (:isError (cc/handle-claim-cards* nil {:task_ids ["a"] :_caller_id "ling-1"}))))

(deftest a-store-that-cannot-be-read-claims-nothing
  (let [r     (rig {"a" (card "todo")})
        ports (assoc (:ports r) :read-card (fn [_] (throw (ex-info "store down" {}))))]
    (is (re-find #"store down" (:text (call (assoc r :ports ports) "ling-1" ["a"]))))
    (is (zero? @(:writes r)))))

;; ── races ────────────────────────────────────────────────────────────────────

(defn- once-before
  "A :before hook that changes card ID to CARD just before our first OP on it."
  [op id card]
  (let [done (atom false)]
    (fn [store o i _]
      (when (and (= [op id] [o i]) (compare-and-set! done false true))
        (swap! store assoc id card)))))

(deftest a-write-between-our-read-and-our-claim-is-seen
  (testing "another path claims, finishes, or gives the card to our parent; the
            host answers ok for the last two, and the read back still refuses"
    (doseq [[change holder why] [[(card "todo" "other") "other" "held by other"]
                                 [(card "done") nil "the card was moved to done meanwhile"]
                                 [(card "todo" "p") "p" "held by p"]]]
      (let [r   (rig {"a" (card "todo") "b" (card "todo")}
                     {:parents {"x" "p"} :before (once-before :claim "b" change)})
            res (call r "x" ["a" "b"])]
        (is (= [["b" holder why]] (map (juxt :id :holder :why) (:refused res))))
        (is (= {"a" (card "todo") "b" change} @(:store r))
            "a is free again, b is left as the other path wrote it")
        (is (not (contains? res :not_undone)))))))

(deftest a-write-inside-a-take-over-or-an-undo-is-named
  (testing "someone takes the parent's card between the two steps of the
            hand-over: refused with that holder, and no try to give it back"
    (let [tries (atom [])
          take! (once-before :claim "a" (card "todo" "other"))
          r     (rig {"a" (card "todo" "p")}
                     {:parents {"x" "p"}
                      :before  (fn [store op id owner]
                                 (swap! tries conj [op owner])
                                 (take! store op id owner))})
          res   (call r "x" ["a"] {:take_from_parent true})]
      (is (= [["a" "other" "held by other"]] (map (juxt :id :holder :why) (:refused res))))
      (is (= [[:release nil] [:claim "x"]] @tries) "no write after the refused claim")
      (is (= [["a" "other"]] (map (juxt :id :holder) (:not_undone res))) "the parent lost it: said")
      (is (= {"a" (card "todo" "other")} @(:store r)))))
  (testing "the same while an undo gives a card back"
    (let [r   (rig {"a" (card "todo" "p") "b" (card "todo")}
                   {:parents {"x" "p"} :fail-claim? (fn [id _] (= "b" id))
                    :before (fn [store op id owner]
                              (when (= [:claim "a" "p"] [op id owner])
                                (swap! store assoc "a" (card "todo" "other"))))})
          res (call r "x" ["a" "b"] {:take_from_parent true})]
      (is (= [["a" "other"]] (map (juxt :id :holder) (:not_undone res))))
      (is (= #{"a"} (held-by r "other")))))
  (testing "a card we claimed was started before the undo: it stays as it is"
    (let [r   (rig {"a" (card "todo") "b" (card "todo")}
                   {:before (fn [store op id _]
                              (when (= [:claim "b"] [op id])
                                (swap! store assoc-in ["a" :status] "doing")
                                (swap! store assoc "b" (card "todo" "other"))))})
          res (call r "x" ["a" "b"])]
      (is (= [["a" "x"]] (map (juxt :id :holder) (:not_undone res))))
      (is (= "doing" (get-in @(:store r) ["a" :status])))))
  (testing "a card started right at our release was moved back, and that is said"
    (let [r   (rig {"a" (card "todo" "p")}
                   {:parents {"x" "p"} :before (once-before :release "a" (card "doing" "p"))})
          res (call r "x" ["a"] {:take_from_parent true})]
      (is (= ["the card was moved"] (map :why (:refused res))))
      (is (= [{:id "a" :holder "p" :since "now"}] (:restored res))))))

(defn- race
  "Run THUNKS at once; their answers in order."
  [& thunks]
  (let [gate (promise)
        runs (mapv (fn [f] (future @gate (f))) thunks)]
    (deliver gate true)
    (mapv deref runs)))

(deftest racing-callers-never-share-a-card
  (testing "without the process lock: the per-card claim of the store is enough"
    (dotimes [_ 300]
      (let [r     (rig (into {} (map (fn [id] [id (card "todo")])) ["a" "b" "c" "d"]))
            run   (fn [who ids] #(cc/run-batch! (:ports r) {:caller who :parent nil} ids {}))
            [x y] (race (run "ling-x" ["a" "b" "c"]) (run "ling-y" ["b" "c" "d"]))]
        (is (not (and (:ok x) (:ok y))))
        (is (= (if (:ok x) #{"a" "b" "c"} #{}) (held-by r "ling-x")))
        (is (= (if (:ok y) #{"b" "c" "d"} #{}) (held-by r "ling-y")))))))

(deftest racing-siblings-never-both-take-the-parents-card
  (dotimes [_ 300]
    (let [r     (rig {"a" (card "todo" "p") "b" (card "todo" "p")} {:parents {"x" "p" "y" "p"}})
          run   (fn [who] #(call r who ["a" "b"] {:take_from_parent true}))
          [x y] (race (run "x") (run "y"))]
      (is (= 1 (count (filter :ok [x y]))))
      (is (= #{"a" "b"} (held-by r (if (:ok x) "x" "y")))))))

;; ── properties ───────────────────────────────────────────────────────────────

(def ^:private gen-card
  (gen/let [status (gen/frequency [[5 (gen/return "todo")] [1 (gen/elements ["doing" "review" "done"])]])
            holder (gen/frequency [[4 (gen/return nil)] [3 (gen/elements ["me" "parent" "ghost"])]
                                   [1 (gen/return "other")]])]
    (if (or (nil? holder) (= "done" status)) (card status) (card status holder))))

(defspec a-batch-is-all-or-none 300
  (prop/for-all [cards (gen/fmap #(zipmap ["a" "b" "c" "d"] %) (gen/vector gen-card 1 4))
                 bad   (gen/elements [nil "a" "b" "c" "d"])
                 take? gen/boolean]
    (let [r   (rig cards {:parents {"me" "parent"} :dead #{"ghost"}
                          :fail-claim? (fn [id owner] (and (= bad id) (= "me" owner)))})
          ids (sort (keys cards))
          res (call r "me" ids {:take_from_parent take?})
          now @(:store r)]
      (and (= (update-vals cards :status) (update-vals now :status))
           (if (:ok res)
             (and (= ids (:claimed res)) (= (set ids) (held-by r "me")))
             (and (= [] (:claimed res)) (seq (:refused res)) (= (shape cards) (shape now))))))))
