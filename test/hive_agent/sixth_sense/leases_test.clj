(ns hive-agent.sixth-sense.leases-test
  "`ss leases` shows a caller its own lineage, and `ss grant` extends a ling
   for an ancestor only, reporting what the lease really gained."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [hive-agent.loop.budget :as budget]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.tools.caller :as caller]
            [hive-agent.loop.time-budget :as tb]))

(def ^:private now 1000000)

(defn- entry [parent & [extra]]
  {:budget*    (atom (merge (budget/mark-used (budget/initial {:max-turns 40}) 10) {:clock-fn (constantly now)} extra))
   :parent-id  parent
   :project-id "p"})

(defn- clock [minutes] {:time (tb/lease now (* 60000 minutes))})

(defn- rig
  "An `ss` port over a fake ledger of real budgets, recording every request on
   its way to `request!` (default: the budget's own)."
  ([] (rig budget/request!))
  ([request!]
   (let [live     {"lead"     (entry "coordinator:ab12cd34")
                   "peer"     (entry "coordinator:ab12cd34")
                   "kid"      (entry "lead" (clock 5))
                   "grandkid" (entry "kid")
                   "heir"     (entry "ended")
                   "stranger" (entry "coordinator:99999999")}
         requests (atom [])
         notices  (atom [])]
     {:live     live
      :requests requests
      :notices  notices
      :port     {:leases {:entries  (constantly live)
                          ;; `ended` holds no lease any more; the registry still knows it
                          :parents  (constantly {"ended" "coordinator:ab12cd34"})
                          :now-ms   (constantly now)
                          :notify!  (fn [m] (swap! notices conj m) true)
                          :request! (fn [b r] (swap! requests conj r) (request! b r))}}})))

(defn- ss [{:keys [port]} verb caller params]
  (let [r (tool/handle-ss port (cond-> (assoc params :command (str "ss " verb))
                                 caller (assoc :_caller_id caller)))]
    (assoc (json/read-str (:text r) :key-fn keyword) ::error? (boolean (:isError r)))))

(defn- relations [rig caller]
  (into {} (map (juxt :agent :relation)) (:leases (ss rig "leases" caller {}))))

(deftest leases-shows-the-callers-lineage
  (let [r (rig)]
    (testing "a coordinator reads every ling under it, through one whose run ended"
      (is (= {"lead" "child" "peer" "child" "kid" "descendant" "grandkid" "descendant"
              "heir" "descendant"}
             (relations r "coordinator:ab12cd34"))))
    (testing "a project suffix on the caller's id names the same coordinator"
      (is (= (relations r "coordinator:ab12cd34") (relations r "coordinator:ab12cd34-hive"))))
    (testing "a ling reads itself, its lings, and who it could borrow from"
      (is (= {"lead" "self" "peer" "sibling" "kid" "child" "grandkid" "descendant"}
             (relations r "lead")))
      (is (= {"kid" "self" "lead" "parent" "grandkid" "child"} (relations r "kid"))))
    (testing "nobody else's"
      (is (= {} (relations r "coordinator:00000000"))))
    (testing "a transport that names no caller reads all, as the other readers do"
      (is (= 6 (count (relations r nil)))))))

(deftest a-lease-row-on-the-wire
  (let [row (first (filter #(= "kid" (:agent %)) (:leases (ss (rig) "leases" "lead" {}))))]
    (is (= {:agent "kid" :parent "lead" :project "p" :relation "child" :used 10 :granted 40
            :remaining 30 :hard-cap 160 :spare 20 :minutes-left 5.0}
           row))))

(deftest a-lease-row-shows-context-use-when-the-loop-reports-it
  (doseq [[share expected] [[0.859 85] [nil "unknown"]]]
    (let [r (assoc-in (rig) [:live "kid" :context] (constantly {:share share}))
          port (assoc-in r [:port :leases :entries] (constantly (:live r)))
          row (first (filter #(= "kid" (:agent %)) (:leases (ss port "leases" "lead" {}))))]
      (is (= expected (:context-used-pct row)))
      (is (= 5.0 (:minutes-left row))))))

(deftest a-grant-past-the-ceiling-is-reported-at-its-real-size
  (let [r (assoc-in (rig) [:live "kid"]
                    (entry "lead" {:time (tb/lease now (* 5 60000) (+ (* 15 60000) tb/hard-grace-ms))}))
        r (assoc-in r [:port :leases :entries] (constantly (:live r)))
        a (ss r "grant" "lead" {:to "kid" :minutes 60})]
    (is (= {:turns 0 :minutes 10.0} (:added a)))
    (is (str/includes? (:text (first @(:notices r))) "10.0 minutes"))))

(deftest an-ancestor-extends-a-ling
  (let [{:keys [requests] :as r} (rig)
        a (ss r "grant" "coordinator:ab12cd34" {:to "kid" :turns "20" :minutes 3 :message "good progress"})]
    (is (= {:ok true :to "kid" :asked {:turns 20 :minutes 3} :added {:turns 20 :minutes 3.0}
            :used 10 :granted 60 :remaining 50 :hard-cap 160 :told true ::error? false}
           a))
    (is (= [{:source :external :turns 20 :minutes 3 :grow? true :reason "good progress"}] @requests)
        "one request")))

(deftest the-ling-is-told-what-it-was-given
  (let [{:keys [notices] :as r} (rig)]
    (ss r "grant" "coordinator:ab12cd34" {:to "kid" :turns 20 :minutes 3 :message "good progress"})
    (is (= [{:to "kid" :from "coordinator:ab12cd34"
             :text (str "Your supervisor coordinator:ab12cd34 extended your lease by 20 turns and "
                        "3.0 minutes: good progress. You now have 50 turns left of 60.")}]
           @notices))
    (testing "without a reason none is made up"
      (ss r "grant" "lead" {:to "grandkid" :turns 5})
      (is (= "Your supervisor lead extended your lease by 5 turns. You now have 35 turns left of 45."
             (:text (peek @notices))))))
  (testing "a grant that added nothing says nothing"
    (let [{:keys [notices] :as r} (rig)]
      (swap! (get-in r [:live "kid" :budget*]) assoc :granted 800 :hard-cap 800)
      (is (not (contains? (ss r "grant" "lead" {:to "kid" :turns 5}) :told)))
      (is (= [] @notices))))
  (testing "a notice that fails costs the notice, not the grant"
    (let [r (assoc-in (rig) [:port :leases :notify!] (fn [_] (throw (Exception. "no inbox"))))]
      (is (= [true false 45] ((juxt :ok :told :granted) (ss r "grant" "lead" {:to "kid" :turns 5})))))))

(deftest minutes-alone-ask-for-no-turns
  (let [{:keys [requests] :as r} (rig)
        a (ss r "grant" "lead" {:to "kid" :minutes 3})]
    (is (true? (:ok a)))
    (is (= {:turns 0 :minutes 3.0} (:added a)))
    (is (= [{:source :external :turns 0 :minutes 3 :grow? true :reason "granted by lead"}] @requests))))

(deftest a-part-that-did-not-land-is-an-error
  (testing "a budget that ignores minutes"
    (let [a (ss (rig (fn [b r] (budget/request! b (dissoc r :minutes))))
                "grant" "lead" {:to "kid" :turns 5 :minutes 3})]
      (is (= [false true {:turns 5 :minutes 0.0}] ((juxt :ok ::error? :added) a)))
      (is (str/includes? (:error a) "no minutes were added"))
      (is (str/includes? (:error a) "Already applied, do not send again: 5 turns"))))
  (testing "a lease at its ceiling"
    (let [r (rig)]
      (swap! (get-in r [:live "kid" :budget*]) assoc :granted 800 :hard-cap 800)
      (let [a (ss r "grant" "lead" {:to "kid" :turns 5})]
        (is (false? (:ok a)))
        (is (str/includes? (:error a) "no turns were added")))))
  (testing "turns and minutes for a run without a clock"
    (let [a (ss (rig) "grant" "lead" {:to "grandkid" :turns 5 :minutes 3})]
      (is (false? (:ok a)))
      (is (str/includes? (:error a) "the run has no clock")))))

(deftest a-refused-grant-touches-no-lease
  (let [{:keys [requests] :as r} (rig)]
    (are [who params words] (let [a (ss r "grant" who params)]
                              (and (false? (:ok a)) (::error? a) (str/includes? (:error a) words)))
      "peer"                 {:to "kid" :turns 5}              "only an ancestor"
      "kid"                  {:to "kid" :turns 5}              "only an ancestor"
      "kid"                  {:to "lead" :turns 5}             "only an ancestor"
      "coordinator:99999999" {:to "kid" :turns 5}              "only an ancestor"
      nil                    {:to "kid" :turns 5}              "names no caller"
      "lead"                 {:to "ghost" :turns 5}            "no live turn lease"
      "lead"                 {:turns 5}                        "needs `to`"
      "lead"                 {:to "kid"}                       "`turns` or `minutes`"
      "lead"                 {:to "kid" :turns 0}              "whole numbers"
      "lead"                 {:to "kid" :turns "lots"}         "whole numbers"
      "lead"                 {:to "kid" :minutes 1.5}          "whole numbers"
      "lead"                 {:to "grandkid" :minutes 3}       "without a clock")
    (is (= [] @requests))))

(deftest a-ling-cannot-claim-to-be-its-supervisor
  (let [r (rig)]
    (binding [caller/*ling-id* "kid"]
      (is (str/includes? (:error (ss r "grant" "lead" {:to "kid" :turns 5}))
                         "only an ancestor")))))

(deftest a-supervisors-grant-grows-the-hard-cap-up-to-the-ceiling
  (let [r (rig)
        a (ss r "grant" "lead" {:to "kid" :turns 200 :message "why"})
        b @(get-in r [:live "kid" :budget*])]
    (is (= [true 240 240] ((juxt :ok :granted :hard-cap) a)))
    (is (= [[:external "why" 200]] (map (juxt :source :reason :granted) (:extensions b))))
    (testing "what the ceiling cuts off is not claimed"
      (is (= {:turns 560 :minutes 0.0} (:added (ss r "grant" "lead" {:to "kid" :turns 9000})))))))
