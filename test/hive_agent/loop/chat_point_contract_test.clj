(ns hive-agent.loop.chat-point-contract-test
  "Trifectas from the registered contracts of hive-agent.loop.chat-point, and
   its coverage gate. A cut that lands on a dangling tool call is a request
   the provider rejects, so the prefix relations are the load-bearing ones."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.chat-point :as cp]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private GenMessage
  "user / assistant (maybe calling a tool) / tool answers, ids from a small pool."
  [:or
   [:map [:role [:= "user"]] [:content [:enum "hi" "go on"]]]
   [:map [:role [:= "assistant"]] [:content [:enum "ok" ""]]]
   [:map [:role [:= "assistant"]] [:content [:= ""]]
    [:tool_calls [:vector {:min 1 :max 2} [:map [:id [:enum "a" "b" "c"]]]]]]
   [:map [:role [:enum "tool" :tool]] [:tool_call_id [:enum "a" "b" "c"]] [:content [:= "r"]]]])

(def ^:private GenMessages [:vector {:max 8} GenMessage])

(def ^:private GenEntries
  [:and {:gen/schema [:tuple [:int {:min 0 :max 5}] [:int {:min 0 :max 3}] GenMessages]
         :gen/fmap   (fn [[s t ms]] (cp/stamp s t ms))}
   [:vector cp/Entry]])

(defn- answered-prefix?
  "Every tool-calling assistant message in `ms` is followed by tool messages
   answering each of its call ids."
  [ms]
  (let [ms (vec ms)]
    (every? (fn [i]
              (let [ids (set (keep :id (:tool_calls (ms i))))
                    got (->> (subvec ms (inc i))
                             (take-while #(= "tool" (name (:role %))))
                             (keep :tool_call_id) set)]
                (every? got ids)))
            (filter #(seq (:tool_calls (ms %))) (range (count ms))))))

(deftrifecta-from-schema consistent-prefix-length
  hive-agent.loop.chat-point/consistent-prefix-length
  {:in          GenMessages
   :out         [:int {:min 0}]
   :rel         (fn [ms n]
                  (and (<= n (count ms))
                       (answered-prefix? (take n ms))
                       ;; maximal: it ends only before an unanswered call
                       (or (= n (count ms)) (seq (:tool_calls (nth ms n))))))
   :golden-path "test/golden/loop/chat-point-consistent-prefix-length.edn"
   :num-tests   300})

(deftrifecta-from-schema stamp
  hive-agent.loop.chat-point/stamp
  {:in          [:cat [:int {:min 0 :max 50}] [:int {:min 0 :max 9}] GenMessages]
   :out         [:vector cp/Entry]
   :rel         (fn [[s t ms] es]
                  (and (= (map :message es) ms)
                       (= (map :seq es) (range s (+ s (count ms))))
                       (every? #(= t (:turn %)) es)))
   :golden-path "test/golden/loop/chat-point-stamp.edn"
   :num-tests   200})

(deftrifecta-from-schema cut
  hive-agent.loop.chat-point/cut
  {:in          [:cat GenEntries [:maybe [:map [:seq {:optional true} [:int {:min 0 :max 12}]]
                                      [:turn {:optional true} [:int {:min 0 :max 3}]]]]]
   :out         [:vector cp/Entry]
   :rel         (fn [[es at] out]
                  (= out (vec (cond (:seq at)  (filter #(<= (:seq %) (:seq at)) es)
                                    (:turn at) (filter #(<= (:turn %) (:turn at)) es)
                                    :else      es))))
   :golden-path "test/golden/loop/chat-point-cut.edn"
   :num-tests   200})

(deftrifecta-from-schema prunable-run-ids
  hive-agent.loop.chat-point/prunable-run-ids
  {:in          [:cat [:vector {:max 5}
                       [:map [:run/id [:enum "r0" "r1" "r2" "r3" "r4"]]
                        [:run/parent {:optional true}
                         [:map [:run-id [:enum "r0" "r1" "r2"]] [:seq [:= 0]] [:turn [:= 0]]]]]]
                 [:map-of [:enum "r0" "r1" "r2" "r3" "r4"] [:int {:min 0 :max 10}]]
                 [:int {:min 0 :max 10}]]
   :out         [:set :string]
   :rel         (fn [[runs active cutoff] pruned]
                  (let [by-id (into {} (map (juxt :run/id identity)) runs)]
                    (and (every? by-id pruned)
                         ;; nothing fresh is pruned, nor any ancestor of a kept run
                         (every? (fn [id] (or (contains? pruned id)
                                              (let [p (get-in by-id [id :run/parent :run-id])]
                                                (or (nil? p) (not (contains? by-id p))
                                                    (not (contains? pruned p))))))
                                 (keys by-id))
                         (every? #(< (get active % cutoff) cutoff) pruned))))
   :golden-path "test/golden/loop/chat-point-prunable-run-ids.edn"
   :num-tests   200})

(deftrifecta-from-schema replay-script
  hive-agent.loop.chat-point/replay-script
  {:in          GenMessages
   :out         [:map [:responses [:vector :map]] [:tool-batches [:vector [:vector cp/Message]]]]
   :rel         (fn [ms {:keys [responses tool-batches]}]
                  (and (= (count responses) (count (filter #(= "assistant" (name (:role %))) ms)))
                       (= (count tool-batches) (count (filter :tool_calls responses)))))
   :golden-path "test/golden/loop/chat-point-replay-script.edn"
   :num-tests   200})

(deftest store-lineage-branch-and-seed
  (let [s  (cp/memory-store)
        ms [{:role "user" :content "hi"}
            {:role "assistant" :content "" :tool_calls [{:id "a"}]}
            {:role "tool" :tool_call_id "a" :content "r"}
            {:role "assistant" :content "done"}]]
    (cp/put-run! s {:run/id "p" :run/meta {:agent-id "ag" :created 1}})
    (is (nil? (cp/tip-summary s "p")))
    (let [rec (cp/recorder s "p" {})]
      (is (nil? (rec (subvec ms 0 2) 0)))
      (is (nil? (rec ms 1))))
    (testing "tip, summaries, and a branch at a dangling tool call trims to a prefix"
      (is (= {:run-id "p" :seq 3 :turn 1} (cp/tip s "p")))
      (is (= {:seq 3 :turn 1 :ended? true} (cp/tip-summary s "p")))
      (is (= {:run-id "p" :seq 0 :turn 0} (cp/resolve-point s "p" {:seq 1})))
      (is (= [(first ms)] (cp/history s "p" {:seq 1})))
      (is (= "ag" (:agent-id (first (cp/run-summaries s))))))
    (testing "a child resumes from the tip and its lineage shares the prefix"
      (let [sd (cp/seed s {:run-id "p" :turns 10 :reason "lease"})]
        (is (= 4 (:next-seq sd)))
        (is (re-find #"\[RESUMED\].*\(lease\).*10 turns" (:content (peek (:history sd)))))
        (cp/put-run! s {:run/id "c" :run/parent (:parent sd)})
        (cp/append-messages! s "c" (cp/stamp (:next-seq sd) (:turn sd) (:pending sd)))
        (is (= 5 (count (cp/lineage s "c"))))
        (is (= ["c" "p"] (mapv :run/id (cp/ancestry s "c"))))
        (is (= [] (cp/ancestry s "missing")))))
    (testing "a branch with a prompt carries no notice"
      (is (= [{:role "user" :content "why?"}]
             (:pending (cp/seed s {:run-id "p" :at {:turn 0} :prompt "why?"})))))
    (testing "unknown runs throw, replay answers batch by batch"
      (is (thrown? clojure.lang.ExceptionInfo (cp/lineage s "nope")))
      (is (thrown? clojure.lang.ExceptionInfo (cp/resolve-point (doto (cp/memory-store) (cp/put-run! {:run/id "e"})) "e" nil)))
      (let [ex (cp/replay-tool-executor (:tool-batches (cp/replay-script ms)))]
        (is (= [(nth ms 2)] (ex [:call])))
        (is (= [] (ex [:call])))))
    (testing "small pure fns"
      (is (string? (cp/new-run-id)))
      (is (nil? (cp/point "p" [])))
      (is (= {:role "user" :content "3"} (cp/user-message 3)))
      (is (false? (cp/ended-message? {:role "assistant" :tool_calls [{:id "a"}]})))
      (is (= 3 (count (cp/consistent-prefix (cp/stamp 0 0 (subvec ms 0 3))))))
      (is (= 1 (count (cp/consistent-prefix (cp/stamp 0 0 (subvec ms 0 2)))))))))

(deftest default-store-install
  (let [prev (cp/default-store)
        s    (cp/memory-store)]
    (try
      (cp/set-default-store! s)
      (is (identical? s (cp/default-store)))
      (cp/set-default-store! nil)
      (is (satisfies? cp/IChatPointStore (cp/default-store)))
      (finally (cp/set-default-store! prev)))))

(deftest-contract-coverage chat-point-contract-coverage
  {:paths  ["src/hive_agent/loop/chat_point.cljc"]
   :exempt {}})
