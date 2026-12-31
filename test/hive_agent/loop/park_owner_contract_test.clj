(ns hive-agent.loop.park-owner-contract-test
  "Trifectas from the registered contracts of hive-agent.loop.park-owner, and
   its coverage gate. The owner check decides whether a resumed ling may park
   on an awaiter, so each relation pins the reading a mutant would change:
   a resume suffix is the ONLY way an id descends from another, a lineage
   holds exactly its current id plus every ancestor's, and an awaiter create
   is stamped with the current id only when it names one of the caller's own."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.park-owner :as po]
            [hive-schemas.coverage :refer [deftest-contract-coverage]]
            [hive-schemas.test :refer [deftrifecta-from-schema]]))

(def ^:private resume-re #"(?:-w-[A-Za-z0-9]{1,8}-\d+|-r\d+)+")

(deftrifecta-from-schema resumed-from
  hive-agent.loop.park-owner/resumed-from?
  {:in          [:cat [:enum "a" "lander" :a nil ""]
                 [:enum "a" "a-w-1234abcd-1" "a-r2" "a-r2-w-ab-3" "a-w" "ab" "lander-r1" "lander" nil "a-w-123456789-1"]]
   :out         :boolean
   :rel         (fn [[anc cur] r]
                  (let [a (if (keyword? anc) (name anc) anc)]
                    (= r (boolean (and (not (str/blank? a)) (string? cur)
                                       (str/starts-with? cur a) (> (count cur) (count a))
                                       (re-matches resume-re (subs cur (count a))))))))
   :golden-path "test/golden/loop/park-owner-resumed-from.edn"
   :num-tests   200})

(def ^:private GenRun
  [:map
   [:run/id {:optional true} [:maybe [:enum "run-1" "run-2" "" :run-3]]]
   [:run/meta {:optional true} [:maybe [:map [:agent-id {:optional true} [:maybe [:enum "a" "b" "" :c]]]]]]])

(deftrifecta-from-schema lineage
  hive-agent.loop.park-owner/lineage
  {:in          [:cat [:maybe [:enum "a-w-1234abcd-1" "a" "" :k]] [:maybe [:enum "run-9" "" "run-1"]]
                 [:maybe [:vector {:max 4} GenRun]]]
   :out         po/Lineage
   :rel         (fn [[ling run ancestors] {:keys [ling-id ling-ids run-ids]}]
                  (let [t (fn [v] (let [s (if (keyword? v) (name v) (some-> v str))]
                                    (when-not (str/blank? s) s)))]
                    (and (= ling-id (t ling))
                         (= ling-ids (into (if (t ling) #{(t ling)} #{})
                                           (keep #(t (get-in % [:run/meta :agent-id]))) ancestors))
                         (= run-ids (into (if (t run) #{(t run)} #{})
                                          (keep #(t (:run/id %))) ancestors)))))
   :golden-path "test/golden/loop/park-owner-lineage.edn"
   :num-tests   200})

(def ^:private who (po/lineage "a-w-1234abcd-1" "run-2" [{:run/id "run-1" :run/meta {:agent-id "a"}}]))

(deftrifecta-from-schema owns
  hive-agent.loop.park-owner/owns?
  ;; The generated caller is handed to owns? itself, so the lineage map is
  ;; generated as the value ([:= nil who]), not a keyword standing in for it.
  {:in          [:cat [:or [:= nil who] [:enum "a-w-1234abcd-1" "a" nil]]
                 [:maybe [:map
                          [:ling-id {:optional true} [:maybe [:enum "a" "a-w-1234abcd-1" "a-w" "b" "a-w-1234abcd-1-r3" ""]]]
                          [:run-id {:optional true} [:maybe [:enum "run-1" "run-2" "run-9" ""]]]]]]
   :out         :boolean
   :rel         (fn [[w owner] r]
                  (let [caller w
                        r'     (po/owns? caller owner)
                        cur    (:ling-id (po/as-lineage caller))
                        ol     (not-empty (:ling-id owner))
                        orun   (not-empty (:run-id owner))]
                    (and (= r r')
                         (cond ol   (= r (or (= ol cur) (po/resumed-from? ol cur)))
                               orun (= r (contains? (:run-ids (po/as-lineage caller)) orun))
                               :else (= r (some? cur))))))
   :golden-path "test/golden/loop/park-owner-owns.edn"
   :num-tests   200})

(deftrifecta-from-schema await-create
  hive-agent.loop.park-owner/await-create?
  {:in          [:cat [:maybe [:enum "swarm" "await" "memory"]]
                 [:maybe [:map
                          [:command {:optional true} [:maybe [:enum "await create" "await   create" " create " "create" "await list" ""]]]]]]
   :out         :boolean
   :rel         (fn [[tool args] r]
                  (let [c (some-> (:command args) str/trim not-empty)]
                    (= r (boolean (and c (or (and (= "swarm" tool) (re-matches #"await\s+create" c))
                                             (and (= "await" tool) (= "create" c))))))))
   :golden-path "test/golden/loop/park-owner-await-create.edn"
   :num-tests   200})

(deftrifecta-from-schema stamp-create-args
  hive-agent.loop.park-owner/stamp-create-args
  {:in          [:cat [:map
                       [:command {:optional true} [:= "await create"]]
                       [:ling_id {:optional true} [:enum "a" "a-w-1234abcd-1" "b" "a-r1"]]
                       [:cwd {:optional true} [:enum "/given"]]]
                 [:maybe [:= nil who]]
                 [:maybe [:enum "/w"]]]
   :out         :map
   :rel         (fn [[args w cwd] out]
                  (let [caller w
                        given  (:ling_id args)
                        mine?  (or (nil? given) (#{"a" "a-w-1234abcd-1"} given))]
                    (cond (nil? caller) (= out args)
                          (not mine?)   (= out args)
                          :else (and (= "a-w-1234abcd-1" (:ling_id out))
                                     (= (or (:cwd args) cwd) (:cwd out))
                                     (= (dissoc out :ling_id :cwd) (dissoc args :ling_id :cwd))))))
   :golden-path "test/golden/loop/park-owner-stamp-create-args.edn"
   :num-tests   200})

(deftest as-lineage-passes-a-map-through-and-wraps-an-id
  (is (= who (po/as-lineage who)))
  (is (= {:ling-id "x" :ling-ids #{"x"} :run-ids #{}} (po/as-lineage "x")))
  (is (= {:ling-id nil :ling-ids #{} :run-ids #{}} (po/as-lineage nil))))

(deftest stamp-create-args-rewrites-the-owner-object
  (testing "string-keyed owner: ling id set to the current one, cwd filled"
    (let [out (po/stamp-create-args {"owner" {"kind" "hive-agent-run" "ling_id" "a"}} who "/w")]
      (is (= {:owner {"kind" "hive-agent-run" :ling-id "a-w-1234abcd-1" :cwd "/w"}} out))))
  (testing "an owner naming another ling is left alone"
    (let [args {:owner {:ling-id "zed"}}]
      (is (= args (po/stamp-create-args args who "/w"))))))

(deftest-contract-coverage park-owner-contract-coverage
  {:paths  ["src/hive_agent/loop/park_owner.clj"]
   :exempt {}})
