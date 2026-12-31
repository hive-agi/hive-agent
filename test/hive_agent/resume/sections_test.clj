(ns hive-agent.resume.sections-test
  "Section spec, contract version 2: what registration refuses."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.resume.sections :as sections]))

(use-fixtures :each (fn [t] (sections/clear!) (t) (sections/clear!)))

(defn- refusal
  "The ex-message of registering SPEC, or nil when it registered."
  [spec]
  (try (sections/register-section! spec) nil
       (catch clojure.lang.ExceptionInfo e (ex-message e))))

(def ^:private good
  {:id :swarm :order 10 :timeout-ms 3000
   :provides {:running {:schema [:sequential [:map [:agent :string]]]
                        :cap {:rows 7 :row-chars 110} :rest-call "swarm ss pulse"}
              :ended   {:drop-rank 2}}
   :read (fn [_] {:running [] :ended []})})

(deftest a-spec-with-two-provided-keys-registers
  (is (= :swarm (sections/register-section! good)))
  (is (= [:swarm] (map :id (sections/sections)))))

(deftest the-old-shape-is-refused-naming-provides
  (let [msg (refusal {:id :x :read (fn [_] 1) :timeout-ms 10 :order 1})]
    (is (string? msg))
    (is (str/includes? msg ":provides"))
    (is (empty? (sections/sections)) "nothing registered")))

(deftest reserved-keys-are-refused
  (doseq [k sections/reserved-keys]
    (testing (str k " as an id")
      (is (some? (refusal (assoc good :id k))))
      (is (empty? (sections/sections))))
    (testing (str k " as a provided key")
      (is (str/includes? (str (refusal (assoc good :provides {k {}}))) "reserved"))
      (is (empty? (sections/sections))))))

(deftest header-keys-need-header?
  (doseq [k [:receptor :sense-log]]
    (is (str/includes? (str (refusal (assoc good :provides {k {}}))) ":header? true"))
    (is (empty? (sections/sections))))
  (is (= :hdr (sections/register-section!
               {:id :hdr :header? true :provides {:receptor {} :sense-log {}}
                :read (fn [_] {})}))))

(deftest a-key-provided-twice-is-refused
  (sections/register-section! good)
  (let [msg (refusal {:id :other :provides {:ended {}} :read (fn [_] {})})]
    (is (str/includes? (str msg) "already provided"))
    (is (str/includes? (str msg) ":swarm")))
  (is (= [:swarm] (map :id (sections/sections))))
  (testing "re-registering the same id with the same keys replaces it"
    (sections/register-section! (assoc good :order 3))
    (is (= 3 (:order (first (sections/sections)))))))

(deftest specs-that-do-not-fit-the-schema-are-refused
  (doseq [bad [{:id "bad"}
               (dissoc good :read)
               (assoc good :provides {})
               (assoc good :timeout-ms 12001)
               (assoc good :timeout-ms 0)
               (assoc good :unknown 1)
               (assoc-in good [:provides :running :cap :rows] 201)
               (assoc-in good [:provides :running :bogus] 1)
               (assoc-in good [:provides :running :schema] [:no-such-schema-type])]]
    (is (some? (refusal bad)) (pr-str (dissoc bad :read)))
    (is (empty? (sections/sections)))))

(deftest registry-is-idempotent-by-id
  (sections/register-section! {:id :x :provides {:x {}} :read (fn [_] {:x 1})})
  (sections/register-section! {:id :x :provides {:x {}} :read (fn [_] {:x 2}) :timeout-ms 10})
  (sections/register-section! {:id :a :provides {:a {}} :read (fn [_] {:a 3}) :order 1})
  (is (= [:a :x] (map :id (sections/sections))))
  (is (= 10 (:timeout-ms (last (sections/sections)))))
  (is (thrown? clojure.lang.ExceptionInfo (sections/register-section! {:id "bad"})))
  (sections/unregister-section! :x)
  (is (= [:a] (map :id (sections/sections)))))

(deftest clear-empties-the-registry
  (sections/register-section! good)
  (sections/clear!)
  (is (empty? (sections/sections))))
