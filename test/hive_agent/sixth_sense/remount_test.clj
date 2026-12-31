(ns hive-agent.sixth-sense.remount-test
  "The class registry and alias table across a hot reload (remount with
   preserved state). an earlier bug report: the registry lived in a
   defonce atom seeded with the built-ins, so a remount kept the old class
   set and :never-started was never perceived."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.sixth-sense.classes :as classes]))

(deftest overlay-lays-registrations-over-whatever-built-ins-are-loaded
  (let [v1   {:a 1 :b 2}
        v2   {:a 1 :b 2 :c 3}
        regs {:x 9 :b ::classes/removed}]
    (is (= {:a 1 :x 9} (classes/overlay v1 regs)))
    (is (= {:a 1 :c 3 :x 9} (classes/overlay v2 regs))
        "new built-ins appear, the registrations still apply")))

(deftest a-reload-refreshes-built-ins-and-keeps-registrations
  (try
    (classes/register-class! {:sense/class :sense/wave-done
                              :perceives? #(= :wave-done (classes/event-type %))})
    (classes/unregister-class! :sense.error/progress-failed)
    (classes/register-alias! :all-good :completed)
    (require 'hive-agent.sixth-sense.classes :reload)
    (let [reg (classes/registry)]
      (testing "every built-in of the code loaded now is registered"
        (is (= (disj (into (sorted-set) (map :sense/class) classes/builtin-specs))
               (disj (classes/class-set reg) :sense/wave-done)))
        (is (contains? (classes/class-set reg) :sense/never-started))
        (is (contains? (classes/class-set reg) :sense/truncated)))
      (testing "runtime registrations survive the reload"
        (is (contains? reg :sense/wave-done))
        (is (not (contains? reg :sense.error/progress-failed)))
        (is (= :completed (get (classes/aliases) :all-good)))))
    (finally
      (classes/reset-registry!)
      (classes/reset-aliases!)))
  (is (= classes/default-registry (classes/registry)))
  (is (= classes/builtin-aliases (classes/aliases))))

(deftest registration-still-validates
  (is (thrown? clojure.lang.ExceptionInfo (classes/register-class! {:sense/class :sense/bad})))
  (is (= classes/default-registry (classes/registry)))
  (is (thrown? clojure.lang.ExceptionInfo (classes/register-alias! "x" :completed)))
  (is (= classes/builtin-aliases (classes/aliases))))
