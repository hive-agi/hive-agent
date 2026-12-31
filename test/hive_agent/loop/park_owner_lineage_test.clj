(ns hive-agent.loop.park-owner-lineage-test
  "Root-plus-generation successor names:
   hive-agent reads the names hive-mcp's resumer mints, and an awaiter made
   under one name of a ling is still its own under a later one."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.park-owner :as po]
            [hive-agent.sixth-sense.api :as api]))

(deftest root-and-generation
  (is (= {:root "lander" :generation 0} (po/root+generation "lander")))
  (is (= {:root "lander" :generation 3} (po/root+generation "lander-wg3")))
  (is (= {:root "lander" :generation 3} (po/root+generation "lander-wg3a2")))
  (is (= {:root "lander" :generation 2} (po/root+generation "lander-w-1234abcd-1-w-9f9f9f9f-1")))
  (is (= {:root "lander-r3" :generation 0} (po/root+generation "lander-r3")))
  (is (nil? (po/root+generation nil))))

(deftest resumed-from-compares-roots
  (testing "the pitfall: X-w-a-1 and X-w-b-1 are one ling"
    (is (po/resumed-from? "lander-w-aaaaaaaa-1" "lander-w-bbbbbbbb-1")))
  (testing "new-shape names"
    (is (po/resumed-from? "lander" "lander-wg1"))
    (is (po/resumed-from? "lander-wg1" "lander-wg2"))
    (is (po/resumed-from? "lander-wg2" "lander-wg2a2"))
    (is (po/resumed-from? "lander-w-aaaaaaaa-1" "lander-wg3")))
  (testing "the old prefix reading still holds"
    (is (po/resumed-from? "lander" "lander-w-1234abcd-1-r2-w-9f9f9f9f-3")))
  (testing "not a resume"
    (is (not (po/resumed-from? "lander" "lander")))
    (is (not (po/resumed-from? "land" "lander")))
    (is (not (po/resumed-from? "lander-r3" "lander-r4")))
    (is (not (po/resumed-from? "lander-wg3" "lander-wg1")))
    (is (not (po/resumed-from? "other-wg1" "lander-wg1")))
    (is (not (po/resumed-from? nil "lander-wg1")))))

(deftest owns-reads-new-names
  (is (po/owns? "lander-wg2" {:ling-id "lander"}) "a coordinator-free ling owns its pre-park awaiter")
  (is (po/owns? "lander-wg2" {:ling-id "lander-wg1"}))
  (is (not (po/owns? "lander-wg1" {:ling-id "lander-wg2"}))))

(deftest successor-of-reads-new-names
  (is (api/successor-of? "lander" "lander-wg1"))
  (is (api/successor-of? "lander" "lander-wg1a2"))
  (is (api/successor-of? "lander" "lander-w-1234abcd-1"))
  (is (not (api/successor-of? "land" "lander-wg1"))))
