(ns hive-agent.sixth-sense.log-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.sixth-sense.log :as slog]))

(defn- sense [i cls]
  {:sense/id (str "s" i) :sense/class cls :sense/agent "a" :sense/project "p"
   :sense/parent "c" :sense/text (str i) :sense/at i})

(deftest append-and-cursor
  (let [l (reduce slog/append (slog/empty-log "e" 3) (map #(sense % :sense/blocked) (range 1 6)))]
    (is (= 5 (slog/cursor l)))
    (is (= ["s3" "s4" "s5"] (map (comp :sense/id second) (:entries l))) "bounded")
    (testing "drain from nil gets the retained senses and reports the gap"
      (let [r (slog/since l nil {})]
        (is (= ["s3" "s4" "s5"] (map :sense/id (:senses r))))
        (is (= 5 (:cursor r)))
        (is (:dropped? r))))
    (testing "drain after a cursor"
      (is (= ["s5"] (map :sense/id (:senses (slog/since l 4 {})))))
      (is (= {:senses [] :cursor 5 :epoch "e" :dropped? false :from 5 :hidden 0 :orphans 0}
             (slog/since l 5 {}))))
    (testing "what a receptor filters out is counted from where the read started"
      (is (= {:senses [] :cursor 5 :from 3 :hidden 2}
             (select-keys (slog/since l 3 {:receptor/classes #{:sense/ask}}) [:senses :cursor :from :hidden])))
      (is (= {:cursor 4 :hidden 0}
             (select-keys (slog/since l 3 {} 1) [:cursor :hidden]))
          "a limit cut hides nothing: the rest stays pending"))))

(deftest epoch-is-the-creators-and-survives-every-operation
  (let [l (reduce slog/append (slog/empty-log "epoch-1" 2) (map #(sense % :sense/ask) (range 1 5)))]
    (is (= "epoch-1" (slog/epoch l)) "append and trimming keep it")
    (is (= "epoch-1" (:epoch (slog/since l nil {}))))
    (is (= "epoch-1" (:epoch (slog/since l 3 {} 1))))
    (is (= (slog/empty-log "x") (slog/empty-log "x")) "pure: same input, same log")))

(deftest duplicate-ids-are-not-logged-twice
  (let [l (-> (slog/empty-log "e") (slog/append (sense 1 :sense/ask)) (slog/append (sense 1 :sense/ask)))]
    (is (= 1 (slog/cursor l)))))

(deftest receptor-filters-and-cursor-still-advances
  (let [l (reduce slog/append (slog/empty-log "e")
                  [(sense 1 :sense/blocked) (sense 2 :sense/ask) (sense 3 :sense/completed)])
        r (slog/since l 0 {:receptor/classes #{:sense/ask}})]
    (is (= ["s2"] (map :sense/id (:senses r))))
    (is (= 3 (:cursor r)))
    (is (= [] (:senses (slog/since l 0 {:receptor/classes #{:sense/error}}))))
    (is (= 3 (:cursor (slog/since l 0 {:receptor/classes #{:sense/error}}))))))

(deftest an-answered-ask-is-not-handed-over
  (let [ask  (fn [i detail] (assoc (sense i :sense/ask) :sense/detail detail))
        l    (reduce slog/append (slog/empty-log "e")
                     [(ask 1 {:ask-id "a1" :answered true})
                      (ask 2 {:ask-id "a2"})
                      (ask 3 {:answered true})])
        r    (slog/since l 0 {})]
    (is (= ["s2" "s3"] (map :sense/id (:senses r)))
        "the open ask, and a question that was only shouted")
    (is (= {:cursor 3 :hidden 1} (select-keys r [:cursor :hidden])))
    (is (= ["s1" "s2" "s3"] (map :sense/id (slog/recent l {} 9))) "recent keeps the history")))

(deftest limit-resumes-after-last-returned
  (let [l (reduce slog/append (slog/empty-log "e") (map #(sense % :sense/blocked) (range 1 5)))
        r (slog/since l 0 {} 2)]
    (is (= ["s1" "s2"] (map :sense/id (:senses r))))
    (is (= 2 (:cursor r)))
    (is (= ["s3" "s4"] (map :sense/id (:senses (slog/since l (:cursor r) {} 2)))))))

(deftest recent-newest-last
  (let [l (reduce slog/append (slog/empty-log "e") (map #(sense % :sense/blocked) (range 1 5)))]
    (is (= ["s3" "s4"] (map :sense/id (slog/recent l {} 2))))))
