(ns hive-agent.sixth-sense.listen-test
  "The push seam: listeners run after a sense is stored, so a drain made
   from inside one already sees it; chatter wakes nobody; a throwing
   listener does not stop the others or lose the sense."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-agent.sixth-sense.api :as api]
            [hive-agent.sixth-sense.state :as state]))

(use-fixtures :each
  (fn [t]
    (doseq [k (state/listeners)] (state/unlisten! k))
    (try (t) (finally (doseq [k (state/listeners)] (state/unlisten! k))))))

(defn- shout [event-type msg]
  {:agent-id "ling-1" :event-type event-type :message msg :project-id "p"})

(deftest listener-wakes-after-store
  (let [s     (state/->sensorium {:clock (constantly 1)})
        port  (api/sense-port s)
        seen  (atom [])]
    (state/listen! ::drainer
                   (fn [sense]
                     (swap! seen conj [(:sense/class sense)
                                       (mapv :sense/id (:senses ((:drain! port) {:consumer "dirge"
                                                          :cursor 0})))])))
    (let [sense (state/sense! s (shout :blocked "need a decision"))]
      (is (some? sense))
      (is (= [[:sense/blocked [(:sense/id sense)]]] @seen)
          "the listener's own drain already holds the new sense"))
    (testing "progress chatter is not a sense and wakes nobody"
      (is (nil? (state/sense! s (shout :progress "50%"))))
      (is (= 1 (count @seen))))))

(deftest throwing-listener-is-isolated
  (let [s    (state/->sensorium {:clock (constantly 1)})
        hits (atom 0)]
    (state/listen! ::boom (fn [_] (throw (ex-info "boom" {}))))
    (state/listen! ::count (fn [_] (swap! hits inc)))
    (is (some? (state/sense! s (shout :error "crashed"))))
    (is (= 1 @hits))
    (is (= 1 (count (:senses (state/drain s nil)))) "the sense is stored regardless")))

(deftest listen-replaces-and-unlisten-removes
  (let [s   (state/->sensorium {:clock (constantly 1)})
        log (atom [])]
    (api/listen! ::k (fn [_] (swap! log conj :first)))
    (api/listen! ::k (fn [_] (swap! log conj :second)))
    (state/sense! s (shout :blocked "x"))
    (is (= [:second] @log))
    (api/unlisten! ::k)
    (state/sense! s (shout :blocked "y"))
    (is (= [:second] @log))
    (is (not (contains? (state/listeners) ::k)))))
