(ns hive-agent.sixth-sense.store-test
  "Senses and consumer cursors survive a coordinator restart: the pure
   snapshot/restore, a recording ISenseStore port, and the EDN file adapter."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.state :as state]
            [hive-agent.sixth-sense.store :as sstore]))

(defrecord RecordingStore [saved* calls*]
  sstore/ISenseStore
  (load-snapshot [_] (swap! calls* conj :load) @saved*)
  (save-snapshot! [_ snap] (swap! calls* conj :save) (reset! saved* snap) nil))

(defn- recording-store
  ([] (recording-store nil))
  ([snap] (->RecordingStore (atom snap) (atom []))))

(defn- shout [i et]
  {:agent-id (str "l" i) :event-type et :message (str "m" i) :shout-id (str "x" i)})

(defn- texts [b] (mapv :sense/text (:senses b)))

(deftest restore-is-pure-and-fits-capacity
  (let [l (reduce slog/append (slog/empty-log "e" 8)
                  (for [i (range 1 6)] {:sense/id (str i) :sense/text (str i)}))]
    (is (nil? (sstore/restore nil 8)))
    (is (nil? (sstore/restore {:log "garbage"} 8)))
    (let [{rl :log cs :cursors} (sstore/restore (sstore/snapshot l {"c" 3}) 2)]
      (is (= ["4" "5"] (mapv (comp :sense/text second) (:entries rl))) "newest kept")
      (is (= 6 (:next rl)) "sequence numbers continue")
      (is (= {"c" 3} cs)))
    (is (= {} (:cursors (sstore/restore {:log l :cursors {:bad -1}} 8))))))

(deftest senses-and-cursors-survive-a-restart
  (let [store (recording-store)
        s1    (state/->sensorium {:clock (constantly 0)})]
    (is (= 0 (state/attach-store! s1 store)))
    (state/sense! s1 (shout 1 :completed))
    (state/sense! s1 (shout 2 :blocked))
    (state/sense! s1 (shout 3 :progress))
    (is (= ["m1" "m2"] (texts (state/drain-for! s1 "coord" 0 nil nil))))
    (state/sense! s1 (shout 4 :failed))
    (testing "every sense and every advancing drain is saved; an empty drain is not"
      (let [n (count (filter #{:save} @(:calls* store)))]
        (state/drain-for! s1 "other" nil nil 0)
        (is (<= 4 n))))
    (testing "a new sensorium over the same store is the coordinator after a restart"
      (let [s2 (state/->sensorium {:clock (constantly 0)})]
        (state/sense! s2 (shout 5 :completed))
        (is (= 3 (state/attach-store! s2 store)))
        (is (= ["m1" "m2" "m4" "m5"] (mapv :sense/text (state/recent s2 nil 20)))
            "recent sees the history heard before the restart")
        (is (= ["m4" "m5"] (texts (state/drain-for! s2 "coord" nil nil nil)))
            "drain resumes after the consumer's persisted cursor")
        (is (= [] (texts (state/drain-for! s2 "coord" nil nil nil))))
        (is (= 4 (count (:senses (state/drain-for! s2 "fresh" 0 nil nil)))))))))

(deftest a-cursor-past-a-reset-log-rereads-rather-than-skips
  (let [l (reduce slog/append (slog/empty-log "e") (for [i (range 1 3)] {:sense/id (str i)}))
        {c :cursors b :batch} (slog/claim {"coord" 40} "coord" l nil nil nil)]
    (is (= ["1" "2"] (mapv :sense/id (:senses b))))
    (is (= 2 (get c "coord")))))

(deftest edn-file-store-round-trips-atomically
  (let [dir  (.toFile (java.nio.file.Files/createTempDirectory "ss-store" (make-array java.nio.file.attribute.FileAttribute 0)))
        path (str dir "/nested/sixth-sense.edn")
        st   (sstore/edn-file-store path)
        s1   (state/->sensorium {:clock (constantly 0)})]
    (is (nil? (sstore/load-snapshot st)) "no file yet")
    (state/attach-store! s1 st)
    (state/sense! s1 (shout 1 :error))
    (state/drain-for! s1 "coord" 0 nil nil)
    (let [s2 (state/->sensorium {})]
      (is (= 1 (state/attach-store! s2 st)))
      (is (= {"coord" 1} (state/consumer-cursors s2)))
      (is (= [] (texts (state/drain-for! s2 "coord" nil nil nil)))))
    (is (empty? (filter #(re-find #"\.tmp$" (.getName ^java.io.File %))
                        (file-seq dir))) "no temp file left behind")
    (spit path "{:log")
    (is (nil? (sstore/load-snapshot st)) "an unreadable file starts empty")))

(deftest the-epoch-survives-a-restart-through-the-snapshot
  (let [store (recording-store)
        s1    (state/->sensorium {:clock (constantly 0) :epoch "E1"})]
    (state/attach-store! s1 store)
    (state/sense! s1 (shout 1 :completed))
    (is (= "E1" (:epoch (state/drain-for! s1 "coord" 0 nil nil))) "drain-for! carries the epoch")
    (let [s2 (state/->sensorium {:clock (constantly 0) :epoch "E2"})]
      (state/attach-store! s2 store)
      (is (= "E1" (state/epoch s2)) "restored, so the persisted cursors stay meaningful"))))

(deftest restore-validates-the-epoch
  (let [l (slog/empty-log "e" 4)]
    (is (= "e" (:epoch (:log (sstore/restore (sstore/snapshot l {}) 4)))))
    (is (not (contains? (:log (sstore/restore (sstore/snapshot (assoc l :epoch 42) {}) 4)) :epoch)))
    (is (not (contains? (:log (sstore/restore (sstore/snapshot (assoc l :epoch " ") {}) 4)) :epoch)))
    (testing "a snapshot without an epoch keeps the sensorium's own"
      (let [s (state/->sensorium {:epoch "mine"})]
        (state/attach-store! s (recording-store (sstore/snapshot (dissoc l :epoch) {})))
        (is (= "mine" (state/epoch s)))))))

(deftest a-sense-keeps-its-seq-across-snapshot-rotation
  (let [dir  (.toFile (java.nio.file.Files/createTempDirectory "ss-seq" (make-array java.nio.file.attribute.FileAttribute 0)))
        path (str dir "/sixth-sense.edn")
        st   (sstore/edn-file-store path)
        s1   (state/->sensorium {:clock (constantly 0) :epoch "E1" :capacity 3})
        seqs (fn [s] (mapv (juxt :sense/text :sense/seq) (state/recent s nil 20)))]
    (state/attach-store! s1 st)
    (doseq [i (range 1 5)] (state/sense! s1 (shout i :completed)))
    (testing "the seq is the log's monotonic sequence number, stamped on append"
      (is (= [["m2" 2] ["m3" 3] ["m4" 4]] (seqs s1)) "capacity 3 rotated m1 out; seqs did not shift"))
    (testing "the persisted snapshot file carries the seq and the epoch a reader dedupes on"
      (let [snap (sstore/load-snapshot st)]
        (is (= "E1" (get-in snap [:log :epoch])))
        (is (= [2 3 4] (mapv (comp :sense/seq second) (get-in snap [:log :entries]))))))
    (testing "a restart restores the same seqs; new senses continue past them"
      (let [s2 (state/->sensorium {:clock (constantly 0) :capacity 3})]
        (state/attach-store! s2 st)
        (is (= "E1" (state/epoch s2)))
        (is (= [["m2" 2] ["m3" 3] ["m4" 4]] (seqs s2)))
        (state/sense! s2 (shout 5 :completed))
        (is (= [["m3" 3] ["m4" 4] ["m5" 5]] (seqs s2)))))))
