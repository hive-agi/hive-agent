(ns hive-agent.loop.chat-point-group-append-test
  "Appends that wait for the store lock at the same time share one hold of it.
   2026-12-25: with about fifty lings every turn took the lock for a commit of
   its own, the lock was held 99% of the time and a turn waited minutes."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.chat-point.datahike :as cpd])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private wait-ms 60000)

(defn- tmp-dir []
  (str (Files/createTempDirectory "cp-group-append" (into-array FileAttribute []))))

(defn- lock-var
  "The function that takes the store lock. Before appends were grouped that
   was `call-locked` itself, so the first test can fail on the old code."
  []
  (or (ns-resolve 'hive-agent.loop.chat-point.datahike 'call-exclusive)
      (ns-resolve 'hive-agent.loop.chat-point.datahike 'call-locked)))

(defn- until
  "True as soon as PRED is, false when it is not within `wait-ms`."
  [pred]
  (let [deadline (+ (System/currentTimeMillis) (long wait-ms))]
    (loop []
      (cond (pred) true
            (> (System/currentTimeMillis) deadline) false
            :else (do (Thread/sleep 5) (recur))))))

(defn- parked? [^Thread t]
  (contains? #{Thread$State/WAITING Thread$State/TIMED_WAITING} (.getState t)))

(defn- start-thread
  "F on a thread of its own. -> {:thread :result}, the result a promise of
   {:value v} or {:error throwable}."
  [f]
  (let [p (promise)]
    {:result p
     :thread (doto (Thread. ^Runnable (fn [] (deliver p (try {:value (f)}
                                                             (catch Throwable t {:error t})))))
               (.setDaemon true)
               (.start))}))

(defn- outcome [{:keys [result]}] (deref result wait-ms {:error ::timeout}))

(defn- hold-lock!
  "Hold the store lock of DIR until `:release` is called."
  [dir]
  (let [held (promise)
        go   (promise)
        t    (start-thread #(@(lock-var) dir false (fn [] (deliver held true) @go)))]
    (deref held wait-ms nil)
    {:release #(deliver go true) :holder t}))

(defn- with-waiting
  "Run every function of FS on a thread of its own while the store lock of DIR
   is held, let go of the lock once all of them wait, -> their outcomes."
  [dir fs]
  (let [{:keys [release holder]} (hold-lock! dir)
        ts (mapv start-thread fs)]
    (try (is (until #(every? parked? (map :thread ts))) "every caller waits")
         (finally (release)))
    (outcome holder)
    (mapv outcome ts)))

(defn- append! [store run-id seq text]
  (cp/append-messages! store run-id (cp/stamp seq 1 [{:role "user" :content text}])))

(defn- open-with-runs [ids]
  (let [dir   (tmp-dir)
        store (cpd/open-store {:dir dir})]
    (doseq [id ids] (cp/put-run! store {:run/id id}))
    {:dir dir :store store}))

(defn- big [i] (apply str i "-" (repeat 3000 \x)))

(deftest fifty-waiting-appends-take-the-lock-once
  (when (cpd/available?)
    (let [ids   (mapv #(str "r" %) (range 50))
          {:keys [dir store]} (open-with-runs ids)
          takes (atom 0)
          v     (lock-var)
          real  @v]
      (with-redefs-fn {v (fn [d try? f] (swap! takes inc) (real d try? f))}
        (fn []
          (let [rs (with-waiting dir (map-indexed (fn [i id] #(append! store id 0 (big i))) ids))]
            (is (every? #(contains? % :value) rs) (pr-str (keep :error rs))))))
      (println "[chat-point group] 50 waiting appends took the store lock" (dec (long @takes)) "times")
      (testing "one hold for the holder, one or two for the fifty"
        (is (<= (long @takes) 3)))
      (testing "every message is there, once and whole"
        (doseq [[i id] (map-indexed vector ids)]
          (is (= [(big i)] (map :content (cp/history store id)))))))))

(deftest a-burst-loses-and-doubles-nothing
  (when (cpd/available?)
    (let [ids (mapv #(str "b" %) (range 50))
          {:keys [store]} (open-with-runs ids)
          t0  (System/nanoTime)
          rs  (->> ids
                   (mapv (fn [id] (start-thread #(dotimes [n 5] (append! store id n (str id "/" n))))))
                   (mapv outcome))
          ms  (quot (- (System/nanoTime) t0) 1000000)]
      (println "[chat-point group] 250 appends of 50 runs in" ms "ms")
      (is (every? #(contains? % :value) rs) (pr-str (keep :error rs)))
      (doseq [id ids]
        (is (= (mapv #(str id "/" %) (range 5))
               (mapv :content (cp/history store id))))))))

(deftest a-turn-that-waits-the-old-way-and-a-group-both-get-in
  ;; At a hot reload turns still wait inside the old function: the mutex, then
  ;; the file lock, one by one. `call-exclusive` is that code.
  (when (cpd/available?)
    (let [ids (mapv #(str "h" %) (range 20))
          {:keys [dir store]} (open-with-runs ids)
          ran (atom 0)
          old (fn [] (@(lock-var) dir false #(swap! ran inc)))
          rs  (with-waiting dir (interleave (repeat 20 old)
                                            (map (fn [id] #(append! store id 0 "new")) ids)))]
      (is (every? #(contains? % :value) rs) (pr-str (keep :error rs)))
      (is (= 20 @ran))
      (doseq [id ids] (is (= ["new"] (map :content (cp/history store id))))))))

(deftest a-member-that-fails-fails-alone
  (let [dir  (tmp-dir)
        call (fn [f] #(#'cpd/call-locked dir false f))
        boom (fn [] (throw (ex-info "boom" {})))]
    (doseq [[who fs] {"the first caller, who leads" [boom (constantly 1) (constantly 2)]
                      "a caller who joins"          [(constantly 1) boom (constantly 2)]}]
      (testing who
        (let [rs (with-waiting dir (map call fs))]
          (is (= 1 (count (filter #(= "boom" (some-> (:error %) ex-message)) rs))))
          (is (= #{1 2} (set (keep :value rs)))))))
    (is (= :free (#'cpd/call-locked dir true (constantly :free))) "the lock is free afterwards")))

(deftest an-interrupted-caller-does-not-hold-the-others-up
  (let [dir (tmp-dir)
        {:keys [release holder]} (hold-lock! dir)
        ts  (mapv (fn [i] (start-thread #(#'cpd/call-locked dir false (constantly i)))) (range 6))]
    (is (until #(every? parked? (map :thread ts))))
    ;; One of the six leads and waits for the lock; the others wait for it.
    ;; Either way only the interrupted caller may fail.
    (.interrupt ^Thread (:thread (nth ts 3)))
    (release)
    (outcome holder)
    (let [rs (mapv outcome ts)]
      (is (not-any? #(= ::timeout (:error %)) rs) "nobody hangs")
      (is (= #{0 1 2 4 5} (disj (set (keep :value rs)) 3))))
    (is (= :free (#'cpd/call-locked dir true (constantly :free))))))

(deftest maintenance-stays-outside-a-running-group
  (when (cpd/available?)
    (let [{:keys [dir store]} (open-with-runs ["m"])
          inside (promise)
          go     (promise)
          t      (start-thread #(#'cpd/call-locked dir false (fn [] (deliver inside true) @go :done)))]
      (deref inside wait-ms nil)
      (testing "a scheduled pass skips while a group writes"
        (is (= {:skipped :busy} (cpd/maintain! store {:try-lock? true :gc-enabled? false}))))
      (testing "a pass that waits deletes nothing before the group is done"
        (let [orphan (io/file dir "blobs" "00" "orphan.edn.gz")]
          (io/make-parents orphan)
          (spit orphan "x")
          (.setLastModified orphan 0)
          (let [pass (start-thread #(cpd/maintain! store {:gc-enabled? false}))]
            (is (until #(parked? (:thread pass))))
            (is (.exists orphan))
            (deliver go true)
            (is (= {:value :done} (outcome t)))
            (is (= 1 (:blobs-removed (:value (outcome pass)))))
            (is (not (.exists orphan)))))))))

(deftest a-write-inside-a-group-does-not-wait-for-itself
  ;; A lazy message may write while its append realizes it. The leader holds
  ;; the lock and waits for the member, so the member must not wait for it.
  (doseq [[who lock] {"an append" #'cpd/call-locked, "a put-run!" #'cpd/call-exclusive}]
    (testing who
      (let [dir    (tmp-dir)
            nested #(#'cpd/call-locked dir false (fn [] (lock dir false (constantly :inner))))]
        (is (= (repeat 5 {:value :inner}) (with-waiting dir (repeat 5 nested))))))))
