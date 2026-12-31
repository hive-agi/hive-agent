(ns hive-agent.loop.chat-point-reconnect-test
  "A commit that fails shuts datahike's writer down until somebody connects
   again. Nobody did: after one I/O error no turn of any ling was recorded
   until the server restarted. Every store here is a datahike file store in a
   temp dir; the failure is injected where datahike writes the branch head,
   the last write of a commit."
  (:require [clojure.core.async :as async]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.loop.bb-provider :as bbp]
            [hive-agent.loop.chat-point :as cp]
            [hive-agent.loop.chat-point.datahike :as cpd]
            [taoensso.timbre :as log])
  (:import [java.io IOException]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent CountDownLatch TimeUnit]))

(def ^:private wait-ms 60000)

(defn- tmp-dir []
  (str (Files/createTempDirectory "cp-reconnect" (into-array FileAttribute []))))

(defn- open-with-runs [dir & ids]
  (let [store (cpd/open-store {:dir dir})]
    (doseq [id ids] (cp/put-run! store {:run/id id}))
    store))

(defn- append! [store run-id seq text]
  (cp/append-messages! store run-id (cp/stamp seq 1 [{:role "user" :content text}])))

(defn- contents [store run-id] (mapv :content (cp/history store run-id)))

(defn- outcome [f] (try {:value (f)} (catch Throwable t {:error t})))

(defn- start-thread [f]
  (let [p (promise)]
    {:result p
     :thread (doto (Thread. ^Runnable (fn [] (deliver p (outcome f))))
               (.setDaemon true)
               (.start))}))

(defn- finished [{:keys [result]}] (deref result wait-ms {:error ::timeout}))

(defn- await-latch [^CountDownLatch latch] (.await latch wait-ms TimeUnit/MILLISECONDS))

;; The ways a head write goes wrong. Each takes the real write as a thunk.

(defn- disk-full [] (IOException. "No space left on device"))

(defn- fail-before
  "The head never reaches the disk."
  [_write]
  (throw (disk-full)))

(defn- fail-after
  "The head is on the disk, and the commit is reported as failed."
  [write]
  (let [written (write)]
    (async/go (async/<! written) (disk-full))))

(defn- with-head-writes
  "Run F while the next head writes go through STEPS, one each; those after
   them are untouched."
  [steps f]
  (let [v     (requiring-resolve 'konserve.core/assoc)
        real  @v
        left  (atom steps)]
    (with-redefs-fn {v (fn [store k & more]
                         (let [write #(apply real store k more)
                               step  (when (= :db k) (ffirst (swap-vals! left rest)))]
                           (if step (step write) (write))))}
      f)))

(defn- counting
  "Run F and count the calls of the function SYM meanwhile; with BEFORE, call
   it with the number of the call first. -> [(F) n]."
  ([sym f] (counting sym nil f))
  ([sym before f]
   (let [v     (requiring-resolve sym)
         real  @v
         calls (atom 0)
         r     (with-redefs-fn {v (fn [& args]
                                    (let [n (swap! calls inc)]
                                      (when before (before n))
                                      (apply real args)))}
                 f)]
     [r @calls])))

(defn- from-disk
  "The store at DIR opened again after every connection to it is closed."
  [dir]
  ((requiring-resolve 'datahike.api/release) (:conn (cpd/open-store {:dir dir})) true)
  (cpd/open-store {:dir dir}))

(deftest one-failed-commit-does-not-stop-the-recording
  (when (cpd/available?)
    (let [dir   (tmp-dir)
          store (open-with-runs dir "r")
          turns ["zero" "one" "two" "three"]
          rs    (with-head-writes [fail-before]
                  (fn [] (mapv (fn [i] (outcome #(append! store "r" i (turns i)))) (range 4))))]
      (println "[chat-point reconnect] one failed commit, then three appends:"
               (mapv #(or (:value %) (ex-message (:error %))) rs))
      (is (= (repeat 4 {:value 1}) rs))
      (is (= turns (contents store "r")))
      (is (= turns (contents (from-disk dir) "r")) "and on the disk"))))

(deftest a-turn-whose-commit-landed-before-it-failed-is-stored-once
  (when (cpd/available?)
    (doseq [[what text] {"inline" "small" "a blob" (apply str (repeat 3000 "x"))}]
      (testing what
        (let [dir   (tmp-dir)
              store (open-with-runs dir "r")
              seen  (atom nil)
              step  (fn [write]
                      (let [failed (fail-after write)]
                        (async/go (let [e (async/<! failed)]
                                    ;; what a reader of the disk finds at that moment
                                    (reset! seen (async/<! (async/thread (contents store "r"))))
                                    e))))
              [r n] (counting 'datahike.writer/transact!
                              #(with-head-writes [step] (fn [] (outcome (fn [] (append! store "r" 0 text))))))
              eids  (fn [s] ((requiring-resolve 'datahike.api/q)
                             '[:find [?e ...] :where [?e :chat.msg/key "r/0"]]
                             ((requiring-resolve 'datahike.api/db) (:conn s))))]
          (is (= {:value 1} r))
          (is (= [text] @seen) "the failed commit had reached the disk")
          (is (= 2 n) "and the turn was sent again")
          (is (= [text] (contents store "r")))
          (let [again (from-disk dir)]
            (is (= [text] (contents again "r")))
            (is (= 1 (count (eids again))))))))))

(deftest callers-that-fail-together-reconnect-once
  (when (cpd/available?)
    (let [n      20
          dir    (tmp-dir)
          ids    (mapv #(str "r" %) (range n))
          store  (apply open-with-runs dir ids)
          joined (CountDownLatch. n)
          sent   (CountDownLatch. n)
          sends  (atom 0)
          held   (promise)
          go     (promise)
          join   @#'cpd/join-group!
          send-v (requiring-resolve 'datahike.writer/transact!)
          send   @send-v
          ;; The first commit fails only when every turn is with that writer.
          step   (fn [_write] (async/thread (await-latch sent) (disk-full)))
          all    (fn []
                   (let [holder (start-thread #(#'cpd/call-exclusive dir false (fn [] (deliver held true) @go)))
                         _      (deref held wait-ms nil)
                         ts     (mapv (fn [id] (start-thread #(append! store id 0 id))) ids)]
                     (is (await-latch joined) "every caller is in the group")
                     (deliver go true)
                     (finished holder)
                     (mapv finished ts)))
          [rs connects]
          (with-redefs-fn {#'cpd/join-group! (fn [k] (let [r (join k)] (.countDown joined) r))
                           send-v (fn [conn tx]
                                    (let [p (send conn tx)]
                                      (swap! sends inc)
                                      (.countDown sent)
                                      p))}
            (fn [] (counting 'datahike.api/connect #(with-head-writes [step] all))))]
      (is (= (repeat n {:value 1}) rs))
      (is (= (* 2 n) @sends) "every turn failed once and was sent once more")
      (is (= 1 connects))
      (let [again (from-disk dir)]
        (doseq [id ids] (is (= [id] (contents again id))))))))

(deftest a-second-failure-goes-to-the-caller-and-the-next-turn-heals
  (when (cpd/available?)
    (let [dir   (tmp-dir)
          store (open-with-runs dir "r")
          rec   (cp/recorder store "r" {})
          m     (fn [s] {:role "user" :content s})
          [r n] (counting 'datahike.api/connect
                          (fn [] (with-head-writes [fail-before fail-before] #(rec [(m "zero")] 1))))]
      (is (= :chat-point/record-failed (:error r)))
      (is (re-find #"No space left" (str (:message r))))
      (is (= 1 n) "no endless retry")
      (is (= [] (contents store "r")))
      (is (nil? (rec [(m "zero") (m "one")] 2)) "the recorder sends what it still owes")
      (is (= ["zero" "one"] (contents (from-disk dir) "r"))))))

(deftest a-turn-that-could-not-be-recorded-is-not-lost-in-silence
  (when (cpd/available?)
    (let [store (open-with-runs (tmp-dir) "r")
          lines (atom [])
          turn! (bbp/provider->llm-fn (bbp/->EchoProvider (atom [])) {:provider :echo :model "m"} nil
                                      {:agent-id "t" :credential-source nil
                                       :on-history (cp/recorder store "r" {})})
          said? (fn [] (some #(re-find #"turn 1 is not recorded.*No space left" %) @lines))]
      (log/with-config (assoc log/*config* :min-level :warn
                              :appenders {:lines {:enabled? true
                                                  :fn #(swap! lines conj (force (:msg_ %)))}})
        (with-head-writes [fail-before fail-before] #(turn! nil {:task "zero" :turn 0}))
        (is (said?) (pr-str @lines))
        (is (= [] (contents store "r")))
        (reset! lines [])
        (turn! nil {:task "zero" :turn 1})
        (is (not-any? #(re-find #"is not recorded" %) @lines)))
      (is (= ["zero" "echo: done" "echo: done"] (contents store "r")) "the next turn brings it"))))

(deftest an-invalid-transaction-does-not-reconnect
  (when (cpd/available?)
    (let [store (open-with-runs (tmp-dir) "r")
          [r n] (counting 'datahike.api/connect
                          (fn [] (outcome #((#'cpd/d 'transact) (:conn store)
                                                                [{:chat.msg/key "r/0" :chat.msg/seq "no number"}]))))]
      (is (instance? Exception (:error r)))
      (is (zero? n))
      (is (= 1 (append! store "r" 0 "zero")))
      (is (= ["zero"] (contents store "r"))))))

(deftest an-error-in-the-writer-reconnects-too
  ;; A java Error while a transaction is applied closes the writer as well.
  (when (cpd/available?)
    (let [store (open-with-runs (tmp-dir) "r")
          calls (atom 0)
          tx    [[:db.fn/call (fn [_db]
                                (when (= 1 (swap! calls inc)) (throw (AssertionError. "boom")))
                                [{:chat.run/id "made"}])]]
          [r n] (counting 'datahike.api/connect
                          (fn [] (outcome #((#'cpd/d 'transact) (:conn store) tx))))]
      (is (nil? (:error r)))
      (is (= 1 n))
      (is (= {:run/id "made"} (cp/get-run store "made")))
      (is (= 1 (append! store "r" 0 "zero"))))))

(deftest a-reconnect-that-fails-is-tried-again-by-the-next-call
  (when (cpd/available?)
    (let [store   (open-with-runs (tmp-dir) "r")
          unreachable (fn [i] (when (= 1 i) (throw (IOException. "store unreachable"))))
          [r n]   (counting 'datahike.api/connect unreachable
                            (fn []
                              {:first  (with-head-writes [fail-before] (fn [] (outcome #(append! store "r" 0 "zero"))))
                               :read   (outcome #(contents store "r"))
                               :second (outcome #(append! store "r" 0 "zero"))}))]
      (is (re-find #"store unreachable" (str (ex-message (:error (:first r))))))
      (is (= {:value []} (:read r)) "a read connects too")
      (is (= {:value 1} (:second r)))
      (is (= 2 n))
      (is (= ["zero"] (contents store "r"))))))

(deftest an-interrupted-caller-does-not-spoil-the-reconnect
  (when (cpd/available?)
    (let [store   (open-with-runs (tmp-dir) "r")
          entered (promise)
          go      (promise)
          [r n]   (counting 'datahike.api/connect
                            (fn [_] (deliver entered true) (deref go wait-ms nil))
                            (fn []
                              (with-head-writes [fail-before]
                                (fn []
                                  (let [{:keys [^Thread thread] :as t} (start-thread #(append! store "r" 0 "zero"))]
                                    (is (deref entered wait-ms false))
                                    (.interrupt thread)
                                    (deliver go true)
                                    (finished t)
                                    [(append! store "r" 0 "zero") (append! store "r" 1 "one")])))))]
      (is (= [1 1] r))
      (is (= 1 n))
      (is (= ["zero" "one"] (contents store "r"))))))

(deftest every-store-of-the-directory-follows-the-reconnect
  (when (cpd/available?)
    (let [dir   (tmp-dir)
          one   (open-with-runs dir "r")
          two   (cpd/open-store {:dir dir})
          [_ n] (counting 'datahike.api/connect
                          (fn []
                            (with-head-writes [fail-before] #(append! one "r" 0 "zero"))
                            (append! two "r" 1 "one")))]
      (is (= 1 n))
      (is (= ["zero" "one"] (contents one "r") (contents two "r"))))))

(deftest a-store-that-died-under-the-old-code-heals
  ;; What a hot reload meets: a record that keeps the connection it was made
  ;; with, whose writer closed before this code ever saw it.
  (when (cpd/available?)
    (let [dir   (tmp-dir)
          _     (open-with-runs dir "r")
          api   (fn [sym & args] (apply (requiring-resolve (symbol "datahike.api" (name sym))) args))
          conn  (let [old (:conn (cpd/open-store {:dir dir}))
                      cfg (:config (api 'db old))]
                  (api 'release old true)
                  (api 'connect cfg))
          store (cpd/->DatahikeChatPointStore conn dir cpd/default-opts nil)
          touch #(api 'transact conn [{:chat.run/id "r" :chat.run/updated-at 1}])]
      (is (:error (with-head-writes [fail-before] #(outcome touch))))
      (is (= :writer-shut-down (:type (ex-data (:error (outcome touch))))) "datahike alone stays down")
      (is (= 1 (append! store "r" 0 "zero")))
      (is (= ["zero"] (contents (from-disk dir) "r"))))))

(deftest a-run-is-put-and-a-pass-runs-over-a-closed-writer
  (when (cpd/available?)
    (let [store (open-with-runs (tmp-dir) "r")]
      (is (= {:run/id "new"} (with-head-writes [fail-before] #(cp/put-run! store {:run/id "new"}))))
      (is (= {:run/id "new"} (cp/get-run store "new")))
      (with-head-writes [fail-before fail-before] (fn [] (outcome #(append! store "r" 0 "lost"))))
      (is (= {:pruned-runs 2 :gc-status :done}
             (select-keys (cpd/maintain! store {:now (+ (System/currentTimeMillis) (* 30 24 60 60 1000))})
                          [:pruned-runs :gc-status]))
          "the prune connects again, and the GC after it runs on that connection"))))
