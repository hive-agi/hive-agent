(ns hive-agent.loop.transcript.datalevin-cotenancy-test
  "Co-tenancy contract for the Datalevin transcript store.

   Datalevin caches one connection per directory process-wide, so two stores
   over the same dir share it. These tests pin the refcount that keeps one
   holder's `close!` from tearing the connection out from under the others."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-dsl.result :as r]
            [hive-agent.loop.transcript.store :as tstore]
            [hive-agent.loop.transcript.datalevin-store :as dl]))

(defn- tmp-dir []
  (str (System/getProperty "java.io.tmpdir") "/hive-agent-cotenancy-" (System/nanoTime)))

(defn- open! [dir agent-id]
  (let [res (tstore/make-store :datalevin {:agent-id agent-id :dir dir})]
    (when (r/ok? res) (:ok res))))

(defn- entry [agent-id turn]
  {:transcript/agent-id agent-id
   :transcript/turn     turn
   :transcript/role     :user
   :transcript/content  (str "c" turn)
   :transcript/cost-usd 0.0
   :transcript/timestamp (+ 1000 turn)})

(defn- readable? [store agent-id]
  (r/ok? (tstore/query-by-agent store agent-id)))

(deftest second-store-shares-the-connection-test
  (testing "two stores over one dir get the SAME cached connection"
    (let [dir (tmp-dir)
          a   (open! dir "ag")
          b   (open! dir "ag")]
      (try
        (is (some? a))
        (is (some? b))
        (is (identical? (:conn a) (:conn b)))
        (is (= 2 (dl/open-handle-count dir)))
        (finally (some-> b tstore/close!) (some-> a tstore/close!))))))

(deftest closing-one-holder-leaves-the-others-usable-test
  (testing "closing store B does NOT break store A"
    (let [dir (tmp-dir)
          a   (open! dir "ag")
          b   (open! dir "ag")]
      (try
        (is (r/ok? (tstore/append-entry! a (entry "ag" 1))))
        (let [closed (tstore/close! b)]
          (is (r/ok? closed))
          (is (false? (:released? (:ok closed)))
              "a non-final close must not release the shared connection"))
        (is (readable? a "ag") "store A must survive store B's close")
        (is (r/ok? (tstore/append-entry! a (entry "ag" 2))))
        (is (= 2 (count (:ok (tstore/query-by-agent a "ag")))))
        (finally (some-> a tstore/close!))))))

(deftest last-close-releases-test
  (testing "the final holder's close releases the connection"
    (let [dir (tmp-dir)
          a   (open! dir "ag")
          b   (open! dir "ag")]
      (tstore/close! b)
      (let [closed (tstore/close! a)]
        (is (true? (:released? (:ok closed))))
        (is (= 0 (dl/open-handle-count dir)))))))

(deftest double-close-is-idempotent-test
  (testing "closing the same store twice must not steal another holder's slot"
    (let [dir (tmp-dir)
          a   (open! dir "ag")
          b   (open! dir "ag")]
      (try
        (tstore/close! b)
        (let [again (tstore/close! b)]
          (is (r/ok? again))
          (is (true? (:already-closed? (:ok again))))
          (is (false? (:released? (:ok again)))))
        (is (= 1 (dl/open-handle-count dir))
            "the redundant close must not decrement past store A")
        (is (readable? a "ag") "store A must still be usable after B closed twice")
        (finally (some-> a tstore/close!))))))

(tc/defspec surviving-holder-always-readable 25
  (prop/for-all [extra (gen/choose 1 4)
                 dups  (gen/choose 1 3)]
    (let [dir    (tmp-dir)
          keeper (open! dir "ag")
          others (doall (repeatedly extra #(open! dir "ag")))]
      (try
        ;; every other holder closes, some of them more than once
        (doseq [o others, _ (range dups)] (tstore/close! o))
        (and (= 1 (dl/open-handle-count dir))
             (readable? keeper "ag"))
        (finally (some-> keeper tstore/close!))))))

;; -----------------------------------------------------------------------------
;; One open per canonical dir (the `transcript list` SIGSEGV)
;; -----------------------------------------------------------------------------

(defn- counting-registry
  "A registry over the real Datalevin opener that counts every open."
  []
  (let [opens (atom 0)
        get-conn (requiring-resolve 'datalevin.core/get-conn)
        close    (requiring-resolve 'datalevin.core/close)]
    {:opens opens
     :registry (dl/make-registry (fn [path schema] (swap! opens inc) (get-conn path schema))
                                 close)}))

(defn- open-in! [registry dir agent-id]
  (:ok (dl/make-store {:agent-id agent-id :dir dir :registry registry})))

(deftest listing-many-runs-opens-once-test
  (testing "reading one store N times, as a listing does per row, opens it once"
    (let [dir (tmp-dir)
          {:keys [opens registry]} (counting-registry)
          writer (open-in! registry dir "ag")]
      (try
        (is (r/ok? (tstore/append-entry! writer (entry "ag" 1))))
        (dotimes [_ 5]
          ;; same dir spelled differently: trailing slash and a ./ segment
          (doseq [d [dir (str dir "/") (str dir "/./")]]
            (let [reader (open-in! registry d "ag")]
              (try (is (readable? reader "ag"))
                   (finally (tstore/close! reader))))))
        (is (= 1 @opens) "a listing while the writer holds the store must not open again")
        (is (= 1 (dl/open-handle-count registry dir)))
        (finally (tstore/close! writer))))))

(deftest listing-without-a-writer-opens-once-per-holder-test
  (testing "with no writer, each read still goes through the registry and closes"
    (let [dir (tmp-dir)
          {:keys [opens registry]} (counting-registry)
          reader (open-in! registry dir "ag")]
      (is (= 1 @opens))
      (is (true? (:released? (:ok (tstore/close! reader)))))
      (is (= 0 (dl/open-handle-count registry dir))))))

(deftest two-threads-get-the-same-connection-test
  (testing "concurrent acquires of one path share ONE connection, opened once"
    (let [dir   (tmp-dir)
          opens (atom 0)
          reg   (dl/make-registry (fn [_ _] (swap! opens inc) (Thread/sleep 50) (Object.))
                                  (fn [_] nil))
          start (promise)
          futs  (doall (for [_ (range 2)]
                         (future @start (dl/acquire-conn! reg dir nil))))]
      (deliver start true)
      (let [[a b] (mapv deref futs)]
        (is (identical? a b))
        (is (= 1 @opens))
        (is (= 2 (dl/open-handle-count reg dir)))
        (is (false? (dl/release-conn! reg dir)))
        (is (true? (dl/release-conn! reg dir)))))))
