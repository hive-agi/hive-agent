(ns hive-agent.router.review-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-agent.router.review :as sut]))

(def member-a  {:provider "prov-a"   :model "model-a" :weight 1})
(def member-b  {:provider "prov-b"   :model "model-b" :weight 1})
(def member-c  {:provider "prov-c"   :model "model-c" :weight 1})
(def member-g  {:provider "prov-g"   :model "model-g" :weight 1})
(def member-unk {:provider "prov-unk" :model "model-unk" :weight 1})
(def member-x  {:provider "prov-x"   :model "model-x" :weight 1})
(def member-z  {:provider "prov-z"   :model "model-z" :weight 1})

(def config
  "Explicit test config: every pool uses :round-robin with {:cursor 0} for
   deterministic choices.  Made-up provider strings and families."
  {:router {:pools       {:cheap    [member-x]
                          :mid      [member-a member-b member-c member-g member-unk]
                          :frontier [member-z]}
            :families    {"prov-a"   :alpha
                          "prov-b"   :bravo
                          "prov-c"   :charlie
                          "prov-g"   :gamma
                          "prov-x"   :xray
                          "prov-z"   :zulu}
            :review      {:pool :mid}
            :escalation  [:cheap :mid :frontier]
            :strategies  {:mid      :round-robin
                          :frontier :round-robin}}})

(def ctx
  {:cursor 0})

;; ── family ──────────────────────────────────────────────────────────────

(deftest family-known
  (is (= :alpha (sut/family config "prov-a")))
  (is (= :bravo (sut/family config "prov-b"))))

(deftest family-unknown
  (is (nil? (sut/family config "no-such-provider"))
      "a provider absent from the families map gives nil"))

;; ── reviewer-candidates ─────────────────────────────────────────────────

(deftest candidates-exclude-worker-family
  (let [candidates (sut/reviewer-candidates config
                    {:provider "prov-a" :model "model-a" :pool :cheap})]
    (is (= 3 (count candidates)))
    (is (= "prov-b" (:provider (nth candidates 0))))
    (is (= "prov-c" (:provider (nth candidates 1))))
    (is (= "prov-g" (:provider (nth candidates 2))))
    "members sharing the worker's family (:alpha) and members with unknown
     family are excluded; only prov-b, prov-c, prov-g survive"))

(deftest candidates-exclude-unknown-family
  (let [candidates (sut/reviewer-candidates config
                    {:provider "prov-b" :model "model-b" :pool :cheap})]
    (is (not-any? #(= "prov-unk" (:provider %)) candidates)
        "a member whose provider has no family mapping is not a candidate")))

(deftest candidates-unknown-worker-family-includes-all-known
  (let [candidates (sut/reviewer-candidates config
                    {:provider "no-such" :model "no-model" :pool :cheap})]
    (is (= 4 (count candidates)))
    (is (every? #(contains? #{"prov-a" "prov-b" "prov-c" "prov-g"} (:provider %))
                candidates))
    "when the worker's family is unknown, every member with a known family
     is a candidate"))

;; ── choose-reviewer ─────────────────────────────────────────────────────

(deftest choose-reviewer-returns-member-of-other-family
  (let [worker   {:provider "prov-a" :model "model-a" :pool :cheap}
        chosen   (sut/choose-reviewer config ctx worker)]
    (is (some? chosen))
    (is (= "prov-b" (:provider chosen)))
    (is (= "model-b" (:model chosen)))
    (is (= :bravo (:family chosen)))
    (is (= :mid (:pool chosen)))
    "the first round-robin candidate after filtering has provider prov-b,
     family :bravo, and pool :mid"))

(deftest choose-reviewer-nil-when-all-same-family
  (let [single-fam   {"prov-a" :alpha "prov-aa" :alpha}
        single-pools {:mid [{:provider "prov-a" :model "model-a" :weight 1}
                            {:provider "prov-aa" :model "model-aa" :weight 1}]}
        cfg          (assoc-in config [:router :pools :mid]
                               (:mid single-pools))
        cfg          (assoc-in cfg [:router :families]
                               (merge (:families (:router config)) single-fam))
        worker       {:provider "prov-a" :model "model-a" :pool :cheap}]
    (is (nil? (sut/choose-reviewer cfg ctx worker))
        "every member whose family is known shares the worker's family,
         so no candidates are returned")))

;; ── next-pool ───────────────────────────────────────────────────────────

(deftest next-pool-first
  (is (= :mid (sut/next-pool config :cheap))))

(deftest next-pool-middle
  (is (= :frontier (sut/next-pool config :mid))))

(deftest next-pool-last
  (is (nil? (sut/next-pool config :frontier))))

(deftest next-pool-unknown
  (is (nil? (sut/next-pool config :no-such-pool))))

;; ── decide ──────────────────────────────────────────────────────────────

(deftest decide-approve
  (let [review {:verdict  :approve
                :worker   {:provider "prov-a" :model "model-a" :pool :cheap}
                :reviewer {:provider "prov-b" :model "model-b"}}
        d      (sut/decide config review)]
    (is (= :to-review (:action d)))
    (is (= (:worker review) (:worker d)))
    (is (= (:reviewer review) (:reviewer d)))
    (is (not (contains? d :notes))
        "no :notes when the review has none")))

(deftest decide-reject-with-next-pool
  (let [review {:verdict  :reject
                :worker   {:provider "prov-a" :model "model-a" :pool :cheap}
                :reviewer {:provider "prov-b" :model "model-b"}
                :notes    "bad output"}
        d      (sut/decide config review)]
    (is (= :escalate (:action d)))
    (is (= :mid (:to-pool d)))
    (is (= (:worker review) (:worker d)))
    (is (= (:reviewer review) (:reviewer d)))
    (is (= "bad output" (:notes d)))))

(deftest decide-reject-at-top-of-ladder
  (let [review {:verdict  :reject
                :worker   {:provider "prov-z" :model "model-z" :pool :frontier}
                :reviewer {:provider "prov-b" :model "model-b"}
                :notes    "still bad"}
        d      (sut/decide config review)]
    (is (= :needs-human (:action d)))
    (is (= (:worker review) (:worker d)))
    (is (= (:reviewer review) (:reviewer d)))
    (is (= "still bad" (:notes d)))))

(deftest decide-no-notes-when-review-has-none
  (let [review {:verdict  :approve
                :worker   {:provider "prov-a" :model "model-a" :pool :cheap}
                :reviewer {:provider "prov-b" :model "model-b"}}
        d      (sut/decide config review)]
    (is (not (contains? d :notes))))
  (let [review {:verdict  :reject
                :worker   {:provider "prov-z" :model "model-z" :pool :frontier}
                :reviewer {:provider "prov-b" :model "model-b"}}
        d      (sut/decide config review)]
    (is (not (contains? d :notes))
        "reject at the top of the ladder also omits :notes when the review
         has none")))
