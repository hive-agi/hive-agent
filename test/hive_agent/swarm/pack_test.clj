(ns hive-agent.swarm.pack-test
  "The pack fold: every child given is in the answer once, in one group, and no
   child that did not complete is ever missing from the text."
  (:require [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.pack :as pack]
            [hive-agent.swarm.pack.text :as text]
            [malli.core :as m]))

(def ^:private now 100000000)

(defn- sense
  ([agent cls] (sense agent cls {}))
  ([agent cls {:keys [text at terminal?] :or {text "" at 1 terminal? true} :as opts}]
   (cond-> {:sense/id (str agent cls at) :sense/class cls :sense/agent agent
            :sense/project "p" :sense/parent "lead" :sense/text text :sense/at at}
     terminal?      (assoc :sense/terminal? true)
     (:detail opts) (assoc :sense/detail (:detail opts)))))

(defn- beat [agent] {:beat/agent agent :beat/state :working :beat/at now :beat/since now})

(defn- summary
  "The pack of lead with the children `ids`."
  [ids facts]
  (pack/summary (merge {:lead "lead" :now now :parents (zipmap ids (repeat "lead"))} facts)))

(defn- only
  "The row of the one child `kid` under `facts`."
  [facts]
  (first (:children (summary ["kid"] facts))))

(deftest each-end-has-its-group
  (are [outcome facts] (= outcome (:outcome (only facts)))
    :completed     {:senses [(sense "kid" :sense/completed)]}
    :truncated     {:senses [(sense "kid" :sense/truncated)]}
    :failed        {:senses [(sense "kid" :sense/error)]}
    :failed        {:senses [(sense "kid" :sense/context-death)]}
    :parked        {:senses [(sense "kid" :sense/parked)]}
    :never-started {:senses [(sense "kid" :sense/never-started {:terminal? false})]}
    :completed     {:runs {"kid" {:termination :completed}}}
    :truncated     {:runs {"kid" {:termination :max-turns}}}
    :failed        {:runs {"kid" {:termination :timeout}}}
    :killed        {:runs {"kid" {:termination :aborted :killed-by :coordinator}}}
    :failed        {:runs {"kid" {:termination :aborted :killed-by :session-registry}}}
    :parked        {:runs {"kid" {:termination :parked :awaiter-id "aw-1"}}}
    :running       {:leases [{:agent "kid" :used 3 :granted 40}]}
    :running       {:beats [(beat "kid")]}
    :never-started {:queue [{:id "kid" :parent "lead"}]}))

(deftest no-known-end-is-unknown-never-completed
  (are [facts] (= :unknown (:outcome (only facts)))
    {}
    {:senses [(sense "other" :sense/completed)]}
    {:senses [(sense "kid" :sense/ask {:terminal? false})]}
    {:senses [(sense "kid" :sense/error {:terminal? false :text "FAILED: one step"})]}
    {:senses [(sense "kid" :sense/truncated {:terminal? false})]}
    {:senses [(sense "kid" :sense/some-new-ending)]}
    {:runs {"kid" {:run-id "r1"}}}
    {:runs {"kid" {:run-id "r1"}} :senses [(sense "kid" :sense/completed)]}))

(deftest a-finished-run-is-the-end-of-the-run-it-names
  (let [senses [(sense "kid" :sense/completed {:at 1 :detail {:run-id "r1"}})
                (sense "kid" :sense/error {:at 2 :detail {:run-id "r2"}})]]
    (are [outcome run-id] (= outcome (:outcome (only {:senses senses :runs {"kid" {:run-id run-id :termination :aborted}}})))
      :killed "r2"
      :failed "r1"
      ;; no sense of it: a new run drops the record of the one before
      :killed "r3"))
  (is (re-find #"(?m)^- kid: killed.*earlier: completed"
               (:text (summary ["kid"] {:senses [(sense "kid" :sense/completed)]
                                        :runs   {"kid" {:termination :aborted}}})))))

(deftest a-live-lease-is-running-whatever-ended-before
  (let [facts {:senses [(sense "kid" :sense/error {:text "provider 500"})]
               :leases [{:agent "kid" :used 3 :granted 40}]}]
    (is (= [:running 3] ((juxt :outcome :turns) (only facts))))
    (is (str/includes? (:text (summary ["kid"] facts)) "earlier: failed"))))

(deftest two-lings-that-run-at-once-are-no-chain
  (is (= #{"job" "job-r1"}
         (set (map :agent (:children (summary ["job" "job-r1"] {:beats [(beat "job") (beat "job-r1")]})))))))

(deftest turns-that-are-not-known-are-absent
  (let [exit "bb-ling exit — error variant=error turns=7 tool-calls=2 — provider 500"]
    (are [turns facts] (= turns (:turns (only facts)))
      nil {:senses [(sense "kid" :sense/completed)]}
      nil {}
      nil {:senses [(sense "kid" :sense/error {:text "I used turns=99"})]}
      12  {:senses [(sense "kid" :sense/completed {:detail {:turns 12}})]}
      7   {:senses [(sense "kid" :sense/error {:text exit})]}
      5   {:beats [(assoc (beat "kid") :beat/turn 5)]}
      9   {:leases [{:agent "kid" :used 9 :granted 40}] :beats [(assoc (beat "kid") :beat/turn 5)]})
    (is (not (contains? (only {}) :turns)))
    (testing "the exit line of the host is not shown, only the error in it"
      (is (str/includes? (:text (summary ["kid"] {:senses [(sense "kid" :sense/error {:text exit})]}))
                         "- kid: failed, 7 turns: provider 500"))))
  (testing "the total says how many children it does not cover"
    (is (= {:used 12 :counted 1 :unknown 1}
           (:turns (summary ["kid" "mute"] {:senses [(sense "kid" :sense/completed {:detail {:turns 12}})]}))))
    (is (= {:counted 0 :unknown 1} (:turns (summary ["mute"] {}))))))

(deftest the-text-reads-counts-then-trouble-then-the-completed
  (let [text (:text (summary ["a" "b" "c" "d" "z"]
                             {:senses [(sense "a" :sense/completed {:text "merged #12"})
                                       (sense "b" :sense/error {:text "provider 500"})
                                       (sense "d" :sense/truncated {:detail {:termination :max-turns}})
                                       (sense "z" :sense/completed {:detail {:suspect :no-deliverable}})]
                              :leases [{:agent "c" :used 3 :granted 40}]}))]
    (is (str/starts-with? text "Pack of lead: 5 children: 1 failed, 1 truncated, 1 running, 2 completed."))
    (is (= ["b" "d" "c" "z" "a"] (map second (re-seq #"(?m)^- (\w+): " text))) "the suspect completion first")
    (is (str/includes? text "max-turns"))
    (is (re-find #"(?m)^- z: completed.*suspect no-deliverable" text))))

(deftest failures-are-shortened-before-the-text-grows-past-its-bound
  (let [ids  (mapv #(str "ling-" %) (range 40))
        text (:text (summary ids {:senses (mapv #(sense % :sense/error {:text (str/join (repeat 90 "long words "))}) ids)}))]
    (is (<= (count text) text/default-max-chars))
    (is (= 40 (count (re-seq #"(?m)^- ling-\d+: failed: long" text))) "every one, with a part of its reason")))

(deftest an-id-is-whole-or-absent
  (let [report "20261222204557-00210d56"
        words  (str/join (repeat 30 "word "))]
    (is (str/ends-with? (text/clip 60 (str words "REPORT: " report)) (str "report " report)))
    (doseq [cap (range 0 200)]
      (is (not (re-find #"\d{8,14}(-[0-9a-f]{0,7})?…" (str (text/clip cap (str words report " " words)))))))
    (is (nil? (text/clip 200 " ")))
    (is (= "a b" (text/clip 200 " a\n b ")))))

(deftest who-the-children-are
  (let [parents {"kid" "lead" "kid-r1" "lead" "grandkid" "kid" "peer" "coordinator:7"
                 "lead" "coordinator:7" "lead-wg1" "coordinator:7" "late" "lead-wg1"}]
    (are [lead children] (= children (pack/children-of parents lead []))
      "lead"               ["kid" "kid-r1"]
      "lead-wg1"           ["kid" "kid-r1" "late"]
      "coordinator:7-hive" ["lead" "lead-wg1" "peer"]
      "stranger"           [])
    (testing "a run whose parent was lost is known through the run that continues it"
      (is (= ["kin" "kin-wg1"] (pack/children-of {"kin-wg1" "lead"} "lead" ["kin" "other"]))))))

;; =============================================================================
;; Properties
;; =============================================================================

(def ^:private gen-id
  (gen/fmap (fn [[s suffix]] (str "ling-" s suffix))
            (gen/tuple (gen/such-that seq gen/string-alphanumeric)
                       (gen/elements ["" "" "-r1" "-wg1" "-wg2"]))))

(def ^:private gen-text (gen/one-of [gen/string-ascii (gen/return (str/join (repeat 900 "long\n")))]))

(defn- gen-senses [ids]
  (gen/vector
   (gen/let [id   (gen/elements (conj ids "somebody-else"))
             cls  (gen/elements [:sense/completed :sense/completed :sense/truncated :sense/error
                                 :sense/context-death :sense/parked :sense/never-started
                                 :sense/ask :sense/some-new-ending])
             at   gen/nat
             text gen-text]
     (sense id cls {:at at :text text
                    :terminal? (not (#{:sense/ask :sense/never-started} cls))}))
   0 30))

(defn- gen-runs [ids]
  (gen/map (gen/elements (conj ids "somebody-else"))
           (gen/elements [{:termination :completed} {:termination :aborted} {:termination :parked}
                          {:termination :max-turns} {:termination :nobody-registered-it} {}])))

(defn- gen-some-of [ids row]
  (gen/fmap (fn [picked] (mapv row (distinct picked)))
            (gen/vector (gen/elements (conj ids "somebody-else")) 0 5)))

(def ^:private gen-facts
  (gen/let [ids       (gen/vector-distinct gen-id {:min-elements 0 :max-elements 25})
            senses    (gen-senses ids)
            runs      (gen-runs ids)
            leases    (gen-some-of ids (fn [id] {:agent id :used 4 :granted 40}))
            beats     (gen-some-of ids beat)
            max-chars (gen/elements [0 200 1000 4000])]
    {:lead "lead" :now now :parents (zipmap ids (repeat "lead")) :senses senses :runs runs
     :leases leases :beats beats :max-chars max-chars}))

(defn- text-lines
  "{id outcome} of the child lines of `text`."
  [text]
  (into {} (map (fn [[_ id outcome]] [id (keyword outcome)]))
        (re-seq #"(?m)^- (\S+): ([a-z-]+)" text)))

(defspec the-children-in-the-answer-are-exactly-the-children-given 100
  (prop/for-all [facts gen-facts]
    (let [{:keys [children by-outcome landed blocked open] :as answer} (pack/summary facts)
          rows (sort (map :agent children))]
      (and (m/validate pack/Summary answer)
           (= (sort (keys (:parents facts)))
              (sort (concat rows (mapcat (comp keys :earlier) children))))
           (= rows (sort (mapcat val by-outcome)))
           (= rows (sort (concat landed blocked open)))))))

(defspec no-child-that-did-not-complete-is-missing-from-the-text 100
  (prop/for-all [facts gen-facts]
    (let [{:keys [children text]} (pack/summary facts)
          shown   (text-lines text)
          left    (some->> text (re-find #"(\d+) more completed left out") second parse-long)
          missing (remove #(contains? shown (:agent %)) children)]
      (and (every? #(= (:outcome %) (get shown (:agent %)))
                   (remove #(= :completed (:outcome %)) children))
           (every? #(= :completed (:outcome %)) missing)
           (every? (fn [[id outcome]]
                     (or (#{:parked :completed} outcome)
                         (str/includes? text (str id " (" (name outcome) ")"))))
                   (mapcat :earlier children))
           (= (or left 0) (count missing))
           (= (count shown) (- (count children) (count missing)))))))

(defspec completed-children-are-cut-only-when-they-do-not-fit 50
  (prop/for-all [n (gen/choose 1 200)]
    (let [ids  (mapv #(str "ling-" %) (range n))
          text (fn [max-chars]
                 (:text (summary ids {:note      "a note"
                                      :max-chars max-chars
                                      :senses    (mapv #(sense % :sense/completed {:text "done"}) ids)})))
          full (text 1000000)
          cut  (text 2000)]
      (and (= n (count (text-lines full)))
           (<= (count cut) 2000)
           (str/ends-with? cut "\na note")
           (= (<= (count full) 2000) (= full cut))
           (= (not= full cut) (str/includes? cut "more completed left out"))))))
