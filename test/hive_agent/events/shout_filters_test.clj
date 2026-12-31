(ns hive-agent.events.shout-filters-test
  "Shout/row filter seam: trifecta over the routing fold and the row chain,
   then stub filters proving pass, drop, divert and throw->drop at each
   covered exit (bb loop shout port, :hivemind/shout fx, nats fx, journal
   fx, eval-target audit shout, budget ask port) and row rewriting at the
   ling-wave registration. Stubs only through ports and registries; no
   with-redefs."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-dsl.result :as r]
            [hive.events :as ev]
            [hive-contracts.agent.ports :as agentic]
            [hive-agent.events.fx]
            [hive-agent.events.shout-filters :as sf]
            [hive-agent.loop.bb-agentic :as bba]
            [hive-agent.loop.budget.ask-port :as ask-port]
            [hive-agent.swarm.ling-wave]
            [hive-spi.swarm.spawn-store :as spawn-store]))

(def ^:private canary "CANARY-dm-existence-91c4")

;; =============================================================================
;; Stub kit
;; =============================================================================

(def ^:private diverted (atom []))

(def stub-filters
  "Named stub filters the trifecta cases refer to by keyword."
  {:pass       (fn [_] (r/ok {:route :pass}))
   :drop       (fn [_] (r/ok {:route :drop}))
   :divert     (fn [_] (r/ok {:route :divert :to #(swap! diverted conj %)}))
   :throw      (fn [_] (throw (ex-info "filter blew up" {})))
   :non-result (fn [_] 42)
   :err        (fn [_] (r/err :dark/refused {}))
   :bad-route  (fn [_] (r/ok {:route :sideways}))})

(defn route
  "Trifecta subject: route a canary shout through the named stub filters."
  [{:keys [fs]}]
  (dissoc (sf/route-shout (mapv (fn [k] [k (stub-filters k)]) fs)
                          {:agent-id "ling-t" :event-type :progress :message canary})
          :to))

(defn- oracle
  "Independent model of the fold."
  [{:keys [fs]}]
  (or (some (fn [k]
              (case k
                :pass       nil
                :drop       {:route :drop :filter k}
                :divert     {:route :divert :filter k}
                :throw      {:route :drop :filter k :cause :shout-filter/threw}
                :non-result {:route :drop :filter k :cause :shout-filter/non-result}
                :err        {:route :drop :filter k :cause :shout-filter/err}
                :bad-route  {:route :drop :filter k :cause :shout-filter/bad-route}))
            fs)
      {:route :pass}))

(def cases
  {:empty         {:fs []}
   :all-pass      {:fs [:pass :pass]}
   :drop          {:fs [:drop]}
   :divert        {:fs [:pass :divert]}
   :first-wins    {:fs [:divert :drop]}
   :throw-drops   {:fs [:pass :throw :divert]}
   :non-result    {:fs [:non-result]}
   :err-drops     {:fs [:err]}
   :bad-route     {:fs [:bad-route :pass]}})

(def gen-input
  (gen/let [fs (gen/vector (gen/elements (keys stub-filters)) 0 6)]
    {:fs fs}))

(defn- fail-open [{:keys [fs] :as in}]
  (route (assoc in :fs (filterv #{:pass :drop :divert} fs))))
(defn- last-wins [{:keys [fs] :as in}]
  (route (assoc in :fs (vec (reverse fs)))))
(defn- always-pass [_] {:route :pass})

(deftrifecta route-shout
  hive-agent.events.shout-filters-test/route
  {:golden-path "test/golden/events/shout-filters-route.edn"
   :cases       cases
   :gen         gen-input
   :pred        (fn [out] (contains? #{:pass :drop :divert} (:route out)))
   :num-tests   200
   :mutations   [["fail open on a broken filter" fail-open]
                 ["last filter wins" last-wins]
                 ["ignore filters" always-pass]]})

(defspec route-matches-oracle 300
  (prop/for-all [in gen-input]
    (= (oracle in) (route in))))

(defspec deciding-filter-stops-the-fold 200
  (prop/for-all [pre  (gen/vector (gen/return :pass) 0 3)
                 post (gen/vector (gen/elements (keys stub-filters)) 0 3)]
    (let [calls (atom [])
          fs    (mapv (fn [k] [k (fn [s] (swap! calls conj k) ((stub-filters k) s))])
                      (concat pre [:drop] post))]
      (sf/route-shout fs {:agent-id "a" :event-type :progress})
      (= (vec (concat pre [:drop])) @calls))))

;; -----------------------------------------------------------------------------
;; Row chain
;; -----------------------------------------------------------------------------

(def row-stubs
  {:opaque (fn [{:keys [attrs]}]
             (r/ok (-> attrs (dissoc :cwd :project-id :task :kanban-task-id)
                       (assoc :task "dark"))))
   :tag    (fn [{:keys [attrs]}] (r/ok (update attrs :tags (fnil conj []) :seen)))
   :throw  (fn [_] (throw (ex-info "row filter blew up" {})))
   :bad    (fn [_] (r/ok "not a map"))})

(def row-in {:status :working :depth 1 :parent "coord" :cwd "/secret/dir"
             :project-id "secret-proj" :task canary :kanban-task-id "kb-1"})

(defn row
  "Trifecta subject: chain the named row stubs over a canary row."
  [{:keys [fs]}]
  (sf/filter-row (mapv (fn [k] [k (row-stubs k)]) fs) "ling-t" row-in))

(def row-cases
  {:identity      {:fs []}
   :opaque        {:fs [:opaque]}
   :chain         {:fs [:tag :opaque :tag]}
   :throw-safe    {:fs [:tag :throw :opaque]}
   :bad-safe      {:fs [:bad]}})

(def gen-row (gen/let [fs (gen/vector (gen/elements (keys row-stubs)) 0 4)] {:fs fs}))

(deftrifecta filter-row
  hive-agent.events.shout-filters-test/row
  {:golden-path "test/golden/events/shout-filters-row.edn"
   :cases       row-cases
   :gen         gen-row
   :pred        map?
   :num-tests   200
   :mutations   [["keep the row on failure" (fn [{:keys [fs]}]
                                              (row {:fs (filterv #{:opaque :tag} fs)}))]
                 ["identity" (fn [_] row-in)]]})

(defspec failed-row-filter-never-leaks-identity 200
  (prop/for-all [in gen-row]
    (let [out (row in)]
      (if (some #{:throw :bad} (:fs in))
        (empty? (select-keys out [:cwd :project-id :task :kanban-task-id :tags]))
        true))))

;; =============================================================================
;; Registry isolation
;; =============================================================================

(defn- isolate [f]
  (let [saved-s (sf/shout-filters) saved-r (sf/row-filters)]
    (try
      (doseq [id (sf/list-shout-filters)] (sf/unregister-shout-filter! id))
      (doseq [id (sf/list-row-filters)] (sf/unregister-row-filter! id))
      (reset! diverted [])
      (f)
      (finally
        (doseq [id (sf/list-shout-filters)] (sf/unregister-shout-filter! id))
        (doseq [id (sf/list-row-filters)] (sf/unregister-row-filter! id))
        (doseq [[id g] saved-s] (sf/register-shout-filter! id g))
        (doseq [[id g] saved-r] (sf/register-row-filter! id g))))))

(use-fixtures :each isolate)

(deftest registries-are-ordered-and-open
  (sf/register-shout-filter! :b (stub-filters :pass))
  (sf/register-shout-filter! :a (stub-filters :drop))
  (is (= [:b :a] (sf/list-shout-filters)))
  (sf/register-shout-filter! :b (stub-filters :drop))
  (is (= [:b :a] (sf/list-shout-filters)) "re-register replaces in place")
  (sf/unregister-shout-filter! :b)
  (is (= [:a] (sf/list-shout-filters)))
  (sf/register-row-filter! :r (row-stubs :tag))
  (is (= [:r] (sf/list-row-filters)))
  (sf/unregister-row-filter! :r)
  (is (= [] (sf/list-row-filters))))

;; =============================================================================
;; Sites
;; =============================================================================

(defn- install! [k] (sf/register-shout-filter! :stub (stub-filters k)))

(defn- canary-in? [x] (boolean (re-find (re-pattern canary) (pr-str x))))

(deftest boundary-helper-routes
  (doseq [[k expect-sent? expect-diverted?] [[:pass true false] [:drop false false]
                                              [:divert false true] [:throw false false]]]
    (testing (name k)
      (reset! diverted [])
      (doseq [id (sf/list-shout-filters)] (sf/unregister-shout-filter! id))
      (install! k)
      (let [sent (atom [])]
        (sf/shout! {:agent-id "ling-t" :event-type :progress :message canary}
                   #(swap! sent conj %))
        (is (= expect-sent? (canary-in? @sent)))
        (is (= expect-diverted? (canary-in? @diverted)))))))

(defn- run-bb!
  "A bb loop whose shout port records into `port`; returns after the run."
  [port]
  (let [loop (bba/make-bb-agentic-loop
              {:agent-id "ling-dark" :task canary :project-id "proj"
               :parent-id "coord-1" :chat-points? false :stall-ms 0
               :shout-fn (fn [a e d] (swap! port conj [a e d]) nil)
               :llm-fn (fn [_ _] {:content (str "done " canary)})})]
    (agentic/start! loop {})
    (agentic/collect-response! loop {:timeout-ms 5000})))

(deftest bb-loop-shout-port-site
  (testing "control: with no filter the canary reaches the port"
    (let [port (atom [])] (run-bb! port) (is (canary-in? @port))))
  (doseq [k [:drop :throw :err :non-result]]
    (testing (str (name k) " keeps every shout off the port")
      (doseq [id (sf/list-shout-filters)] (sf/unregister-shout-filter! id))
      (install! k)
      (let [port (atom [])]
        (run-bb! port)
        (is (empty? @port))
        (is (not (canary-in? @port))))))
  (testing "divert hands the shouts to the filter's target, not the port"
    (doseq [id (sf/list-shout-filters)] (sf/unregister-shout-filter! id))
    (install! :divert)
    (let [port (atom [])]
      (run-bb! port)
      (is (empty? @port))
      (is (canary-in? @diverted))
      (is (every? #(= "ling-dark" (:agent-id %)) @diverted)))))

(defn- fx! [id payload] ((ev/get-fx id) payload))

(deftest fx-sites
  (doseq [[id payload] [[:hivemind/shout {:agent-id "ling-dark" :event-type :progress
                                          :message canary :data {:x 1}}]
                        [:nats/publish-agent-event {:event-type :completed :ling-id "ling-dark"
                                                    :result canary}]
                        [:journal/record-task-result {:task-id "t1" :ling-id "ling-dark"
                                                      :event {:result canary}}]]]
    (testing (str id " divert")
      (reset! diverted [])
      (doseq [f (sf/list-shout-filters)] (sf/unregister-shout-filter! f))
      (install! :divert)
      (fx! id payload)
      (is (= 1 (count @diverted)))
      (is (canary-in? @diverted))
      (is (= "ling-dark" (:agent-id (first @diverted)))))
    (testing (str id " drop and throw route nothing out")
      (doseq [k [:drop :throw]]
        (reset! diverted [])
        (doseq [f (sf/list-shout-filters)] (sf/unregister-shout-filter! f))
        (let [seen (atom [])]
          (sf/register-shout-filter! :spy (fn [s] (swap! seen conj s) (r/ok {:route :pass})))
          (install! k)
          (is (nil? (fx! id payload)))
          (is (= 1 (count @seen)) "the shout went through the fold")
          (is (empty? @diverted)))))))

(deftest eval-target-audit-site
  (let [report! @#'hive-agent.tools.eval-target/shout-report!
        report  {:target :cljw :location canary :ok? true}]
    (install! :divert)
    (report! {:agent-id "ling-dark"} report)
    (is (canary-in? @diverted))
    (doseq [f (sf/list-shout-filters)] (sf/unregister-shout-filter! f))
    (reset! diverted [])
    (install! :throw)
    (is (nil? (report! {:agent-id "ling-dark"} report)))
    (is (empty? @diverted))))

(defn- ask-on [k]
  (doseq [f (sf/list-shout-filters)] (sf/unregister-shout-filter! f))
  (reset! diverted [])
  (when k (install! k))
  (let [asks (atom {}) announced (atom [])
        port {:asks asks :announce! #(swap! announced conj %)}
        id   (ask-port/ask! port {:agent-id "ling-dark" :parent-id "coord"}
                            {:ask-id (str "ask-" (name (or k :none))) :question canary
                             :timeout-ms 50})]
    {:id id :asks @asks :announced @announced}))

(deftest budget-ask-port-site
  (let [{:keys [asks announced]} (ask-on nil)]
    (is (= 1 (count asks)) "control: unfiltered ask is registered")
    (is (canary-in? announced)))
  (doseq [k [:drop :throw :divert]]
    (testing (name k)
      (let [{:keys [id asks announced]} (ask-on k)]
        (is (string? id))
        (is (empty? asks))
        (is (empty? announced))
        (is (= (= k :divert) (canary-in? @diverted)))))))

;; -----------------------------------------------------------------------------
;; Registry row site
;; -----------------------------------------------------------------------------

(defrecord RecordingSpawnStore [rows]
  spawn-store/ISpawnStore
  (add-slave! [_ id attrs] (swap! rows update id merge attrs) id)
  (remove-slave! [_ id] (swap! rows dissoc id) nil)
  (update-slave! [_ id updates] (swap! rows update id merge updates) id)
  (claims-for-slave [_ _] []))

(deftest ling-wave-row-site
  (let [register! @#'hive-agent.swarm.ling-wave/register-member!
        member    {:id "ling-dark" :cwd "/secret/dir" :provider :openrouter
                   :model "m" :project-id "secret-proj"}]
    (testing "control: no row filter writes the row as given"
      (let [store (->RecordingSpawnStore (atom {}))]
        (register! store member "wave-1" "coord")
        (is (= "/secret/dir" (get-in @(:rows store) ["ling-dark" :cwd])))))
    (testing "a row filter rewrites every write"
      (sf/register-row-filter! :stub/opaque (row-stubs :opaque))
      (let [store (->RecordingSpawnStore (atom {}))]
        (register! store member "wave-1" "coord")
        (let [r (get @(:rows store) "ling-dark")]
          (is (some? r))
          (is (not (contains? r :cwd)))
          (is (not (contains? r :project-id)))
          (is (= "dark" (:task r))))))
    (testing "a throwing row filter fails closed to the safe keys"
      (sf/unregister-row-filter! :stub/opaque)
      (sf/register-row-filter! :stub/throw (row-stubs :throw))
      (let [store (->RecordingSpawnStore (atom {}))]
        (register! store member "wave-1" "coord")
        (let [r (get @(:rows store) "ling-dark")]
          (is (not (contains? r :cwd)))
          (is (not (contains? r :project-id)))
          (is (not (contains? r :ling/model))))))))

(deftest edge-proposal-ask-site
  (let [flush! (requiring-resolve 'hive-agent.kg.edge-proposals/flush-proposals!)
        pending @(requiring-resolve 'hive-agent.kg.edge-proposals/pending-proposals)
        proposal {:from canary :to "b" :relation :depends-on :confidence 0.1
                  :evidence "e" :source :file-dependency}]
    (install! :divert)
    (reset! pending [proposal])
    (let [res (flush! {:agent-id "ling-dark"})]
      (is (zero? (:sent-for-review res)) "a diverted ask is not sent")
      (is (canary-in? @diverted))
      (is (= "ling-dark" (:agent-id (first @diverted)))))
    (doseq [f (sf/list-shout-filters)] (sf/unregister-shout-filter! f))
    (reset! diverted [])
    (install! :throw)
    (reset! pending [proposal])
    (is (zero? (:sent-for-review (flush! {:agent-id "ling-dark"}))))
    (is (empty? @diverted))))
