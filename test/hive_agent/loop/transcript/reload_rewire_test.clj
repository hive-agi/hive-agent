(ns hive-agent.loop.transcript.reload-rewire-test
  "A reload of the transcript handlers must actually rewire the registries.

   `reg-fx` and `reg-event-fx` capture the function VALUE. While the load-time
   registration sat under a `defonce`, a reload loaded the new code and left the
   registry holding the pre-reload closure: the namespace reported as reloaded,
   the vars carried the new arglists, and the running behaviour did not change.
   That cost a whole diagnosis on 2026-09-16,
   because identity was the only signal that disagreed.

   These tests make identity an assertion. They reload the namespace and demand
   that what the registry now holds is what the reloaded namespace defines. Put
   the `defonce` back and both die.

   The same change was made to `hive-agent.events.handlers`, whose registry
   (hive.events.multi) exposes no value reader to assert against.

   Isolation: reloading re-registers into the process-global hive.events
   registries, so the fixture snapshots both and puts them back."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive.events :as ev]
            [hive.events.fx :as fx]
            [hive.events.router :as router]
            [hive-agent.loop.transcript.handlers]))

(def ^:private handlers-ns 'hive-agent.loop.transcript.handlers)

(defn- restore-registries
  [f]
  (let [fx-snapshot    (fx/registry-snapshot)
        event-snapshot (router/registry-snapshot)]
    (try
      (f)
      (finally
        (fx/restore-registry! fx-snapshot)
        (router/restore-registry! event-snapshot)))))

(use-fixtures :once restore-registries)

(defn- current-value
  "The root value the namespace holds for `sym` right now. Resolved rather than
   captured with #', because these handlers are private and because the point
   of the test is what the namespace defines AFTER the reload."
  [sym]
  (some-> (find-ns handlers-ns) (ns-resolve sym) var-get))

(def ^:private fx-sites
  {:transcript-append!       'handle-transcript-append!
   :transcript-ensure-store! 'handle-transcript-ensure-store!
   :transcript-close!        'handle-transcript-close!})

(def ^:private event-sites
  {:transcript/entry-recorded  'handle-entry-recorded
   :transcript/session-started 'handle-session-started
   :transcript/session-ended   'handle-session-ended})

(deftest a-reload-rewires-the-effect-registry
  (let [before (into {} (for [[k _] fx-sites] [k (ev/get-fx k)]))]
    (require handlers-ns :reload)
    (doseq [[k sym] fx-sites]
      (testing (str "fx " k)
        (is (not (identical? (get before k) (ev/get-fx k)))
            "a reload must install the closure it just compiled")
        (is (identical? (current-value sym) (ev/get-fx k))
            "and the registry must hold exactly what the namespace now defines")))))

(deftest a-reload-rewires-the-event-registry
  (let [before (into {} (for [[k _] event-sites] [k (:handler (ev/get-event k))]))]
    (require handlers-ns :reload)
    (doseq [[k sym] event-sites]
      (testing (str "event " k)
        (is (not (identical? (get before k) (:handler (ev/get-event k)))))
        (is (identical? (current-value sym) (:handler (ev/get-event k))))))))

(deftest the-registration-is-reachable-without-a-reload
  (testing "register! stays public and idempotent, so a caller that needs a
            fresh registration can ask for one"
    (let [th-register! (ns-resolve (find-ns handlers-ns) 'register!)]
      (is (some? th-register!))
      (th-register!)
      (doseq [[k sym] fx-sites]
        (is (identical? (current-value sym) (ev/get-fx k)))))))
