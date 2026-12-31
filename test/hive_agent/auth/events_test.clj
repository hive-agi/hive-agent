(ns hive-agent.auth.events-test
  "Facets for hive-agent.auth.events: fx-emit from its contract, and a
   golden over the observer seam (set-observer! routes emissions to a
   recorder, then the previous observer is put back)."
  (:require [clojure.test :refer [deftest is]]
            [hive-agent.auth.events :as ev]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]]
            [hive.events.fx :as ev-fx]))

(deftrifecta-from-schema fx-emit
  hive-agent.auth.events/fx-emit
  {:in  [:cat :keyword :any]
   :out ev/FxEntry
   :rel (fn [[event payload] out] (= out [ev/fx-id {:event event :payload payload}]))})

(defn- observed
  "Emit two events through the registered fx with a recording observer."
  []
  (let [seen (atom [])
        prev (ev/set-observer! #(swap! seen conj %))]
    (try
      (ev/register-fx!)
      (ev-fx/do-fx-seq [(ev/fx-emit :auth.flow/state-entered {:state :listening})
                        (ev/fx-emit :auth.flow/failed {:reason :auth.callback/timeout})])
      @seen
      (finally (ev/set-observer! prev)))))

(deftest-golden the-observer-receives-every-emission
  "test/golden/auth/events-observed.edn"
  (observed))

(deftest registration-is-idempotent
  (is (= ev/fx-id (ev/register-fx!)))
  (is (= ev/fx-id (ev/register-fx!))))
