(ns hive-agent.auth.reload-safety-test
  "A live reload of the auth namespaces must not orphan the process-wide
   authority or credential stores.

   The reload here is real, so it is also process-wide: every protocol in the
   two namespaces is redefined. A test namespace loaded earlier holds a
   `reify` compiled against the OLD interface, and after this test it no
   longer satisfies the protocol it was written for. Under a random order
   that made credential-freshness-test fail 12 assertions whenever it ran
   after this one (CRED-FRESHNESS-FLAKE). The fixture below keeps the reload
   inside this namespace."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.oauth :as oauth]
            [hive-agent.auth.profile :as profile]
            [hive-dsl.result :as r]))

(def ^:private reloaded-namespaces
  "What the test below reloads."
  '[hive-agent.auth.credential-store hive-agent.auth.oauth])

(def ^:private compiled-before-the-reload
  "A file port compiled at load time against the protocol as first loaded,
   exactly like the in-memory ports other test namespaces build."
  (reify cs/ICredentialFile
    (file-stamp [_ _] nil)
    (file-content [_ _] nil)))

(defn- var-roots
  "var -> root value for every interned var of `ns-sym` that has one."
  [ns-sym]
  (into {}
        (keep (fn [[_ ^clojure.lang.Var v]] (when (.hasRoot v) [v (.getRawRoot v)])))
        (ns-interns ns-sym)))

(defn- the-reload-stays-in-this-namespace
  "Fixture: put back every var root the reload replaced, then check that code
   compiled before the reload satisfies the protocol again.

   Restoring the roots puts back the protocol maps, the method fns and the
   record constructors as they were. The singletons the reload rebuilt are
   then stale against the restored protocols, and re-seating stale
   singletons is exactly what `reload-safe` exists for."
  [f]
  (let [roots (into {} (map var-roots) reloaded-namespaces)]
    (try
      (f)
      (finally
        (doseq [[^clojure.lang.Var v root] roots]
          (.bindRoot v root))
        (is (satisfies? cs/ICredentialFile compiled-before-the-reload)
            "a reify compiled before this test must still satisfy the protocol after it")))))

(use-fixtures :each the-reload-stays-in-this-namespace)

(defn- absent-profile []
  (str "reload-safety-test-" (random-uuid)))

(defn- call-after-reload
  "Call the fn now held by var `sym` on `args`. A direct call site compiled
   before the reload inlines the OLD protocol interface and would mask the
   failure a freshly reloaded caller sees."
  [sym & args]
  (apply @(resolve sym) args))

(deftest singletons-survive-a-reload-of-their-protocol-namespaces
  (let [pn         (absent-profile)
        _          (oauth/get-access-token pn)
        old-auth   (oauth/token-authority)
        old-store  (profile/store-for-profile pn)
        old-global (cs/default-store)]
    (require 'hive-agent.auth.credential-store 'hive-agent.auth.oauth :reload)
    (testing "the reload really orphaned the held instances"
      (is (not (satisfies? oauth/ITokenAuthority old-auth)))
      (is (not (satisfies? cs/ICredentialStore old-store)))
      (is (not (satisfies? cs/ICredentialStore old-global)))
      (is (thrown-with-msg? IllegalArgumentException #"No implementation of method: :access-token"
                            (call-after-reload `oauth/access-token old-auth pn))))
    (testing "access-token on the singleton answers instead of throwing"
      (is (nil? (call-after-reload `oauth/access-token (oauth/token-authority) pn)))
      (is (nil? (call-after-reload `oauth/get-access-token pn)))
      (is (nil? (call-after-reload `oauth/reread! pn))))
    (testing "the rebuilt authority keeps its single-flight state"
      (is (identical? (:monitors old-auth) (:monitors (oauth/token-authority))))
      (is (identical? (:last-refresh old-auth) (:last-refresh (oauth/token-authority)))))
    (testing "credential stores are re-seated"
      (is (satisfies? cs/ICredentialStore (profile/store-for-profile pn)))
      (is (r/ok? (call-after-reload `cs/clear! (profile/store-for-profile pn))))
      (is (r/ok? (call-after-reload `cs/clear! (cs/default-store))))
      (is (r/ok? (call-after-reload `oauth/clear-cache! pn))))))
