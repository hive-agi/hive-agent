(ns hive-agent.auth.credential-freshness-test
  "The token cache notices a changed credentials file (OAUTH-CACHE-STALE,
   2026-10-08): after an account switch the file held a new token while the
   process kept serving the old one until `auth invalidate`.

   The file is an in-memory ICredentialFile; no disk, no var redefinition."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.oauth :as oauth]
            [hive-dsl.result :as r]))

(defn- memory-file
  "An ICredentialFile over `state`, an atom {:text s :mtime n}. Counts
   content reads in `reads`."
  [state reads]
  (reify cs/ICredentialFile
    (file-stamp [_ _]
      (when-let [{:keys [text mtime]} @state] {:mtime mtime :size (count text)}))
    (file-content [_ _]
      (swap! reads inc)
      (:text @state))))

(defn- doc [token account]
  (json/write-str {:claudeAiOauth {:accessToken token
                                   :refreshToken (str "rt-" account)
                                   :expiresAt (+ (System/currentTimeMillis) 3600000)
                                   :accountUuid account}}))

(defn- switch-account!
  "What `/login` as another account leaves behind: new content, new mtime."
  [state token account]
  (swap! state (fn [s] {:text (doc token account) :mtime (inc (:mtime s))})))

(deftest a-changed-file-gives-the-next-call-the-new-token
  (let [state (atom {:text (doc "tok-OLD" "acct-a") :mtime 1000})
        reads (atom 0)
        store (cs/file-credential-store {:path "/creds.json" :file-port (memory-file state reads)})
        auth  (oauth/make-authority {:store-fn (constantly store)
                                     :profile-key-fn (constantly "default")
                                     :enrich-fn (fn [_ _] nil)
                                     :refresh-fn (fn [_ _] (throw (ex-info "no refresh expected" {})))})]
    (testing "the first call loads the file once; an unchanged file is served from cache"
      (is (= "tok-OLD" (oauth/access-token auth nil)))
      (is (= "tok-OLD" (oauth/access-token auth nil)))
      (is (= 1 @reads)))
    (testing "the account switch: the very next call uses the new token, no invalidate"
      (switch-account! state "tok-NEW" "acct-b")
      (is (= "tok-NEW" (oauth/access-token auth nil)))
      (is (= "acct-b" (:accountUuid (:ok (cs/read store)))))
      (is (= 2 @reads)))))

(deftest a-touched-file-with-the-same-content-keeps-the-cache
  (let [state (atom {:text (doc "tok-A" "acct-a") :mtime 1000})
        reads (atom 0)
        store (cs/file-credential-store {:path "/creds.json" :file-port (memory-file state reads)})]
    (is (= "tok-A" (:accessToken (:ok (cs/read store)))))
    (swap! state update :mtime inc)
    (is (= "tok-A" (:accessToken (:ok (cs/read store)))))
    (is (= "tok-A" (:accessToken (:ok (cs/read store)))))
    (is (= 2 @reads) "the touch costs one re-read, then the new stamp is cached")))

(deftest a-vanished-file-clears-the-cache
  (let [state (atom {:text (doc "tok-A" "acct-a") :mtime 1000})
        store (cs/file-credential-store {:path "/creds.json" :file-port (memory-file state (atom 0))})]
    (is (some? (:ok (cs/read store))))
    (reset! state nil)
    (is (r/ok? (cs/read store)))
    (is (nil? (:ok (cs/read store))) "a logout is noticed too")))

(deftest the-cache-entry-predicate-is-pure
  (is (cs/cached-entry-current? {:stamp {:mtime 1 :size 2}} {:mtime 1 :size 2}))
  (is (not (cs/cached-entry-current? {:stamp {:mtime 1 :size 2}} {:mtime 2 :size 2})))
  (is (not (cs/cached-entry-current? {:stamp {:mtime 1 :size 2}} nil)))
  (is (not (cs/cached-entry-current? nil {:mtime 1 :size 2}))))
