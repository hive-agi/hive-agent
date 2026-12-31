(ns hive-agent.auth.credential-store-test
  "Facets for hive-agent.auth.credential-store: content-hash and
   cached-entry-current? from their contracts, and a golden over a store's
   save/read/wipe cycle in a temp dir with fixture credentials. Sibling keys
   other tools keep in the file must survive."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is]]
            [hive-agent.auth.credential-store :as cs]
            [hive-agent.auth.schema :as as]
            [hive-schemas.test :refer [deftrifecta-from-schema]]
            [hive-test.golden :refer [deftest-golden]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(deftrifecta-from-schema content-hash
  hive-agent.auth.credential-store/content-hash
  {:in  [:cat [:maybe :string]]
   :out [:maybe as/Hex64]
   ;; nil in, nil out; a string hashes to 64 hex chars, stably
   :rel (fn [[s] out] (if (string? s) (= out (cs/content-hash (str s))) (nil? out)))})

(def ^:private StampV
  "Two possible stamps, so an entry and a stamp agree often enough."
  [:map [:mtime [:enum 1 2]] [:size [:enum 7]]])

(deftrifecta-from-schema cached-entry-current?
  hive-agent.auth.credential-store/cached-entry-current?
  {:in              [:cat {:gen/schema [:cat :boolean StampV
                                        [:maybe [:map [:stamp [:maybe StampV]]]]
                                        [:maybe StampV]]
                           :gen/fmap (fn [[match? matching-stamp entry stamp]]
                                       (if match?
                                         [{:stamp matching-stamp} matching-stamp]
                                         [entry stamp]))}
                     [:maybe [:map [:stamp [:maybe StampV]]]] [:maybe StampV]]
   :out             :boolean
   :rel             (fn [[entry stamp] out]
                      (= out (boolean (and entry stamp (= stamp (:stamp entry))))))
   :classify        (fn [_ out] out)
   :classify-domain #{true false}
   :classify-floor  10
   :num-tests       300})

(defn- temp-path []
  (str (Files/createTempDirectory "cs-test" (make-array FileAttribute 0)) "/creds.json"))

(defn- store-cycle
  "Save, read back, re-read through a fresh store, wipe: what each step
   answers and what the file holds."
  []
  (let [path  (temp-path)
        _     (spit path (json/write-str {:otherTool {:keep "me"}}))
        creds {:accessToken "access-fixture" :refreshToken "refresh-fixture" :expiresAt 42}
        s     (cs/file-credential-store {:path path})
        saved (cs/save! s creds)
        read  (cs/read s)
        fresh (cs/read (cs/file-credential-store {:path path}))
        bad   (cs/save! s {:refreshToken "no-access-token"})
        wiped (cs/wipe! s)]
    {:saved      saved
     :read       read
     :fresh-read fresh
     :invalid    (:error bad)
     :wiped      wiped
     :file-after (json/read-str (slurp path) :key-fn keyword)
     :perms      (cs/current-perms path)}))

(deftest-golden save-read-wipe-preserves-sibling-keys
  "test/golden/auth/credential-store-cycle.edn"
  (store-cycle))

(deftest an-absent-file-reads-as-nil
  (is (= {:ok nil} (cs/read (cs/file-credential-store {:path (temp-path)})))))
