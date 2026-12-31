(ns hive-agent.tools.carto-tools-test
  "First-class carto tools: each translates to the `code` carto call it stands
   for and runs through the bridge's gates and the delegated executor; native
   file_write on existing Clojure source redirects; profiles scope them."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.tools.bridge :as bridge]
            [hive-agent.tools.carto-tools :as ct]
            [hive-agent.tools.catalog :as catalog]
            [hive-agent.tools.definitions :as defs]
            [hive-agent.tools.profiles :as profiles]))

(defn- fixture-file
  "A temp Clojure file holding ns `fixture.core` with forms a and b."
  []
  (let [f (java.io.File/createTempFile "carto-fixture" ".clj")]
    (.deleteOnExit f)
    (spit f "(ns fixture.core)\n\n(defn a [x] (inc x))\n\n(def b 2)\n")
    (.getPath f)))

(defn- call!
  "Run one call of TOOL with ARGS through the bridge, recording what the
   delegated executor and the gates saw."
  [tool args]
  (let [seen (atom {})
        ctx  (assoc (bridge/make-context {:cwd "/work" :agent-id "ling-t"})
                    :grant-refusal (fn [_ t c] (swap! seen assoc :grant [t c]) nil)
                    :guard-decide (fn [_ m] (swap! seen assoc :guard (select-keys m [:tool :input])) nil)
                    :emit-observation nil
                    :resolve-executor (fn [] (fn [t a] (swap! seen assoc :exec [t a])
                                            {:success true :result "ok"})))
        out  (bridge/execute-tool-call ctx {:id "c1" :function {:name tool :arguments args}})]
    (assoc @seen :content (:content out))))

(deftest each-tool-runs-the-carto-verb-it-stands-for
  (let [f (fixture-file)]
    (doseq [[tool args command extra]
            [["read_form"    {:file f :name "a"}                            "carto read-form"   {:qn "fixture.core/a"}]
             ["write_form"   {:file f :name "b" :new_body "(def b 3)"}       "carto write-form"  {:qn "fixture.core/b" :new-body "(def b 3)"}]
             ["insert_form"  {:file f :new_body "(def c 1)" :after "b"}      "carto insert-form" {:after "fixture.core/b"}]
             ["delete_form"  {:file f :name "fixture.core/a"}                "carto delete-form" {:qn "fixture.core/a"}]
             ["ns_edit"      {:file f :op "add-require" :ns "clojure.set" :as "set"} "carto ns-edit" {:op "add-require" :as "set"}]
             ["carto_search" {:query "inc"}                                  "carto search"      {:scope "/work"}]]]
      (testing tool
        (let [{:keys [exec grant guard content]} (call! tool args)
              [t a] exec]
          (is (= "ok" content))
          (is (= "code" t) "dispatched as the code tool")
          (is (= command (:command a)))
          (is (= extra (select-keys a (keys extra))))
          (is (= ["code" command] grant) "the grant gate judged the carto verb")
          (is (= "code" (:tool guard)) "the guard judged the carto call"))))))

(deftest a-missing-argument-answers-the-schema-and-runs-nothing
  (let [{:keys [exec content]} (call! "write_form" {:file "/x.clj" :name "a"})]
    (is (nil? exec))
    (is (str/includes? content "write_form needs new_body"))))

(deftest native-file-write-on-existing-clojure-redirects
  (let [f (fixture-file)
        before (slurp f)
        out (bridge/execute-tool-call
             (assoc (bridge/make-context {:cwd "/work" :agent-id "ling-t"})
                    :grant-refusal (constantly nil) :guard-decide (constantly nil) :emit-observation nil)
             {:id "c2" :function {:name "file_write" :arguments {:file_path f :content "(ns gone)"}}})]
    (is (str/includes? (:content out) "write_form"))
    (is (= before (slurp f)) "nothing was written")
    (testing "new files, non-Clojure files and unparseable files keep the native path"
      (is (nil? (ct/redirect "file_write" {:file_path "/tmp/does-not-exist-xyz.clj"})))
      (is (nil? (ct/redirect "edit" {:file_path (str (io/file "deps.edn"))})))
      (let [bad (java.io.File/createTempFile "bad" ".clj")]
        (.deleteOnExit bad)
        (spit bad "(defn broken [")
        (is (nil? (ct/redirect "file_write" {:file_path (.getPath bad)})))))
    (testing "the host `edit` is redirected the same way"
      (is (str/includes? (ct/redirect "edit" {:file_path f :old_string "a" :new_string "b"}) "insert_form")))))

(deftest schemas-are-offered-only-with-code-and-scoped-by-profile
  (with-redefs [catalog/delegated-schemas
                (fn [] [{:type "function" :function {:name "code" :description "" :parameters {:type "object"}}}])]
    (is (every? (defs/tool-names) ct/tool-names) "offered when the host dispatches code"))
  (with-redefs [catalog/delegated-schemas (fn [] [])]
    (is (not-any? (defs/tool-names) ct/tool-names) "absent without code: they could only fail"))
  (with-redefs [catalog/delegated-schemas
                (fn [] [{:type "function" :function {:name "code" :description "" :parameters {:type "object"}}}])]
    (let [explorer (profiles/preset-tool-names :explorer)
          implementer (profiles/preset-tool-names :implementer)]
      (testing "a read-only role reads and searches but cannot write forms"
        (is (every? explorer ct/read-tools))
        (is (not-any? explorer ct/write-tools)))
      (is (every? implementer ct/tool-names)))))
