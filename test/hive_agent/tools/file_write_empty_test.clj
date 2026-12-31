(ns hive-agent.tools.file-write-empty-test
  "an earlier bug report: three file_write calls answered
   {written true bytes 0} and left a 0-byte file: the content argument was
   missing (the reply was cut at the output limit). A missing or empty
   content is refused with an error naming the cause, and nothing is written."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.sandbox.policy :as policy]
            [hive-agent.tools.bridge :as bridge])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir []
  (str (.toRealPath (Files/createTempDirectory "fw-empty" (make-array FileAttribute 0))
                    (make-array java.nio.file.LinkOption 0))))

(defn- call [ctx args]
  (:content (bridge/execute-tool-call ctx {:id "c1" :function {:name "file_write" :arguments args}})))

(deftest an-empty-or-missing-content-is-refused
  ;; The sandboxed tier is driven at its handler: through the bridge a host
  ;; without a sandbox backend (CI has no bwrap) refuses every sandboxed call
  ;; before file_write runs, which would test the backend, not this refusal.
  (doseq [[label run] [["native" (fn [root args] (call (bridge/make-context {:cwd root}) args))]
                       ["sandboxed" (fn [root args]
                                      (pr-str ((requiring-resolve 'hive-agent.tools.sandboxed/sandboxed-file-write)
                                               {:sandbox (policy/resolve-policy true nil root)}
                                               args)))]]
          [args-label args-fn] [["missing" (fn [p] {:file_path p})]
                                ["empty" (fn [p] {:file_path p :content ""})]
                                ["nil" (fn [p] {:file_path p :content nil})]]]
    (testing (str label " / " args-label)
      (let [root (temp-dir)
            path (str root "/out.md")
            out  (run root (args-fn path))]
        (is (not (.exists (io/file path))) "nothing is written")
        (is (str/includes? (str out) "content") out)
        (is (str/includes? (str out) "output limit") "names the likely cause")
        (is (not (str/includes? (str out) "\"written\":true")) out)))))

(deftest a-real-content-is-still-written
  (let [root (temp-dir)
        path (str root "/ok.md")]
    (call (bridge/make-context {:cwd root}) {:file_path path :content "hello"})
    (is (= "hello" (slurp path)))))
