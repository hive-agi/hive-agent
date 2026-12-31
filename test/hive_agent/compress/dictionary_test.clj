(ns hive-agent.compress.dictionary-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check :as check]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.compress.dictionary :as dict]
            [hive-agent.compress.tool-output :as output]))

(def fixtures
  [(str/join "\n" (repeat 200 "=== RUN TestImport/should_retain_original_output"))
   (str/join "\n" (repeat 150 "Exception in thread main at some.namespace/File.java:123"))
   (str/join "\n" (repeat 160 "{\"event\":\"completed\",\"status\":\"ok\"}"))
   ""
   (str/join "\n" (map #(str "unique line " %) (range 90)))
   (str/join "\n" (repeat 150 "\u001eHIVE-DICT-0:BODY; marker in source"))
   (str "first\n\n" (str/join "\n" (repeat 120 "a sufficiently long repeated line")) "\n")])

(deftest dictionary-roundtrips-every-fixture
  (doseq [text fixtures]
    (testing (str "fixture of length " (count text))
      (let [encoded (dict/encode text)]
        (is (= text (dict/decode encoded)))
        (is (<= (count encoded) (count text)))))))

(deftest dictionary-roundtrip-property
  (let [line gen/string-alphanumeric
        source (gen/fmap #(str/join "\n" %) (gen/vector line 0 40))
        result (check/quick-check 200
                 (prop/for-all [text source]
                   (let [encoded (dict/encode text)]
                     (and (= text (dict/decode encoded))
                          (<= (count encoded) (count text))))))]
    (is (:pass? result) (pr-str result))))

(deftest repeated-output-actually-compresses-with-dictionary-after-body
  (let [text (first fixtures)
        encoded (dict/encode text)]
    (is (< (count encoded) (count text)))
    (is (str/includes? encoded "TABLE;"))
    (is (< (str/index-of encoded "BODY;") (str/index-of encoded "TABLE;")))))

(deftest selectable-with-live-zone-default-unchanged
  (let [text (first fixtures)
        default (output/compress output/starting-levels "bash" text)
        live (output/compress (assoc output/starting-levels :strategy :live-zone) "bash" text)
        dictionary (output/compress (assoc output/starting-levels :strategy :dictionary) "bash" text)]
    (is (= default live))
    (is (= text (dict/decode (:content dictionary))))
    (is (:compressed? dictionary))
    (is (<= (count (:content dictionary)) (count text)))))
