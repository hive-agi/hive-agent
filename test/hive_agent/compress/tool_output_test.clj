(ns hive-agent.compress.tool-output-test
  "Live-zone tool-result compression: what it must never rewrite, what it must
   never drop, and that it never makes a result bigger."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.compress.tool-output :as to]))

(def p to/starting-levels)

(defn- build-log []
  (str/join "\n" (concat ["BUILD start"]
                         (repeat 50 "downloading dep")
                         (map #(str "compiling ns " %) (range 200))
                         ["ERROR: foo.clj:12 failed"]
                         (map #(str "line " %) (range 100))
                         ["done"])))

(deftest passthrough-kinds-are-never-rewritten
  (let [src (apply str (repeat 5000 "(defn f [x] x)\n"))]
    (doseq [tool ["read_file" "Read" "grep" "Grep" "glob_files" "Glob"]]
      (let [out (to/compress p tool src)]
        (is (= src (:content out)) tool)
        (is (false? (:compressed? out)))))))

(deftest results-under-the-threshold-are-untouched
  (let [small (str/join "\n" (repeat 10 "same line"))]
    (is (= small (:content (to/compress p "bash" small))))
    (is (= (build-log) (:content (to/compress (assoc p :min-tokens 100000) "bash" (build-log))))
        "the threshold is a parameter, and it decides")))

(deftest a-log-keeps-head-tail-and-every-failure-line
  (let [out   (to/compress p "bash" (build-log))
        lines (str/split-lines (:content out))]
    (is (:compressed? out))
    (is (< (:after-tokens out) (:before-tokens out)))
    (is (= "BUILD start" (first lines)))
    (is (= "done" (last lines)))
    (is (some #{"ERROR: foo.clj:12 failed"} lines) "the anomaly survives the elision")
    (is (some #{"downloading dep  [x50]"} lines) "a repeated run collapses to one counted line")
    (is (some #(re-find #"lines elided" %) lines) "and the elision says so")))

(deftest head-and-tail-are-the-parameters-that-bound-the-output
  (let [small (to/compress (assoc p :head-lines 5 :tail-lines 5) "bash" (build-log))
        large (to/compress (assoc p :head-lines 40 :tail-lines 40) "bash" (build-log))]
    (is (< (:after-tokens small) (:after-tokens large)))))

(deftest query-aware-elision-keeps-lines-the-call-asked-about
  (let [log   (str/join "\n" (map #(str "compiling src/app/mod" % ".clj") (range 300)))
        args  ["grep -n parse src/app/mod150.clj"]
        plain (to/compress p "bash" log args)
        aware (to/compress (assoc p :query-aware? true :query-lines 10) "bash" log args)]
    (is (not (str/includes? (:content plain) "mod150.clj")) "off by default: the line is elided")
    (is (str/includes? (:content aware) "mod150.clj") "on: the line the call named survives")
    (is (< (:after-tokens aware) (:before-tokens aware)) "and the result is still compressed"))
  (testing "no call arguments means no query terms, so nothing extra is kept"
    (is (= (:content (to/compress p "bash" "x\ny" nil))
           (:content (to/compress (assoc p :query-aware? true :query-lines 10) "bash" "x\ny" nil))))))

(deftest the-extended-vocabulary-keeps-a-go-mismatch-line
  (let [out   (str/join "\n" (concat (map #(str "=== RUN   TestTable/case_" %) (range 200))
                                     ["    table_test.go:22: Total() = 705242582, want 5000209878"]
                                     (map #(str "    --- PASS: TestTable/case_" %) (range 200))))
        plain (to/compress p "bash" out)
        wide  (to/compress (assoc p :anomaly-set :extended) "bash" out)]
    (is (not (str/includes? (:content plain) "want 5000209878")) "no default failure word on that line")
    (is (str/includes? (:content wide) "want 5000209878"))
    (is (:compressed? wide))))

(deftest json-keeps-both-ends-the-anomalies-and-a-count
  (let [items (vec (for [i (range 100)] {"id" i "status" (if (= i 57) "failed" "ok")}))
        out   (to/compress p "mcp" (json/write-str {"items" items}))
        kept  (get (json/read-str (:content out)) "items")]
    (is (= :json (:kind out)))
    (is (= [0 1 2 3 4] (map #(get % "id") (take 5 kept))))
    (is (= [95 96 97 98 99] (map #(get % "id") (take-last 5 kept))))
    (is (some #(= 57 (get % "id")) kept) "the failed item is kept")
    (is (some #(= 89 (get % "_elided")) kept) "and the dropped count is stated")))

(deftest a-rewrite-that-is-not-smaller-is-discarded
  (let [unique (str/join "\n" (map #(str "unique line number " %) (range 30)))
        out    (to/compress (assoc p :min-tokens 1 :head-lines 100 :tail-lines 100) "bash" unique)]
    (is (= unique (:content out)))
    (is (false? (:compressed? out)))))

(deftest nil-content-is-an-empty-result-not-a-crash
  (is (= "" (:content (to/compress p "bash" nil)))))
