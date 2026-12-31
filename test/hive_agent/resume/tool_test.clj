(ns hive-agent.resume.tool-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-agent.resume.run :as run]
            [hive-agent.resume.sections :as sections]
            [hive-agent.resume.tool :as tool]))

(use-fixtures :each (fn [t] (sections/clear!) (t) (sections/clear!) (tool/retract!)))

(deftest contribution-declares-the-four-params
  (let [spec (get tool/contribution "resume")]
    (is (= #{"parent" "plan" "budget" "format"} (set (keys (:params spec)))))
    (is (fn? (:handler spec)))
    (is (string? (:description spec)))))

(deftest contribute-registers-a-leaf-of-project
  (is (= ["resume"] (tool/contribute!)))
  (let [spec (get (addon-cmds/get-commands "project") "resume")]
    (is (= :hive-agent.resume (:addon spec)))
    (is (= 4 (count (:params spec)))))
  (tool/retract!)
  (is (nil? (get (addon-cmds/get-commands "project") "resume"))))

(deftest no-section-answers-the-header
  (let [res (tool/handle-resume {"parent" "coordinator:ac1e1fda" "plan" "p-1" "format" "edn"})
        r   (edn/read-string (:text res))]
    (is (not (:isError res)))
    (is (= "coordinator:ac1e1fda" (:resume/parent r)))
    (is (= "p-1" (:plan r)))
    (is (= 9000 (:budget r)))
    (is (string? (:at r)))
    (is (= {:set? :unknown} (:receptor r)))
    (is (= [] (:unavailable r)))
    (is (pos? (:chars r))))
  (testing "text format: the header lines, chars equal to the text"
    (let [{:keys [text]} (tool/handle-resume {:parent "c:1" :budget "4000"})]
      (is (str/starts-with? text "resume parent=c:1"))
      (is (str/includes? text "budget=4000"))
      (is (str/includes? text (str "chars=" (count text)))))))

(deftest bad-budget-is-refused
  (doseq [b ["lots" -5 0 "-3" 1.5]]
    (let [res (tool/handle-resume {:parent "c:1" :budget b})]
      (is (:isError res) (pr-str b))
      (is (str/includes? (:text res) "budget must be a positive whole number") (pr-str b))))
  (let [res (tool/handle-resume {:parent "c:1" :format "yaml"})]
    (is (:isError res))
    (is (str/includes? (:text res) "format must be text or edn"))))

(deftest registered-sections-fold-into-the-report
  (sections/register-section! {:id :fake :provides {:fake {}}
                               :read (fn [ctx] {:fake [{:agent (:parent ctx)}]})})
  (sections/register-section! {:id :broken :provides {:broken {}}
                               :read (fn [_] (throw (ex-info "no reader" {})))})
  (let [r (edn/read-string (:text (tool/handle-resume {:parent "c:9" :format "edn"})))]
    (is (= [{:agent "c:9"}] (:fake r)))
    ;; decision point 2: the reason is the exception class and message
    (is (= [{:section :broken :reason "ExceptionInfo: no reader"}] (:unavailable r)))))

(deftest no-parent-is-a-refusal-naming-the-parameter
  (doseq [p [{} nil {:parent "  "} {:plan "p-1"}]]
    (let [res (tool/handle-resume p)]
      (is (:isError res) (pr-str p))
      (is (str/includes? (:text res) "parent is required") (pr-str p)))))

(deftest help-runs-no-read
  (let [calls (atom 0)]
    (sections/register-section! {:id :rec :provides {:rec {}}
                                 :read (fn [_] (swap! calls inc) {:rec []})})
    (let [res (tool/handle-resume {"parent" "help"})]
      (is (not (:isError res)))
      (is (str/includes? (:text res) "project resume parent=<coordinator id>")))
    (is (zero? @calls) "help never calls a section")))

(deftest unparsable-params-are-refused-never-thrown
  (doseq [p [{:parent "c:1" :budget "99999999999999999999"}
             {:parent "c:1" :format 5}
             {:parent "c:1" :budget {:a 1}}
             {:parent "c:1" :format ["edn"]}]]
    (let [res (tool/handle-resume p)]
      (is (map? res) (pr-str p))
      (is (:isError res) (pr-str p))
      (is (re-find #"budget must be|format must be" (:text res)) (pr-str p)))))

(deftest retract-clears-the-registry-and-the-in-flight-atom
  (let [stop (java.util.concurrent.CountDownLatch. 1)]
    (try
      (sections/register-section! {:id :stuck :provides {:stuck {}} :timeout-ms 50
                                   :read (fn [_]
                                           (loop []
                                             (when-not (try (.await stop 10 java.util.concurrent.TimeUnit/MILLISECONDS)
                                                            (catch InterruptedException _ false))
                                               (recur)))
                                           {:stuck []})})
      (tool/handle-resume {:parent "c:1"})
      (is (= #{:stuck} (run/in-flight-ids)))
      (tool/retract!)
      (is (empty? (sections/sections)))
      (is (empty? (run/in-flight-ids)))
      (finally (.countDown stop)))))
