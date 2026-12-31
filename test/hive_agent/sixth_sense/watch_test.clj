;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)
(ns hive-agent.sixth-sense.watch-test
  "`ss monitor`: the pure line/step/command core, the tail loop over stub
   ports (no with-redefs, no file system), the verb over a stub sense port,
   and one real snapshot file read read-only."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.sixth-sense.core :as core]
            [hive-agent.sixth-sense.log :as slog]
            [hive-agent.sixth-sense.mcp-tool :as tool]
            [hive-agent.sixth-sense.store :as store]
            [hive-agent.sixth-sense.watch :as watch]))

(defn- sense [id cls agent project text at]
  {:sense/id id :sense/class cls :sense/agent agent :sense/parent "root"
   :sense/project project :sense/text text :sense/at at})

(def s-blocked (sense "a" :sense/blocked "child" "p" "Where is\nthe   worktree?" 1000))
(def s-done    (sense "b" :sense/completed "other" nil "done" 2000))
(def s-other   (sense "c" :sense/blocked "x" "q" "elsewhere" 3000))

(defn- log-of [& senses] (reduce slog/append (slog/empty-log "e1") senses))

(deftrifecta format-line
  hive-agent.sixth-sense.watch/format-line
  {:golden-path "test/golden/ss-watch-format-line.edn"
   :cases {:with-project s-blocked
           :no-project   s-done}
   :gen (gen/elements [s-blocked s-done s-other])
   :pred #(and (string? %) (not (str/includes? % "\n")))
   :num-tests 30
   :mutations [["keeps newlines" (fn [s] (str (:sense/text s) "\n"))]
               ["empty line" (fn [_] "")]]})

(deftrifecta parse-args
  hive-agent.sixth-sense.watch/parse-args
  {:golden-path "test/golden/ss-watch-parse-args.edn"
   :cases {:empty   []
           :full    ["--path" "/tmp/s.edn" "--parent" "root" "--projects" "a,b"
                     "--classes" "blocked,ask" "--from-start" "--interval-ms" "250"]
           :bad     ["--bogus" "x"]
           :missing ["--parent"]}
   :gen (gen/elements [[] ["--from-start"] ["--parent" "p"] ["--nope" "1"] ["--interval-ms" "0"]])
   :pred #(and (map? %) (or (contains? % :error) (contains? % :receptor)))
   :num-tests 30
   :mutations [["never errors" (fn [_] {:receptor {}})]
               ["not a map" (fn [_] nil)]]})

(deftest format-line-is-one-flat-line
  (is (= "1970-01-01T00:00:01Z blocked child [p] Where is the worktree?" (watch/format-line s-blocked)))
  (is (= "1970-01-01T00:00:02Z completed other done" (watch/format-line s-done)))
  (let [long-text (watch/format-line (assoc s-done :sense/text (apply str (repeat 1000 "x"))))]
    (is (< (count long-text) (+ 100 watch/max-text-chars)))
    (is (str/ends-with? long-text "..."))))

(deftest step-starts-at-head-then-prints-only-new-matching-senses
  (let [receptor (core/->receptor {"parent" "root" "projects" ["p"]})
        st0      (watch/initial-state false)
        {st1 :state l1 :lines} (watch/step {:log (log-of s-blocked)} st0 receptor)
        {st2 :state l2 :lines} (watch/step {:log (log-of s-blocked)} st1 receptor)
        {st3 :state l3 :lines} (watch/step {:log (log-of s-blocked s-other s-done)} st2 receptor)]
    (is (= [] l1) "the first snapshot only positions the cursor at the head")
    (is (= [] l2))
    (is (= [] l3) "other-project and no-project senses are skipped, never printed")
    (is (= 3 (:cursor st3)) "the cursor still advanced past the senses the receptor hid")
    (let [{l4 :lines} (watch/step {:log (log-of s-blocked s-other s-done
                                                (sense "d" :sense/blocked "child" "p" "again" 5000))}
                                  st3 receptor)]
      (is (= ["1970-01-01T00:00:05Z blocked child [p] again"] l4)))))

(deftest step-from-start-replays-and-handles-reset-and-damage
  (let [open (core/->receptor {})
        {st :state l :lines} (watch/step {:log (log-of s-blocked s-done)} (watch/initial-state true) open)]
    (is (= 2 (count l)) "from-start prints the retained log")
    (is (= [] (:lines (watch/step {:log (log-of s-blocked s-done)} st open))) "consume-once for this watcher")
    (testing "a new epoch is a new log: read from its start"
      (let [fresh (assoc (log-of s-done) :epoch "e2")]
        (is (= 1 (count (:lines (watch/step {:log fresh} st open)))))))
    (testing "nil or malformed snapshots change nothing"
      (doseq [snap [nil {} {:log {:entries "x"}} "junk"]]
        (is (= {:state st :lines []} (watch/step snap st open)))))))

(deftest tail-loop-polls-through-ports-and-survives-a-failed-load
  (let [snaps   (atom [{:log (log-of s-blocked)}
                       :boom
                       {:log (log-of s-blocked s-done)}
                       {:log (log-of s-blocked s-done)}])
        emitted (atom [])
        sleeps  (atom [])
        polls   (atom 0)
        ports   {:load!     (fn [] (let [s (first @snaps)]
                                      (swap! snaps rest)
                                      (when (= :boom s) (throw (Exception. "torn read")))
                                      s))
                 :emit!     #(swap! emitted conj %)
                 :sleep!    #(swap! sleeps conj %)
                 :continue? #(< (swap! polls inc) 4)}
        final   (watch/tail! ports (core/->receptor {"parent" "root"}) false 7)]
    (is (= ["1970-01-01T00:00:02Z completed other done"] @emitted))
    (is (= [7 7 7] @sleeps))
    (is (= 2 (:cursor final)))))

(deftest monitor-command-quotes-and-projects-the-receptor
  (is (= "bb -cp '/w/hive-agent/bb' -m hive-agent.ss-monitor --path '/h/ss.edn' --parent 'root' --projects 'a,b' --classes 'ask,blocked'"
         (watch/monitor-command {:root "/w/hive-agent" :path "/h/ss.edn"
                                 :receptor {:parent "root" :projects ["a" "b"]
                                            :classes #{:sense/blocked :sense/ask}}})))
  (is (= "bb -m hive-agent.ss-monitor --path '/h/it'\\''s.edn'"
         (watch/monitor-command {:path "/h/it's.edn" :receptor nil})))
  (is (= "bb -m hive-agent.ss-monitor --path '/h/ss.edn' --text 'push it'"
         (watch/monitor-command {:path "/h/ss.edn" :receptor {:text "push it"}}))))

(deftest monitor-command-starts-no-jvm
  (doseq [spec [{:root "/w/hive-agent" :path "/h/ss.edn" :receptor {:parent "root"}}
                {:path "/h/ss.edn" :receptor nil}]]
    (let [cmd (watch/monitor-command spec)]
      (is (str/starts-with? cmd "bb ") "a babashka process")
      (is (not (re-find #"\bclojure\b|\bjava\b|-M\b" cmd)) "no clojure CLI, no JVM")
      (is (str/includes? cmd (str "-m " watch/bb-entrypoint))))))

(deftest monitor-command-round-trips-through-parse-args
  (let [receptor {:parent "root" :projects ["a" "b"] :classes #{:sense/blocked}}
        cmd      (watch/monitor-command {:path "/h/ss.edn" :receptor receptor})
        argv     (->> (str/split cmd #" --") rest (mapcat #(let [[f v] (str/split % #" " 2)]
                                                              [(str "--" f) (str/replace v "'" "")])))
        parsed   (watch/parse-args argv)]
    (is (= "/h/ss.edn" (:path parsed)))
    (is (= {:receptor/parent "root" :receptor/projects #{"a" "b"} :receptor/classes #{:sense/blocked}}
           (:receptor parsed)))))

(deftest ss-monitor-verb-answers-a-command-and-consumes-nothing
  (let [drains (atom 0)
        port   {:drain!  (fn [_] (swap! drains inc) {:senses [] :cursor 0})
                :status  (fn [] {:snapshot {:path "/h/ss.edn" :attached true}})
                :receptor (fn [_] nil)}
        body   (json/read-str (:text (tool/handle-ss port {:command "ss monitor" :parent "root"
                                                           :projects ["p"] :classes ["blocked"]
                                                           :_caller_id "coord"})))]
    (is (str/includes? (get body "command") "-m hive-agent.ss-monitor --path '/h/ss.edn' --parent 'root' --projects 'p' --classes 'blocked'"))
    (is (= {"parent" "root" "projects" ["p"] "classes" ["blocked"]} (get body "receptor")))
    (is (= "/h/ss.edn" (get body "snapshot")))
    (is (zero? @drains) "answering a command drains nothing")
    (testing "text narrows the command and is echoed in the receptor"
      (let [b (json/read-str (:text (tool/handle-ss port {:command "monitor" :parent "root" :text " push "
                                                          :_caller_id "coord"})))]
        (is (str/includes? (get b "command") "--text 'push'"))
        (is (= "push" (get-in b ["receptor" "text"])))))
    (testing "no receptor named: the caller's own lings"
      (let [b (json/read-str (:text (tool/handle-ss port {:command "monitor" :_caller_id "coord"})))]
        (is (str/includes? (get b "command") "--parent 'coord'"))))
    (testing "advertised like every verb"
      (is (some #{"monitor"} (map :verb tool/verbs)))
      (is (str/includes? (:text (tool/help-answer)) "ss monitor [parent] [agents] [projects] [classes]")))))

(deftest watcher-reads-a-real-snapshot-without_writing_it
  (let [f (java.io.File/createTempFile "ss-watch" ".edn")
        st (store/edn-file-store (.getPath f))]
    (try
      (store/save-snapshot! st (store/snapshot (log-of s-blocked s-done) {"coordinator" 2}))
      (let [before (slurp f)
            mtime  (.lastModified f)
            emitted (atom [])
            polls   (atom 0)]
        (watch/tail! {:load! #(store/load-snapshot st) :emit! #(swap! emitted conj %)
                      :sleep! (fn [_]) :continue? #(< (swap! polls inc) 2)}
                     (core/->receptor {}) true 1)
        (is (= 2 (count @emitted)))
        (is (= before (slurp f)))
        (is (= mtime (.lastModified f))))
      (finally (io/delete-file f true)))))

(deftest a-watcher-that-cannot-read-the-snapshot-gives-up
  (let [polls  (atom 0)
        ports  {:load!      (fn [] (swap! polls inc) nil)
                :emit!      (fn [_])
                :sleep!     (fn [_])
                :continue?  (constantly true)
                :max-misses 3}
        final  (watch/tail! ports (core/->receptor {}) false 1)]
    (is (= 3 @polls) "stops after max-misses consecutive unreadable polls")
    (is (= :snapshot-unreadable (:failed final))))
  (testing "a readable poll resets the count"
    (let [snaps (atom [nil nil (store/snapshot (log-of s-blocked) {}) nil nil nil])
          ports {:load!      (fn [] (let [s (first @snaps)] (swap! snaps rest) s))
                 :emit!      (fn [_]) :sleep! (fn [_])
                 :continue?  (fn [] (boolean (seq @snaps)))
                 :max-misses 3}
          final (watch/tail! ports (core/->receptor {}) false 1)]
      (is (= :snapshot-unreadable (:failed final)))
      (is (empty? @snaps)))))

(deftest main-exit-code-is-non-zero-on-failure
  (is (= 0 (watch/exit-code {:cursor 3})))
  (is (= 1 (watch/exit-code {:failed :snapshot-unreadable}))))
