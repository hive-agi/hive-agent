(ns hive-agent.context.primer-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.context.primer :as primer]
            [hive-agent.loop.bb-agentic :as bb-agentic]))

(def all-tools
  ["read_form" "carto_search" "write_form" "insert_form" "delete_form" "ns_edit"
   "read_file" "grep" "glob_files" "git" "clojure_eval" "code" "project" "memory"
   "request_turns" "bash"])

(defn- mem [entries hubs]
  (primer/memory-source (fn [& kvs] (if (some #{["ling-primer"]} kvs) entries hubs))))

(deftest the-default-memory-query-resolves-to-a-live-fn
  (testing "the host query the primer reads is a real var on this classpath; a missing one fails here, not silently in production"
    (is (= 'hive-mcp.vectordb.facade/query-entries primer/memory-query-sym))
    (is (= :resolved (:status primer/memory-backend)) (pr-str (dissoc primer/memory-backend :fn)))
    (is (fn? (:fn primer/memory-backend))))
  (testing "an unknown symbol is reported, never thrown"
    (let [r (primer/resolve-memory-query 'hive-mcp.chroma/query-entries)]
      (is (= :unresolved (:status r)))
      (is (string? (:error r)))))
  (is (= :resolved (:memory-backend (primer/build {:sources [primer/floor]})))))

(defn- sha256 [^String s]
  (let [d (.digest (java.security.MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) d))))

(defn- seeded [id skill content seeded-text]
  {:id id :content content
   :tags ["seed-pack" "scope:global" (str "skill:" skill) (str "seed-hash:" (sha256 seeded-text))]})

(deftest seeded-skill-entries-reach-the-primer
  (let [pack  (primer/skill-pack-source
               (fn [] {:pack/skills [{:skill/name "carto-editing" :skill/primer "Shipped carto line."}
                                     {:skill/name "guards" :skill/primer "Shipped guards line."}]}))
        body  "# Carto editing\n\nUse read_form."
        q     (fn [& {:keys [tags]}]
                (case (first tags)
                  "seed-pack" [(seeded "seed-hive-carto-editing" "carto-editing"
                                       "# Carto editing\n\nOperator: always read_form before write_form." body)
                               (seeded "seed-hive-guards" "guards" "# Guards\n\nUntouched." "# Guards\n\nUntouched.")
                               {:id "seed-hive-memory-map" :content "hub" :tags ["seed-pack" "memory-map" "hub"]}]
                  []))
        p     (primer/build {:project-id "seeded-skill-test" :tool-names all-tools
                             :sources [(primer/memory-source q) pack primer/floor]})]
    (testing "an operator-edited seeded entry (no ling-primer tag) replaces the shipped line"
      (is (str/includes? (:text p) "Operator: always read_form before write_form."))
      (is (not (str/includes? (:text p) "Shipped carto line.")))
      (is (some #{"seed-hive-carto-editing"} (:memory-ids p))))
    (testing "an untouched seeded entry leaves the shipped primer line standing"
      (is (str/includes? (:text p) "Shipped guards line.")))
    (testing "the seed's hub is named"
      (is (str/includes? (:text p) "seed-hive-memory-map")))))

(deftest the-floor-carries-the-rules-and-the-carto-tools
  (let [{:keys [text tokens version sources]} (primer/build {:tool-names all-tools :sources [primer/floor]})]
    (is (<= tokens 600))
    (is (str/starts-with? version "primer/v1-"))
    (is (= [:floor] sources))
    (doseq [s ["read_form" "write_form" "carto_search" "port=" "7910" "cider spawn" "git tool" "CI gates"]]
      (is (str/includes? text s) s))))

(deftest sources-in-order-memory-then-pack-on-the-floor
  (let [p (primer/build {:tool-names all-tools
                         :sources [(mem [{:id "m1" :content "x\nprimer: Read the card first." :tags ["tool:project"]}]
                                        [{:id "hub-1"}])
                                   (primer/skill-pack-source
                                    (fn [] {:pack/skills [{:skill/name "guards" :skill/primer "Guards name the tool to use."}]}))
                                   primer/floor]})]
    (is (= [:floor :memory :skill-pack] (:sources p)))
    (is (= ["m1" "hub-1"] (:memory-ids p)) "the ling records which memory it got")
    (is (< (str/index-of (:text p) "Read the card first.")
           (str/index-of (:text p) "Guards name the tool")))))

(defn- recording-query [calls entries]
  (fn [& {:keys [tags] :as opts}]
    (swap! calls conj opts)
    (if (= ["ling-primer"] tags) entries [])))

(deftest a-ling-of-a-child-project-reads-its-ancestors-lines
  (let [calls (atom [])
        lines (primer/read-memory-lines
               (recording-query calls [{:id "1" :project-id "global" :content "primer: Global line."}
                                       {:id "2" :project-id "parent" :content "primer: Parent line."}
                                       {:id "3" :project-id "child"  :content "primer: Child line."}])
               ["child" "parent" "global"])]
    (is (= ["Child line." "Parent line." "Global line."] (map :text lines))
        "the nearest scope speaks first")
    (is (= [["child" "parent" "global"] ["child" "parent" "global"]]
           (keep :project-ids @calls))
        "conventions and hubs are read from every visible scope")
    (is (every? #(not (contains? % :project-id)) @calls)
        "no query is narrowed to the ling's own project"))
  (testing "a project's scopes start with itself and end with global; no project sees global only"
    (is (= "solo-project" (first (primer/visible-scopes "solo-project"))))
    (is (= "global" (last (primer/visible-scopes "solo-project"))))
    (is (= ["global"] (primer/visible-scopes nil)))))

(deftest a-line-for-a-kind-of-task-reaches-only-that-kind
  (let [src  (mem [{:id "1" :content "primer: For every task."}
                   {:id "2" :content "primer: For a review." :tags ["ling-primer" "task:review"]}
                   {:id "3" :content "primer: For a change." :tags ["ling-primer" "task:change"]}] [])
        text (fn [kinds] (:text (primer/build {:project-id "kinds-test" :tool-names all-tools
                                               :kinds kinds :sources [src primer/floor]})))]
    (testing "the lines of the task's kind, ahead of the lines for every kind"
      (let [t (text #{"review"})]
        (is (str/includes? t "For a review."))
        (is (not (str/includes? t "For a change.")))
        (is (< (str/index-of t "For a review.") (str/index-of t "For every task.")))))
    (testing "a task of no known kind gets the general lines only"
      (doseq [t [(text nil) (text #{}) (text #{"unheard-of"})]]
        (is (str/includes? t "For every task."))
        (is (not (str/includes? t "For a review.")))
        (is (not (str/includes? t "For a change.")))))
    (is (= ["review"] (:kinds (primer/build {:kinds #{"review"} :sources [primer/floor]})))
        "the primer says which kinds it was built for")))

(deftest a-card-names-the-kind-of-its-task
  (let [read-card (fn [id] (when (= "card-1" id) {:id id :tags ["kanban" "todo" "task:review" "task:measure"]}))]
    (is (= #{"review" "measure"} (primer/card-kinds "card-1" read-card 1000)))
    (is (= #{} (primer/card-kinds "gone" read-card 1000)))
    (is (= #{} (primer/card-kinds nil read-card 1000)))
    (is (= #{} (primer/card-kinds "card-1" nil 1000))))
  (testing "a slow or dead store answers no kind, and in time"
    (let [t0 (System/currentTimeMillis)]
      (is (= #{} (primer/card-kinds "card-1" (fn [_] (Thread/sleep 5000) {:tags ["task:review"]}) 100)))
      (is (< (- (System/currentTimeMillis) t0) 3000)))
    (is (= #{} (primer/card-kinds "card-1" (fn [_] (throw (ex-info "store down" {}))) 1000)))))

(deftest a-slow-or-dead-memory-store-never-blocks-the-spawn
  (let [slow (primer/memory-source (fn [& _] (Thread/sleep 3000) []))
        t0 (System/currentTimeMillis)
        p (primer/build {:tool-names all-tools :timeout-ms 200
                         :sources [slow (primer/skill-pack-source (fn [] {:pack/skills [{:skill/name "t" :skill/primer "Pack line."}]}))
                                   primer/floor]})]
    (is (< (- (System/currentTimeMillis) t0) 2000))
    (is (str/includes? (:text p) "Pack line.") "the shipped pack still primes")
    (is (str/includes? (:text p) "7910") "the floor is always there"))
  (let [boom (primer/memory-source (fn [& _] (throw (ex-info "milvus/read-incomplete" {}))))]
    (is (= [:floor] (:sources (primer/build {:project-id "never-read" :sources [boom primer/floor]})))
        "nothing cached for this project: the floor alone")
    (primer/build {:project-id "cached" :sources [(mem [{:id "m9" :content "primer: Cached line."}] []) primer/floor]})
    (is (str/includes? (:text (primer/build {:project-id "cached" :sources [boom primer/floor]}))
                       "Cached line.")
        "a dead store answers the project's last good memory lines")))

(deftest only-tools-the-ling-holds-are-named
  (let [ro (:text (primer/build {:tool-names ["read_form" "carto_search" "read_file" "grep"] :sources [primer/floor]}))]
    (is (str/includes? ro "read_form"))
    (is (not (str/includes? ro "write_form")) "a read-only ling sees no write verbs")
    (is (not (str/includes? ro "clojure_eval")))))

(deftest the-turns-line-teaches-the-plea-and-borrowing
  (let [text (:text (primer/build {:tool-names ["request_turns"] :sources [primer/floor]}))]
    (doseq [s ["request_turns" "turns, minutes, reason, progress" "plea to your supervisor"
               "keep working" "later turn" "borrow_from=parent or sibling id"]]
      (is (str/includes? text s) s))
    (is (not (str/includes? text "plan-to-kanban")) "a ling with no swarm is not told to split"))
  (is (not (str/includes? (:text (primer/build {:tool-names ["read_form"] :sources [primer/floor]})) "borrow_from"))
      "a ling without request_turns is not told to plead or borrow"))

(deftest only-a-ling-holding-swarm-and-project-is-taught-to-split
  (let [text   (fn [tools] (:text (primer/build {:tool-names tools :sources [primer/floor]})))
        split? (fn [tools] (str/includes? (text tools) "plan-to-kanban"))]
    (testing "both tools, never one of them"
      (is (split? ["swarm" "project"]))
      (is (not (split? ["swarm"])))
      (is (not (split? ["project"])))
      (is (not (split? all-tools))))
    (testing "the line says when, how, the bounds, and what the ling owes its children"
      (let [t (text ["swarm" "project"])]
        (doseq [s ["more than one step" "more than the lease covers" "type=plan memory"
                   "one helper ling per card" "max 6 live, depth 3" "only lead-* ids convert"
                   "Shout the plan id up" "Collect every child before you end or park"
                   "PLEAS" "swarm ss reply"]]
          (is (str/includes? t s) s)))))
  (testing "a line needing no tools together is judged by :tools alone, and nil tool names keep every line"
    (is (primer/relevant? #{"a"} {:tools #{"a" "b"}}))
    (is (not (primer/relevant? #{"a"} {:tools #{"a" "b"} :all-tools #{"a" "b"}})))
    (is (primer/relevant? nil {:tools #{"a"} :all-tools #{"a" "b"}}))))

(deftest the-budget-holds
  (let [noise (mem (for [i (range 50)] {:id (str "n" i) :content (str "primer: line " i " " (apply str (repeat 80 "x")))}) [])
        p (primer/build {:tool-names all-tools :budget-tokens 600 :sources [noise primer/floor]})]
    (is (<= (:tokens p) 600))
    (is (str/includes? (:text p) "7910") "floor lines are never cut for memory lines")))

(deftest a-skill-md-is-read-through-propolis-skills
  (testing "metadata.hive-primer is the primer line, the nested map a flat reader missed"
    (is (= {:skill/name "tools-tour" :skill/primer "Use carto."
            :skill/description "Tour." :skill/problems []}
           (primer/read-skill "---\nname: tools-tour\ndescription: Tour.\nmetadata:\n  hive-primer: \"Use carto.\"\n---\n# x" "tools-tour"))))
  (testing "the Agent Skills spec judges it: a bad name, a wrong directory and unknown fields are problems"
    (let [s (primer/read-skill "---\nname: Tools_Tour\ndescription: Tour.\nprimer: old style\n---\n# x" "tools-tour")]
      (is (seq (:skill/problems s)))
      (is (some #(str/includes? % "primer") (:skill/problems s)) (pr-str (:skill/problems s)))))
  (testing "unreadable frontmatter is a problem, never a throw"
    (is (seq (:skill/problems (primer/read-skill "no frontmatter" nil))))
    (is (seq (:skill/problems (primer/read-skill "---\nname: [a, {b: c}]\n---\n" nil)))))
  (testing "read-pack leaves out a skill that breaks the spec or names another skill"
    (let [files {"hive-mcp/seed-pack.edn" "{:pack/version \"9\" :pack/skills [{:skill/name \"ok\" :skill/path \"p/skills/ok/SKILL.md\"} {:skill/name \"bad\" :skill/path \"p/skills/bad/SKILL.md\"} {:skill/name \"other\" :skill/path \"p/skills/other/SKILL.md\"}]}"
                 "p/skills/ok/SKILL.md"    "---\nname: ok\ndescription: Fine.\nmetadata:\n  hive-primer: \"Ok line.\"\n---\n"
                 "p/skills/bad/SKILL.md"   "---\nname: bad\n---\n"
                 "p/skills/other/SKILL.md" "---\nname: ok\ndescription: Wrong dir.\n---\n"}
          tmp   (doto (java.io.File/createTempFile "primer-pack" "") .delete .mkdirs)
          rf    (fn [p] (when-let [t (files p)]
                          (let [f (java.io.File. tmp (str p))]
                            (.mkdirs (.getParentFile f)) (spit f t) (.toURL f))))]
      (is (= {:pack/version "9"
              :pack/skills [{:skill/name "ok" :skill/primer "Ok line." :skill/description "Fine."}]}
             (primer/read-pack rf))))))

(def ^:private shipped-primer-text
  "The primer a ling with every tool gets from the shipped pack and the floor:
   hive-mcp staging b129dc8c resources (test/resources/primer_fixture), as the
   host's hive-mcp.memory.seed.pack/load-pack reads them. Pinned BEFORE the
   reader moved to propolis.skills."
  "primer_fixture/shipped-pack-primer.txt")

(deftest the-shipped-pack-primes-the-same-text-through-propolis
  (let [root   (java.io.File. "test/resources/primer_fixture")
        rf     (fn [p] (let [f (java.io.File. root (str p))] (when (.isFile f) (.toURL f))))
        pinned (str/trim (slurp (java.io.File. "test/resources" shipped-primer-text)))
        pack   (primer/read-pack rf)
        p      (primer/build {:tool-names all-tools
                              :sources [(primer/skill-pack-source (constantly pack)) primer/floor]})]
    (is (= 8 (count (:pack/skills pack))) "every shipped skill passes the spec")
    (is (every? :skill/primer (:pack/skills pack)) "every shipped skill has its hive-primer line")
    (is (= pinned (:text p)) "the classpath fallback primes exactly what the host's load-pack primes")
    (is (= "primer/v1-16baaecc" (:version p)))
    (testing "every shipped pack line still fits beside the floor"
      (is (<= (:tokens p) primer/default-budget-tokens))
      (is (every? #(str/includes? (:text p) (:skill/primer %)) (:pack/skills pack))))
    (testing "a ling that can split holds the budget too, its floor never cut"
      (let [s (primer/build {:tool-names (conj all-tools "swarm")
                             :sources [(primer/skill-pack-source (constantly pack)) primer/floor]})]
        (is (<= (:tokens s) primer/default-budget-tokens))
        (is (every? #(str/includes? (:text s) (:text %)) primer/floor-lines))))))

(deftest a-spawn-sends-the-primer-first
  (testing "on by default, appended to the system message, versioned in its metadata"
    (let [m (bb-agentic/with-primer nil (primer/for-spawn {:tool-primer nil} ["read_form"]))]
      (is (= "system" (:role m)))
      (is (str/includes? (:content m) "Hive tool primer"))
      (is (str/starts-with? (:primer/version (meta m)) "primer/v1-"))))
  (testing "a preset keeps its text; the primer follows it"
    (let [m (bb-agentic/with-primer {:role "system" :content "PRESET"} {:text "PRIMER" :version "v" :tokens 1 :sources [] :memory-ids []})]
      (is (= "PRESET\n\n---\n\nPRIMER" (:content m)))))
  (testing "off and override"
    (is (nil? (primer/for-spawn {:tool-primer false} ["read_form"])))
    (is (= "Role primer." (:text (primer/for-spawn {:tool-primer "Role primer."} ["read_form"]))))))
