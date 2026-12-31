(ns hive-agent.swarm.claim.path-test
  "Canonical file identity, and the span semantics it buys.

   Git is a stub: `stub-resolver` answers from a map of worktree roots to
   common dirs, the way `git rev-parse` would, so the algebra is proven
   without a repository on disk. Two repositories: /r (main worktree /r and a
   linked worktree /r/.wt/x nested inside it, as `.worktrees/` layouts are)
   and /q."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.claim.path :as path]
            [hive-agent.swarm.claim.span :as span]))

(def ^:private worktrees
  {"/r"       "/r/.git"
   "/r/.wt/x" "/r/.git"
   "/q"       "/q/.git"})

(defn- stub-resolver
  "Longest worktree root containing `dir` wins, as git's discovery does."
  [dir]
  (when-let [top (->> (keys worktrees)
                      (filter #(or (= dir %) (str/starts-with? dir (str % "/"))))
                      (sort-by count >)
                      first)]
    (let [r (subs dir (count top))]
      {:common-dir (worktrees top)
       :toplevel   top
       :prefix     (if (str/blank? r) "" (str (subs r 1) "/"))})))

(defn- ctx [cwd] {:resolver stub-resolver :cwd cwd})

(defn- held [slave c s] (assoc (span/span c s) :claim/slave slave))

(def ^:private gen-seg
  (gen/not-empty gen/string-alphanumeric))

(def ^:private gen-rel
  "A repo-relative file path, 1..4 segments deep."
  (gen/fmap (fn [segs] (str (str/join "/" segs) ".clj"))
            (gen/vector gen-seg 1 4)))

(defn- ident [c] (select-keys c [:repo :rel :worktree]))

;; =============================================================================
;; path/canonical
;; =============================================================================

(deftest canonical-shape
  (is (= {:repo "/r/.git" :rel "src/a.clj" :worktree "/r" :abs "/r/src/a.clj"}
         (path/canonical stub-resolver nil "/r/src/a.clj")))
  (is (= {:repo "/r/.git" :rel "src/a.clj" :worktree "/r/.wt/x"
          :abs "/r/.wt/x/src/a.clj"}
         (path/canonical stub-resolver nil "/r/.wt/x/src/a.clj")))
  (testing "outside any repository: the normalized absolute path"
    (is (= {:repo nil :rel "/tmp/a.clj" :worktree nil :abs "/tmp/a.clj"}
           (path/canonical stub-resolver "/tmp/z" "../a.clj"))))
  (testing "no resolver degrades to the fallback, never throws"
    (is (nil? (:repo (path/canonical nil nil "/r/src/a.clj"))))))

(defspec relative-equals-absolute 200
  (prop/for-all [rel   gen-rel
                 depth gen/nat
                 noise gen/boolean]
    (let [segs    (str/split rel #"/")
          k       (min depth (dec (count segs)))
          cwd     (str/join "/" (cons "/r" (take k segs)))
          rest'   (str/join "/" (drop k segs))
          relpath (if noise (str "./" "zz/../" rest') rest')]
      (= (ident (path/canonical stub-resolver cwd relpath))
         (ident (path/canonical stub-resolver nil (str "/r/" rel)))
         {:repo "/r/.git" :rel rel :worktree "/r"}))))

(defspec same-rel-in-two-worktrees-is-one-file 200
  (prop/for-all [rel gen-rel]
    (let [main   (path/canonical stub-resolver nil (str "/r/" rel))
          linked (path/canonical stub-resolver nil (str "/r/.wt/x/" rel))]
      (and (path/same-file? main linked)
           (not= (:worktree main) (:worktree linked))))))

;; =============================================================================
;; span semantics on canonical identity
;; =============================================================================

(defspec relative-and-absolute-spans-collide 200
  (prop/for-all [rel gen-rel]
    (let [c   (ctx "/r")
          why (span/overlap nil (span/span c rel) (span/span c (str "/r/" rel)))]
      (and (= :file-claim (:reason why)) (span/blocking? why)))))

(defspec main-versus-linked-worktree-is-a-warning-not-a-conflict 200
  (prop/for-all [rel  gen-rel
                 qn   (gen/elements [nil "app/alpha"])]
    (let [c      (ctx "/")
          mk     (fn [file] (if qn (span/form-span file qn) (span/file-span file)))
          h      [(held "ling-1" c (mk (str "/r/" rel)))]
          wanted (mk (str "/r/.wt/x/" rel))
          {:keys [conflicts warnings]} (span/assess nil h wanted "ling-2" c)]
      (and (empty? conflicts)
           (= 1 (count warnings))
           (= :cross-worktree (:reason (first warnings)))
           (= (if qn :same-form :file-claim) (:underlying (first warnings)))
           (empty? (span/conflicts nil h wanted "ling-2" c))
           (= 1 (count (span/warnings nil h wanted "ling-2" c)))))))

(defspec different-repos-never-overlap 200
  (prop/for-all [rel-a gen-rel
                 rel-b (gen/one-of [gen-rel (gen/return nil)])]
    (let [c (ctx "/")]
      (nil? (span/overlap nil
                          (span/span c (str "/r/" rel-a))
                          (span/span c (str "/q/" (or rel-b rel-a))))))))

(deftest cross-worktree-only-when-the-local-rules-would-fire
  (let [c (ctx "/")]
    (is (nil? (span/overlap nil
                            (span/span c (span/form-span "/r/src/a.clj" "a/alpha"))
                            (span/span c (span/form-span "/r/.wt/x/src/a.clj" "a/beta"))))
        "two different forms in two checkouts do not even warn")))

(deftest same-worktree-keeps-todays-semantics
  (let [c   (ctx "/r/.wt/x")
        h   [(held "ling-1" c (span/form-span "src/a.clj" "a/alpha"))]
        out (span/conflicts nil h (span/form-span "/r/.wt/x/src/a.clj" "a/alpha") "ling-2" c)]
    (is (= [:same-form] (mapv :reason out)))
    (is (= "src/a.clj" (:rel (first out))))
    (is (= "/r/.wt/x" (:worktree (first out))))))

(deftest outside-git-falls-back-to-normalized-absolute
  (let [c (ctx "/tmp/w")]
    (is (= :file-claim
           (:reason (span/overlap nil (span/span c "a.clj")
                                  (span/span c "/tmp/w/sub/../a.clj")))))
    (is (nil? (span/overlap nil (span/span c "a.clj") (span/span c "/tmp/v/a.clj"))))))

(deftest explain-names-the-warning
  (let [c (ctx "/")
        w (first (span/warnings nil [(held "ling-1" c "/r/src/a.clj")]
                                "/r/.wt/x/src/a.clj" "ling-2" c))]
    (is (re-find #"^Warning: ling-1 holds .* in another worktree \(/r\)" (span/explain w)))
    (is (re-find #"Not blocking" (span/explain w)))))

(deftest canonical-spans-are-not-re-resolved
  (let [c  (ctx "/")
        s  (span/span c "/r/src/a.clj")
        s2 (span/span {:resolver (fn [_] (throw (ex-info "must not be called" {})))
                       :cwd "/"} s)]
    (is (= s s2))))
