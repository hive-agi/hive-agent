(ns hive-agent.tools.carto-tools
  "Carto as FIRST-CLASS ling tools.

   A ling's flat tools (bash, read_file, edit, file_write) were the ones models
   picked; carto sat nested in the hive `code` tool as command=\"carto ...\" and
   went unused. These six tools give carto a flat name and a plain JSON schema:

     read_form     file + name (or line)        -> code carto read-form / read-file
     write_form    file + name + new_body       -> code carto write-form
     insert_form   file + new_body + after|before -> code carto insert-form
     delete_form   file + name                  -> code carto delete-form
     ns_edit       file + op + ns/class/...     -> code carto ns-edit
     carto_search  query (+ ns, form_type)      -> code carto search

   Each one is TRANSLATED into the very `code` call the host already
   dispatches (`translate`), before any gate runs, so the grant gate, the run
   scope and the guard judge a carto call (tool \"code\", command
   \"carto write-form\"), never a new unclassified name, and the call reaches
   the same handler in-process. Observation keeps the first-class name, so the
   flow shows `read_form`, not `code call`.

   `redirect` is the other half: native file_write and the host `edit` on an
   existing, parseable Clojure-family file answer with the carto tool to use
   instead and run nothing. New files, non-Clojure files and files the reader
   cannot parse keep the native path.

   Pure apart from reading the target file's head (its ns) and existence."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m])
  (:import [java.io PushbackReader]))

;; =============================================================================
;; Schemas
;; =============================================================================

(defn- fn-schema [name description properties required]
  {:type "function"
   :function {:name name
              :description description
              :parameters {:type "object" :properties properties :required required}}})

(def ^:private file-prop
  {:type "string" :description "Absolute path of the Clojure source file (.clj .cljs .cljc .bb)"})

(def ^:private name-prop
  {:type "string"
   :description "Top-level form name: `my-fn` (the file's ns is added) or `my.ns/my-fn`"})

(def schemas
  "OpenRouter schemas of the first-class carto tools, by tool name."
  {"read_form"
   (fn-schema "read_form"
              (str "Read ONE top-level form (defn, def, defmethod, ns ...) of a Clojure file by name, "
                   "or the source around a line. Use this instead of read_file/grep/bash cat on Clojure "
                   "source: it returns exactly the form, with its line range.")
              {:file file-prop :name name-prop
               :line {:type "integer" :description "1-based line; reads the source from there when no name is given"}}
              ["file"])

   "write_form"
   (fn-schema "write_form"
              (str "Replace ONE top-level form of a Clojure file with new source, by name. "
                   "The edit is parsed and reindexed; unbalanced source is refused. Use this instead of "
                   "edit/file_write on an existing Clojure file.")
              {:file file-prop :name name-prop
               :new_body {:type "string" :description "The whole new form, e.g. \"(defn f [x] (inc x))\""}}
              ["file" "name" "new_body"])

   "insert_form"
   (fn-schema "insert_form"
              (str "Insert a NEW top-level form into a Clojure file, right after or before an existing form "
                   "named by `after` or `before`. Use this to add a function, def or test.")
              {:file file-prop
               :new_body {:type "string" :description "The new form's source"}
               :after {:type "string" :description "Name of the form to insert after"}
               :before {:type "string" :description "Name of the form to insert before"}}
              ["file" "new_body"])

   "delete_form"
   (fn-schema "delete_form"
              "Delete ONE top-level form of a Clojure file by name. Answers the deleted source."
              {:file file-prop :name name-prop}
              ["file" "name"])

   "ns_edit"
   (fn-schema "ns_edit"
              (str "Change a Clojure file's ns form without retyping it: add or remove a require, "
                   "refer or import, or rename one.")
              {:file file-prop
               :op {:type "string"
                    :enum ["add-require" "remove-require" "rename-require"
                           "add-import" "remove-import" "add-refer" "remove-refer"]}
               :ns {:type "string" :description "Namespace to require / remove / rename"}
               :as {:type "string" :description "Alias for add-require"}
               :refer {:type "array" :items {:type "string"} :description "Symbols for :refer"}
               :symbol {:type "string" :description "One symbol for add-refer/remove-refer"}
               :class {:type "string" :description "Fully-qualified class for import ops"}
               :new_ns {:type "string" :description "New namespace for rename-require"}
               :new_as {:type "string" :description "New alias for rename-require"}}
              ["file" "op"])

   "carto_search"
   (fn-schema "carto_search"
              (str "Search the indexed Clojure code of a project for definitions by name or phrase. "
                   "Use this instead of grep/bash rg over Clojure source.")
              {:query {:type "string" :description "Name or phrase, e.g. \"tool-definitions\" or \"retry backoff\""}
               :ns {:type "string" :description "Namespace prefix filter, e.g. hive-agent.tools"}
               :form_type {:type "string" :description "defn, def, defmethod, deftest ..."}
               :scope {:type "string" :description "Project id or absolute repo path (default: your working directory)"}
               :limit {:type "integer" :description "Max results (default 20)"}}
              ["query"])})

(def tool-names
  "Every first-class carto tool name."
  (set (keys schemas)))

(def read-tools  #{"read_form" "carto_search"})
(def write-tools #{"write_form" "insert_form" "delete_form" "ns_edit"})

;; =============================================================================
;; Translation (pure but for the file's ns)
;; =============================================================================

(def clojure-exts #{"clj" "cljs" "cljc" "bb" "cljd"})

(defn clojure-file?
  "True when PATH names a Clojure-family source file by extension."
  [path]
  (boolean (when (string? path)
             (contains? clojure-exts (some-> (re-find #"\.([A-Za-z]+)$" path) second str/lower-case)))))

(defn- read-forms
  "Every top-level form of FILE, or nil when the reader cannot parse it.
   Reader conditionals are allowed; `::alias/kw` in a file whose aliases this
   JVM does not know is a parse failure, which only keeps the native path."
  [file]
  (try
    (with-open [r (PushbackReader. (io/reader file))]
      (binding [*read-eval* false]
        (loop [acc []]
          (let [form (read {:eof ::eof :read-cond :allow} r)]
            (if (= ::eof form) acc (recur (conj acc form)))))))
    (catch Throwable _ nil)))

(defn file-ns
  "The ns symbol FILE declares (its first `(ns x ...)` form) as a string, or nil."
  [file]
  (try
    (with-open [r (PushbackReader. (io/reader file))]
      (binding [*read-eval* false]
        (let [form (read {:eof nil :read-cond :allow} r)]
          (when (and (seq? form) (= 'ns (first form)))
            (str (second form))))))
    (catch Throwable _ nil)))

(defn qualify
  "NAME as `ns/name`: unchanged when it already carries a `/`, else prefixed
   with FILE's ns. nil NAME stays nil."
  [file name]
  (when (and (string? name) (not (str/blank? name)))
    (if (str/includes? name "/")
      name
      (if-let [ns (file-ns file)] (str ns "/" name) name))))

(defn- arg [args k]
  (let [v (or (get args k) (get args (clojure.core/name k)))]
    (when-not (and (string? v) (str/blank? v)) v)))

(defn- compact [m] (into {} (remove (comp nil? val)) m))

(defn- missing
  "{:error text} naming the KS of ARGS TOOL needs but lacks, or nil."
  [tool args & ks]
  (when-let [gone (seq (remove #(arg args %) ks))]
    {:error (str tool " needs " (str/join ", " (map clojure.core/name gone))
                 ". Schema: " (pr-str (get-in schemas [tool :function :parameters :required])))}))

(defn- code-call [args] {:tool "code" :args (compact args)})

(defn- read-form-call [args _cwd]
  (let [file (arg args :file)]
    (or (missing "read_form" args :file)
        (when-let [n (arg args :name)]
          (code-call {:command "carto read-form" :file file :qn (qualify file n) :mode "minimal"}))
        (when-let [line (arg args :line)]
          (code-call {:command "carto read-file" :file file :mode "raw"
                      :start-line line :end-line (+ (long line) 60)}))
        {:error "read_form needs name (a form name) or line."})))

(defn- write-form-call [args _cwd]
  (let [file (arg args :file)]
    (or (missing "write_form" args :file :name :new_body)
        (code-call {:command "carto write-form" :file file
                    :qn (qualify file (arg args :name)) :new-body (arg args :new_body)}))))

(defn- insert-form-call [args _cwd]
  (let [file (arg args :file) after (arg args :after) before (arg args :before)]
    (or (missing "insert_form" args :file :new_body)
        (when-not (or after before)
          {:error "insert_form needs after or before: the name of an existing form to place the new one next to."})
        (code-call {:command "carto insert-form" :file file :new-body (arg args :new_body)
                    :after (some->> after (qualify file)) :before (some->> before (qualify file))}))))

(defn- delete-form-call [args _cwd]
  (let [file (arg args :file)]
    (or (missing "delete_form" args :file :name)
        (code-call {:command "carto delete-form" :file file :qn (qualify file (arg args :name))}))))

(defn- ns-edit-call [args _cwd]
  (or (missing "ns_edit" args :file :op)
      (code-call {:command "carto ns-edit" :file (arg args :file) :op (arg args :op)
                  :ns (arg args :ns) :as (arg args :as) :refer (arg args :refer)
                  :symbol (arg args :symbol) :class (arg args :class)
                  :new-ns (arg args :new_ns) :new-as (arg args :new_as)})))

(defn- carto-search-call [args cwd]
  (or (missing "carto_search" args :query)
      (code-call {:command "carto search" :query (arg args :query)
                  :ns-pattern (arg args :ns) :form-type (arg args :form_type)
                  :scope (or (arg args :scope) cwd)
                  :limit (or (arg args :limit) 20)})))

(def ^:private translators
  {"read_form"    read-form-call
   "write_form"   write-form-call
   "insert_form"  insert-form-call
   "delete_form"  delete-form-call
   "ns_edit"      ns-edit-call
   "carto_search" carto-search-call})

(defn translate
  "The `code` call a first-class carto call TOOL with ARGS stands for:
   {:tool \"code\" :args {...}}, or {:error text} when a required argument is
   missing. CWD is the run's working directory (carto_search's default scope)."
  [tool args cwd]
  (if-let [f (get translators tool)]
    (f args cwd)
    {:error (str "Unknown carto tool " tool)}))

;; =============================================================================
;; Redirect: native edit / file_write on existing Clojure source
;; =============================================================================

(def redirected-tools #{"file_write" "edit"})

(defn redirect
  "The redirect text for TOOL (file_write / edit) writing ARGS, or nil when the
   call keeps the native path: the target is not an existing Clojure-family
   file, or the reader cannot parse it (carto could not either)."
  [tool args]
  (when (contains? redirected-tools tool)
    (let [path (or (arg args :file_path) (arg args :path) (arg args :file))]
      (when (and (clojure-file? path) (.isFile (io/file path)) (some? (read-forms path)))
        (str "Error: refused: " tool " on existing Clojure source " path
             " runs nothing. Edit Clojure by form: write_form {file, name, new_body} replaces a form; "
             "insert_form {file, new_body, after|before} adds one; delete_form {file, name} removes one; "
             "ns_edit {file, op, ns|class} changes requires/imports; read_form {file, name} reads one first. "
             "For text outside forms (a comment, a docstring line) use code command=\"carto find-replace\".")))))

(m/=> clojure-file? [:=> [:cat :any] :boolean])
(m/=> qualify [:=> [:cat :string [:maybe :string]] [:maybe :string]])
(m/=> translate [:=> [:cat :string :map [:maybe :string]] :map])
(m/=> redirect [:=> [:cat :string :any] [:maybe :string]])
