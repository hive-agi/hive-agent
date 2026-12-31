(ns ^:e2e hive-agent.swarm.owned-sessions-e2e-test
  "E2E tier. Runs ONLY with -Dhive-agent.e2e=true (`opt-in?`), whatever
   the runner: kaocha skips ^:e2e, and a warm-REPL run-tests or
   run-all-tests, which ignores :skip-meta, finds every deftest here
   refusing. Each test builds its own sandbox (temp dir, free port, its own
   throwaway JVMs) and destroys what it started by its own Process handle
   in `finally`. Real process table and start-instant-checked signals;
   Emacs stays a stub.
   - The marked sleep JVM's argv is padded past 16 KB with the marker at its
     end (Info.arguments() is empty for it); a decoy on the same --port lives.
   - A real clojure-CLI nREPL (nrepl + cider-nrepl from ~/.m2, a 300-path
     classpath) is spawned through the tool bridge as a ling spawns one; the
     stub executor launches the command hive-emacs launches. Its JVM is pinned
     by the marker and reaped."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-agent.swarm.owned-sessions :as owned]
            [hive-agent.swarm.owned-sessions-effect :as effect]
            [hive-agent.swarm.reap-effect :as reap-effect]
            [hive-agent.tools.bridge :as bridge]))

(def opt-in-property "hive-agent.e2e")

(defn opt-in?
  "True only when -Dhive-agent.e2e=true is set for this JVM."
  []
  (= "true" (System/getProperty opt-in-property)))

(defmacro ^:private when-opted-in
  "BODY when opted in; otherwise print why the test refused and run nothing."
  [& body]
  `(if (opt-in?)
     (do ~@body)
     (println "skipping e2e test: set -D" opt-in-property "=true to run it (it starts real JVMs)")))

(defn- tmp-dir [prefix]
  (doto (io/file (System/getProperty "java.io.tmpdir") (str prefix (System/nanoTime))) (.mkdirs)))

(defn- rm-rf [dir] (doseq [f (reverse (file-seq (io/file dir)))] (io/delete-file f true)))

(defn- free-port []
  (with-open [s (java.net.ServerSocket. 0)] (.getLocalPort s)))

(defn- wait-gone [^Process p ms]
  (.waitFor p (long ms) java.util.concurrent.TimeUnit/MILLISECONDS))

(defn- destroy-tree!
  "Kill P and every descendant it still has; only processes this test started."
  [^Process p]
  (when p
    (doseq [^java.lang.ProcessHandle d (iterator-seq (.iterator (.descendants (.toHandle p))))]
      (.destroyForcibly d))
    (.destroyForcibly p)
    (wait-gone p 5000)))

(defn- jdk-args
  "What the JDK alone says PID's arguments are."
  [pid]
  (some-> (.orElse (java.lang.ProcessHandle/of (long pid)) nil)
          .info .arguments (.orElse (make-array String 0)) vec))

(defn- cmdline-bytes
  "Bytes in PID's /proc cmdline (read: /proc files report length 0)."
  [pid]
  (alength ^bytes (java.nio.file.Files/readAllBytes (.toPath (io/file (str "/proc/" pid "/cmdline"))))))

(def ^:private real-ports
  (merge effect/inert-ports
         {:process-table reap-effect/process-table
          :signal!       reap-effect/signal!
          :sleep!        #(Thread/sleep (long %))
          :list-sessions (fn [] {:error "no Emacs in the e2e sandbox"})}))

(def ^:private sleep-src
  "public class Sleep { public static void main(String[] a) throws Exception { Thread.sleep(120000); } }")

(defn- padded-cp
  "A -classpath of N made-up jar paths: argv padding as a real CLI cp is."
  [n]
  (str/join ":" (for [i (range n)] (format "/nonexistent/m2/org/example/lib-%03d/1.0/lib-%03d-1.0.jar" i i))))

(defn- start-sleep! [dir marker-id port]
  (let [cmd (cond-> [(str (System/getProperty "java.home") "/bin/java") "-Xmx32m" "-XX:TieredStopAtLevel=1"
                     "-cp" (padded-cp 300)]
              marker-id (conj (str "-D" owned/tag-property "=" marker-id))
              true (into [(str (io/file dir "Sleep.java")) "nrepl.cmdline" "--port" (str port)]))]
    (.start (doto (ProcessBuilder. ^java.util.List cmd)
              (.directory (io/file dir))
              (.redirectErrorStream true)
              (.redirectOutput (io/file dir (str "out-" (or marker-id "decoy") ".log")))))))

(deftest ^:e2e only-the-marked-jvm-dies-the-decoy-on-the-same-port-lives
  (when-opted-in
   (let [dir   (tmp-dir "owned-e2e-")
         _     (spit (io/file dir "Sleep.java") sleep-src)
         id    (owned/new-id)
         port  (free-port)
         mine  (start-sleep! dir id port)
         decoy (start-sleep! dir nil port)]
     (try
       (owned/reset-all!)
       (Thread/sleep 1500)
       (is (> (cmdline-bytes (.pid mine)) 16384) "precondition: argv past 16 KB, marker at its end")
       (is (empty? (jdk-args (.pid mine))) "precondition: the JDK alone cannot see this argv")
       (owned/record! (owned/spawn-row "ling-e2e" (owned/mark-spawn-args {:name "e2e" :port port} id)
                                       nil 0 id))
       (effect/pin-process! id real-ports)
       (is (= (.pid mine) (:pid (owned/row id))) "the pinned process is the marked one")
       (let [report (effect/reap-agent! "ling-e2e" real-ports)]
         (is (= [(.pid mine)] (mapv :pid (:stopped report))))
         (is (wait-gone mine 5000) "the ling's JVM is gone")
         (is (.isAlive decoy) "the decoy on the same port was never signalled"))
       (finally
         (owned/reset-all!)
         (destroy-tree! mine)
         (destroy-tree! decoy)
         (rm-rf dir))))))

(defn- cider-launch-argv
  "The argv hive-emacs builds for a clj spawn (hive-mcp-cider-nrepl
   start-command: default versions, no aliases), with EXTRA-ARGS where it
   splices them, before -M."
  [port extra-args]
  (concat ["clojure" "-Sdeps"
           "{:deps {nrepl/nrepl {:mvn/version \"1.7.0\"} cider/cider-nrepl {:mvn/version \"0.62.2\"}}}"]
          extra-args
          ["-M" "-m" "nrepl.cmdline" "--port" (str port)
           "--middleware" "[cider.nrepl/cider-middleware]"]))

(defn- project-with-long-classpath!
  "A temp project whose deps.edn names N source dirs, so the JVM's
   -classpath (and argv) is as long as a real project's."
  [dir n]
  (let [paths (vec (for [i (range n)] (format "src/module-with-a-long-name-%03d/clojure" i)))]
    (doseq [p paths] (.mkdirs (io/file dir p)))
    (spit (io/file dir "deps.edn") (pr-str {:paths paths}))))

(defn- wait-port [port ms]
  (let [deadline (+ (System/currentTimeMillis) ms)]
    (loop []
      (cond
        (try (with-open [_ (java.net.Socket. "127.0.0.1" (int port))] true) (catch Exception _ false)) true
        (> (System/currentTimeMillis) deadline) false
        :else (do (Thread/sleep 500) (recur))))))

(deftest ^:e2e a-real-cli-nrepl-a-ling-spawns-through-the-bridge-is-reaped
  (when-opted-in
   (let [dir     (tmp-dir "owned-e2e-nrepl-")
         port    (free-port)
         proc    (atom nil)
         agent   "ling-e2e-nrepl"
         prior   (effect/set-ports! real-ports)
         ;; stands in for hive-mcp's executor -> hive-emacs -> Emacs: it starts
         ;; the very command Emacs starts, with the args the bridge sent
         exec-fn (fn [_tool args]
                   (let [argv (cider-launch-argv port (map str (:extra_args args)))]
                     (reset! proc (.start (doto (ProcessBuilder. ^java.util.List (vec argv))
                                            (.directory dir)
                                            (.redirectErrorStream true)
                                            (.redirectOutput (io/file dir "nrepl.log")))))
                     {:success true
                      :result {:text (json/write-str {:name (:name args) :port port :status "starting"})}}))]
     (try
       (owned/reset-all!)
       (project-with-long-classpath! dir 300)
       (bridge/execute-tool-call
        (assoc (bridge/make-context {:agent-id agent :cwd (str dir)})
               :resolve-executor (constantly exec-fn)
               :grant-refusal nil
               :guard-decide (fn [& _] nil))
        {:id "c1" :function {:name "code"
                             :arguments (json/write-str {:command "cider spawn" :name "e2e-nrepl"
                                                         :project_dir (str dir)
                                                         :extra_args ["-J-Xmx256m"]})}})
       (let [[row] (owned/rows-named "e2e-nrepl")
             pid   (some-> ^Process @proc .pid)]
         (is (and row (:marked? row)) "the bridge recorded and marked the ling's spawn")
         (is (wait-port port 120000) "the nREPL came up")
         (is (> (cmdline-bytes pid) 8192) "precondition: a realistically long clojure-CLI argv")
         (is (empty? (jdk-args pid)) "precondition: the JDK alone cannot see this argv")
         (effect/pin-process! (:id row) real-ports)
         (is (= pid (:pid (owned/row (:id row)))) "the JVM the CLI exec'd is pinned by its marker")
         (let [report (effect/reap-agent! agent real-ports)]
           (is (= [pid] (mapv :pid (:stopped report))))
           (is (= [] (:gone report)))
           (is (wait-gone @proc 10000) "the ling's nREPL JVM is gone")
           (is (empty? (owned/rows-named "e2e-nrepl")))))
       (finally
         (effect/set-ports! prior)
         (owned/reset-all!)
         (destroy-tree! @proc)
         (rm-rf dir))))))
