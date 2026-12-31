(ns hive-agent.run-tools.guards-test
  "Unit tests for hive-agent.run-tools.guards and hive-agent.run-tools.handlers:
   workspace path confinement (including symlink escape and sandbox-root
   projection), public-URL SSRF checks (IPv4/IPv6 private, loopback, CGNAT,
   ULA, link-local, IPv4-mapped IPv6), and per-hop redirect validation.
   All DNS and HTTP effects go through injected ports; zero network calls."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.run-tools.guards :as guards]
            [hive-agent.run-tools.handlers :as handlers])
  (:import [java.net InetAddress Inet6Address]
           [java.nio.file Files Paths]
           [java.nio.file.attribute FileAttribute]))

(defn- temp-dir [prefix]
  (str (Files/createTempDirectory prefix (make-array FileAttribute 0))))

(defn- delete-tree! [dir]
  (doseq [f (reverse (file-seq (io/file dir)))]
    (try (Files/deleteIfExists (.toPath ^java.io.File f)) (catch Exception _))))

(defn- ip-bytes ^bytes [& octets]
  (byte-array (map unchecked-byte octets)))

(defn- v6-mapped
  "Construct a genuine 16-byte Inet6Address ::ffff:a.b.c.d (bypassing
   InetAddress/getByName which collapses mapped literals to Inet4Address)."
  [a b c d]
  (Inet6Address/getByAddress
   (str "::ffff:" a "." b "." c "." d)
   (ip-bytes 0 0 0 0 0 0 0 0 0 0 0xff 0xff a b c d)
   nil))

(deftest workspace-path-confinement-and-symlinks
  (let [ws      (temp-dir "rt-ws-")
        outside (temp-dir "rt-out-")
        ctx     {:workspace ws :sandbox-root "/tmp/hive-workspace"}]
    (try
      (spit (io/file ws "inside.clj") "(ns inside)")
      (spit (io/file outside "secret.txt") "secret")
      (Files/createSymbolicLink
       (Paths/get ws (into-array String ["escape-link"]))
       (Paths/get outside (into-array String []))
       (make-array FileAttribute 0))
      (testing "sandbox mount path projects cleanly onto the host workspace"
        (is (= {:ok (str ws "/inside.clj")}
               (guards/admit :workspace-path ctx "/tmp/hive-workspace/inside.clj")))
        (is (= {:ok ws}
               (guards/admit :workspace-path ctx "/tmp/hive-workspace")))
        (is (= {:ok (str ws "/inside.clj")}
               (guards/admit :workspace-path ctx (str ws "/inside.clj")))))
      (testing "paths outside workspace, traversals, relative paths, and symlinks are refused"
        (is (= :run-tools/path-outside-workspace
               (:error (guards/admit :workspace-path ctx "/etc/passwd"))))
        (is (= :run-tools/path-outside-workspace
               (:error (guards/admit :workspace-path ctx "/tmp/hive-workspace/../../etc/passwd"))))
        (is (= :run-tools/path-outside-workspace
               (:error (guards/admit :workspace-path ctx (str ws "-sibling/a.clj")))))
        (is (= :run-tools/path-outside-workspace
               (:error (guards/admit :workspace-path ctx "/tmp/hive-workspace/escape-link/secret.txt"))))
        (is (= :run-tools/path-outside-workspace
               (:error (guards/admit :workspace-path ctx "/tmp/hive-workspace/escape-link/nonexistent.txt"))))
        (is (= :run-tools/path-not-absolute
               (:error (guards/admit :workspace-path ctx "src/a.clj"))))
        (is (= :run-tools/path-invalid
               (:error (guards/admit :workspace-path ctx "/tmp/hive-workspace/a\u0000b"))))
        (is (= :run-tools/no-workspace
               (:error (guards/admit :workspace-path {} "/tmp/hive-workspace/inside.clj")))))
      (testing ":workspace-scope admits project ids and confines paths"
        (is (= {:ok "hive-agent"} (guards/admit :workspace-scope ctx "hive-agent")))
        (is (= {:ok (str ws "/inside.clj")}
               (guards/admit :workspace-scope ctx "/tmp/hive-workspace/inside.clj")))
        (is (= :run-tools/path-outside-workspace
               (:error (guards/admit :workspace-scope ctx "/etc"))))
        (is (= :run-tools/path-not-absolute
               (:error (guards/admit :workspace-scope ctx "../hive-mcp")))))
      (testing "apply-guards projects path args and enforces required?"
        (let [specs [{:guard :workspace-path :args [:file] :required? true}]]
          (is (= {:ok {:file (str ws "/inside.clj") :extra 1}}
                 (guards/apply-guards specs ctx {:file "/tmp/hive-workspace/inside.clj" :extra 1})))
          (is (= :run-tools/argument-required
                 (:error (guards/apply-guards specs ctx {}))))
          (is (= :run-tools/argument-required
                 (:error (guards/apply-guards specs ctx {:file nil}))))
          (is (= {:ok {:file nil}}
                 (guards/apply-guards [{:guard :workspace-path :args [:file]}] ctx {:file nil})))))
      (finally
        (delete-tree! ws)
        (delete-tree! outside)))))

(deftest public-url-blocks-loopback-private-cgnat-ula-and-mapped-v6
  (let [public-v4  (InetAddress/getByAddress (ip-bytes 93 184 216 34))
        public-v6  (InetAddress/getByName "2606:2800:220:1:248:1893:25c8:1946")
        private-ips
        [(InetAddress/getByAddress (ip-bytes 127 0 0 1))
         (InetAddress/getByAddress (ip-bytes 10 0 0 1))
         (InetAddress/getByAddress (ip-bytes 172 16 0 1))
         (InetAddress/getByAddress (ip-bytes 192 168 1 1))
         (InetAddress/getByAddress (ip-bytes 169 254 169 254))
         (InetAddress/getByAddress (ip-bytes 100 64 0 1))
         (InetAddress/getByAddress (ip-bytes 0 0 0 0))
         (InetAddress/getByAddress (ip-bytes 192 0 0 1))
         (InetAddress/getByAddress (ip-bytes 240 0 0 1))
         (InetAddress/getByName "::1")
         (InetAddress/getByName "fc00::1")
         (InetAddress/getByName "fd12:3456::1")
         (InetAddress/getByName "fe80::1")
         (v6-mapped 127 0 0 1)
         (v6-mapped 10 0 0 1)
         (v6-mapped 169 254 169 254)]]
    (is (true? (guards/public-address? public-v4)))
    (is (true? (guards/public-address? public-v6)))
    (is (true? (guards/public-address? (v6-mapped 93 184 216 34))))
    (doseq [ip private-ips]
      (is (false? (guards/public-address? ip)) (str ip " must not be public")))
    (testing "url-refusal checks scheme, credentials, resolution, and mixed records"
      (is (nil? (guards/url-refusal (constantly [public-v4]) "https://example.com/a")))
      (is (= :run-tools/url-scheme
             (:error (guards/url-refusal (constantly [public-v4]) "file:///etc/passwd"))))
      (is (= :run-tools/url-invalid
             (:error (guards/url-refusal (constantly [public-v4]) "https://u:p@example.com/"))))
      (is (= :run-tools/url-unresolved
             (:error (guards/url-refusal (constantly nil) "https://missing.example/"))))
      (is (= :run-tools/url-private
             (:error (guards/url-refusal (constantly [public-v4 (first private-ips)])
                                         "https://rebind.example/")))
          "one private A record among public ones still refuses"))))

(deftest public-fetch-rechecks-every-redirect-hop
  (let [public-ip  (InetAddress/getByAddress (ip-bytes 93 184 216 34))
        loopback   (InetAddress/getByAddress (ip-bytes 127 0 0 1))
        resolver   (fn [host] (if (= host "internal.local") [loopback] [public-ip]))
        ctx        {:resolve resolver}]
    (testing "follows public redirect and strips HTML"
      (let [seen (atom [])
            send (fn [url _]
                   (swap! seen conj url)
                   (if (= url "https://a.example/start")
                     {:status 302 :headers {"location" ["/final"]} :body ""}
                     {:status 200 :headers {"content-type" ["text/html"]}
                      :body "<html><body><h1>Hello</h1><p>World</p></body></html>"}))
            res  (handlers/fetch send ctx "https://a.example/start" 5000)]
        (is (false? (:error? res)))
        (is (= ["https://a.example/start" "https://a.example/final"] @seen))
        (is (str/includes? (:text res) "Hello"))
        (is (str/includes? (:text res) "World"))))
    (testing "refuses redirect into loopback without calling send on loopback"
      (let [seen (atom [])
            send (fn [url _]
                   (swap! seen conj url)
                   {:status 302 :headers {"location" ["http://internal.local:7911/mcp"]} :body ""})
            res  (handlers/fetch send ctx "https://a.example/redir" 5000)]
        (is (true? (:error? res)))
        (is (str/includes? (:text res) "redirect"))
        (is (= ["https://a.example/redir"] @seen))))
    (testing "caps redirect loops"
      (let [send (fn [_ _] {:status 302 :headers {"location" ["https://a.example/loop"]} :body ""})
            res  (handlers/fetch send ctx "https://a.example/loop" 5000)]
        (is (true? (:error? res)))
        (is (str/includes? (:text res) "too many redirects"))))))
