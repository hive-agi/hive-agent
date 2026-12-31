(ns hive-agent.run-tools.guards
  "Argument policies a scoped run-tools call must pass after its verb is
   allowed (hive-agent.run-tools.scope). A guard is an `admit` method keyed by
   the :guard of a scope's GuardSpec; adding one is adding a defmethod.

   The tools behind the bridge run on the HOST, outside the run's sandbox, so
   an allowed verb with an unconstrained argument would hand the sandboxed
   model the host: a file path outside the workspace, or a URL on loopback.

     :workspace-path  every path argument resolves, AFTER symlink resolution
                      of its longest existing prefix, inside the run's
                      workspace root. A path under the sandbox's own mount
                      point (/tmp/hive-workspace) is first projected onto the
                      host workspace, since that is the only path the
                      sandboxed model can know.
     :workspace-scope a carto `scope`: a project id passes, an absolute path
                      is held to :workspace-path.
     :public-url      an http(s) URL whose host resolves only to public
                      addresses: no loopback, link-local, site-local
                      (RFC 1918), unique-local, CGNAT, multicast or
                      unspecified address, and no unix/file scheme.

   An `admit` answers {:ok value'} (value' is what the host tool receives) or
   a refusal {:error kw :message str}. Name resolution is a PORT (`:resolve`
   in the guard context: host string -> seq of InetAddress), so the decision
   is testable without DNS."
  (:require [clojure.string :as str]
            [malli.core :as m])
  (:import [java.net InetAddress Inet4Address Inet6Address URI]
           [java.nio.file Files LinkOption Path Paths]))

;; ---------------------------------------------------------------------------
;; Contracts

(def GuardContext
  "What a guard may read about the run: its workspace ROOT (host path), the
   sandbox mount point of that root, and the name-resolution port."
  [:map
   [:workspace {:optional true} [:maybe :string]]
   [:sandbox-root {:optional true} [:maybe :string]]
   [:resolve {:optional true} ifn?]])

(def Refusal [:map [:error :keyword] [:message :string]])

(def Admission [:or [:map [:ok :any]] Refusal])

(defn- refuse [error message] {:error error :message message})

(defn refused?
  "True when an admission is a refusal."
  [admission]
  (contains? admission :error))

;; ---------------------------------------------------------------------------
;; Dispatch

(defmulti admit
  "{:ok value'} when VALUE passes guard KIND under CTX, else a refusal."
  (fn [kind _ctx _value] kind))

(defmethod admit :default [kind _ _]
  (refuse :run-tools/unknown-guard (str "Unknown argument guard " kind ": refused.")))

(defn- admit-value
  "Admit VALUE (a scalar or a sequential of scalars) through KIND."
  [kind ctx value]
  (if (sequential? value)
    (reduce (fn [acc v]
              (let [a (admit kind ctx v)]
                (if (refused? a) (reduced a) (update acc :ok conj (:ok a)))))
            {:ok []} value)
    (admit kind ctx value)))

(defn apply-guards
  "{:ok args'} when ARGS pass every guard in SPECS under CTX (args' carries
   each guarded argument as its guard projected it), else the first refusal.
   A spec whose :args are all absent or nil passes unless :required?."
  [specs ctx args]
  (reduce
   (fn [{acc :ok :as state} {:keys [guard required?] arg-keys :args}]
     (let [present (filterv #(some? (get acc %)) arg-keys)]
       (if (and (empty? present) required?)
         (reduced (refuse :run-tools/argument-required
                          (str "Refused: one of " (str/join ", " (map name arg-keys))
                               " is required.")))
         (reduce (fn [s k]
                   (let [a (admit-value guard ctx (get acc k))]
                     (if (refused? a) (reduced (reduced a)) (assoc-in s [:ok k] (:ok a)))))
                 state present))))
   {:ok args} specs))

;; ---------------------------------------------------------------------------
;; :workspace-path

(defn- real-prefix
  "PATH with its longest EXISTING prefix replaced by its real path (symlinks
   resolved) and the remainder appended, normalized. A link anywhere on the
   existing part is followed, so a link pointing out of the workspace is seen
   for what it is."
  ^Path [^Path path]
  (let [abs (.normalize (.toAbsolutePath path))]
    (loop [existing abs rest-parts '()]
      (cond
        (nil? existing) abs
        (Files/exists existing (make-array LinkOption 0))
        (reduce (fn [^Path p ^String s] (.resolve p s))
                (.toRealPath existing (make-array LinkOption 0))
                rest-parts)
        :else (recur (.getParent existing)
                     (cons (str (.getFileName existing)) rest-parts))))))

(defn- ->path ^Path [^String s] (Paths/get s (make-array String 0)))

(defn inside?
  "True when host path CANDIDATE lies inside ROOT once both are resolved
   (`real-prefix`)."
  [root candidate]
  (try
    (.startsWith (real-prefix (->path candidate)) (real-prefix (->path root)))
    (catch Exception _ false)))

(defn project-path
  "PATH with a leading SANDBOX-ROOT component replaced by WORKSPACE (the
   sandbox's mount of the host workspace), else PATH unchanged. Pure."
  [sandbox-root workspace path]
  (if (and (string? sandbox-root) (string? workspace)
           (or (= path sandbox-root) (str/starts-with? path (str sandbox-root "/"))))
    (str workspace (subs path (count sandbox-root)))
    path))

(defmethod admit :workspace-path [_ {:keys [workspace sandbox-root]} value]
  (cond
    (not (and (string? workspace) (str/starts-with? workspace "/")))
    (refuse :run-tools/no-workspace "Refused: this run has no workspace to read files from.")

    (not (and (string? value) (<= 1 (count value) 4096) (not (str/includes? value "\u0000"))))
    (refuse :run-tools/path-invalid "Refused: the path argument is not a valid path.")

    (not (str/starts-with? value "/"))
    (refuse :run-tools/path-not-absolute
            (str "Refused: give an absolute path inside the workspace "
                 (or sandbox-root workspace) "."))

    :else
    (let [host (project-path sandbox-root workspace value)]
      (if (inside? workspace host)
        {:ok host}
        (refuse :run-tools/path-outside-workspace
                (str "Refused: " value " is outside the workspace "
                     (or sandbox-root workspace) "."))))))

(defmethod admit :workspace-scope [_ ctx value]
  (if (and (string? value)
           (or (str/includes? value "/") (str/includes? value "..")))
    (admit :workspace-path ctx value)
    {:ok value}))

;; ---------------------------------------------------------------------------
;; :public-url

(defn- ubyte [^bytes b i] (bit-and 0xff (aget b i)))

(defn- standard-non-public? [^InetAddress a]
  (or (.isLoopbackAddress a)
      (.isLinkLocalAddress a)
      (.isSiteLocalAddress a)
      (.isMulticastAddress a)
      (.isAnyLocalAddress a)))

(defn- reserved-ipv4-bytes? [^bytes b]
  (let [b0 (ubyte b 0) b1 (ubyte b 1) b2 (ubyte b 2)]
    (or (zero? b0)
        (and (= 100 b0) (= 64 (bit-and b1 0xc0)))
        (and (= 192 b0) (zero? b1) (zero? b2))
        (>= b0 240))))

(defn- ipv4-embedded-bytes [^bytes b]
  (when (every? zero? (map #(ubyte b %) (range 10)))
    (byte-array (map #(aget b %) (range 12 16)))))

(declare public-address?)

(defn- public-ipv6-bytes? [^bytes b]
  (and (not= 0xfc (bit-and (ubyte b 0) 0xfe))
       (if-let [v4 (ipv4-embedded-bytes b)]
         (public-address? (InetAddress/getByAddress v4))
         true)))

(defn public-address?
  "True for an address a fetch may reach: not loopback, link-local,
   site-local, multicast, wildcard, IPv6 unique-local (fc00::/7), CGNAT
   (100.64.0.0/10), 0.0.0.0/8, 192.0.0.0/24, 240.0.0.0/4, or an
   IPv4-mapped/compatible form of one."
  [^InetAddress a]
  (and (not (standard-non-public? a))
       (let [b (.getAddress a)]
         (cond
           (instance? Inet4Address a) (not (reserved-ipv4-bytes? b))
           (instance? Inet6Address a) (public-ipv6-bytes? b)
           :else false))))

(defn system-resolve
  "Production name-resolution port: every address HOST resolves to."
  [^String host]
  (seq (InetAddress/getAllByName host)))

(defn url-refusal
  "nil when URL may be fetched (http/https, a host, no credentials, every
   resolved address public), else a refusal. RESOLVE is the name-resolution
   port."
  [resolve url]
  (let [uri    (try (URI. url) (catch Exception _ nil))
        scheme (some-> uri .getScheme str/lower-case)
        host   (some-> uri .getHost (str/replace #"^\[|\]$" ""))]
    (cond
      (not (#{"http" "https"} scheme))
      (refuse :run-tools/url-scheme "Refused: only http and https URLs may be fetched.")

      (str/blank? host)
      (refuse :run-tools/url-invalid "Refused: the URL names no host.")

      (some? (.getUserInfo uri))
      (refuse :run-tools/url-invalid "Refused: a URL with credentials is not fetched.")

      :else
      (let [addresses (try (resolve host) (catch Exception _ nil))]
        (cond
          (empty? addresses)
          (refuse :run-tools/url-unresolved (str "Refused: " host " does not resolve."))

          (not-every? public-address? addresses)
          (refuse :run-tools/url-private
                  (str "Refused: " host " resolves to a loopback, link-local or private address.")))))))

(defmethod admit :public-url [_ {:keys [resolve]} value]
  (if (and (string? value) (<= 1 (count value) 4096))
    (or (url-refusal (or resolve system-resolve) value) {:ok value})
    (refuse :run-tools/url-invalid "Refused: the url argument is not a URL.")))

(m/=> refused? [:=> [:cat :map] :boolean])
(m/=> apply-guards [:=> [:cat [:sequential :map] GuardContext :map] Admission])
(m/=> inside? [:=> [:cat :string :string] :boolean])
(m/=> project-path [:=> [:cat [:maybe :string] [:maybe :string] :string] :string])
(m/=> public-address? [:=> [:cat [:fn #(instance? InetAddress %)]] :boolean])
(m/=> system-resolve [:=> [:cat :string] [:maybe [:sequential :any]]])
(m/=> url-refusal [:=> [:cat ifn? :string] [:maybe Refusal]])
