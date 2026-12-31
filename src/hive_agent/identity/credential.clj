;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.identity.credential
  "The spawn credential: what a spawned agent carries to prove which agent it
   is, and the policy that decides what an unproven claim is worth.

   Calculations only (stratified L1). No key, no clock, no environment, no
   registry: the signer is a PORT passed in, the time is a number passed in,
   and whether a caller id belongs to a spawned agent is a fact the host
   looks up and hands over.

   Claims (every one is bound by the signature):
     :v             format version (1)
     :kid           id of the key that signed it
     :agent-id      the child's agent (slave) id
     :parent-id     the agent that spawned it, nil when none
     :depth         lineage depth of the child (a coordinator is 0)
     :grant-digest  `grant-digest` of the child's effective grant
     :issued-at-ms  mint time, epoch ms
     :expires-ms    expiry, epoch ms

   Wire form, opaque to every client: \"hac1.<b64url payload>.<b64url sig>\",
   where payload is `canonical-bytes` of the claims. The verifier checks the
   signature over the payload bytes it received, then decodes them and
   re-encodes the result: a payload that does not round-trip byte for byte
   is refused, so there is exactly one encoding of any claim set.

   Signer port, a map:
     {:kid    <string>
      :sign   (fn [^bytes payload] -> ^bytes signature)
      :verify (fn [^bytes payload ^bytes signature] -> boolean)}
   The key backend (a key file, an HSM, hive-system's ICrypto) lives behind
   it, so it can change without touching this namespace."
  (:require [clojure.string :as str]))

;; =============================================================================
;; Claims and canonical bytes
;; =============================================================================

(def version 1)

(def domain-tag
  "Prefix of every signed payload, so these bytes cannot be mistaken for
   another protocol's signed bytes under the same key."
  "hive-agent/credential/1")

(def claim-keys
  "Every claim, in canonical order. Each one is in the signed bytes."
  [:v :kid :agent-id :parent-id :depth :grant-digest :issued-at-ms :expires-ms])

(def ^:private int-claims #{:v :depth :issued-at-ms :expires-ms})

(defn- utf8 ^bytes [^String s] (.getBytes s "UTF-8"))

(defn- encode-field
  "One field: `N` for nil, `I<decimal>;` for an integer claim,
   `S<utf-8 byte length>:<utf-8>` for a string claim. Length-prefixed, so no
   value can forge a field boundary."
  [k v]
  (cond
    (nil? v) "N"

    (contains? int-claims k)
    (if (integer? v)
      (str "I" v ";")
      (throw (ex-info "integer claim expected" {:claim k})))

    (string? v) (str "S" (alength (utf8 v)) ":" v)

    :else (throw (ex-info "string claim expected" {:claim k}))))

(defn canonical-bytes
  "The bytes a credential's signature covers: the domain tag, then every
   claim in `claim-keys` order. Deterministic: equal claims give equal bytes,
   and a change to any claim changes them."
  ^bytes [claims]
  (utf8 (apply str domain-tag "\n"
               (map (fn [k] (encode-field k (get claims k))) claim-keys))))

(defn- parse-field
  "Parse the field for claim `k` in `s` at char index `i`.
   -> [value next-index], or nil when malformed."
  [^String s i k]
  (when (< i (count s))
    (case (.charAt s (int i))
      \N [nil (inc i)]
      \I (let [end (.indexOf s ";" (int i))]
           (when (and (pos? end) (contains? int-claims k))
             (when-let [n (parse-long (subs s (inc i) end))]
               [n (inc end)])))
      \S (let [colon (.indexOf s ":" (int i))
               len   (when (pos? colon) (parse-long (subs s (inc i) colon)))]
           (when (and len (>= len 0) (not (contains? int-claims k)))
             (let [tail (utf8 (subs s (inc colon)))]
               (when (<= len (alength tail))
                 (let [v (String. tail 0 (int len) "UTF-8")]
                   [v (+ (inc colon) (count v))])))))
      nil)))

(defn parse-canonical
  "Inverse of `canonical-bytes`: the claims map, or nil when `payload` is not
   exactly one canonical encoding."
  [^bytes payload]
  (let [s      (String. payload "UTF-8")
        prefix (str domain-tag "\n")]
    (when (str/starts-with? s prefix)
      (loop [ks claim-keys i (count prefix) acc {}]
        (if-let [k (first ks)]
          (when-let [[v nxt] (parse-field s i k)]
            (recur (rest ks) nxt (assoc acc k v)))
          (when (and (= i (count s))
                     (java.util.Arrays/equals payload (canonical-bytes acc)))
            acc))))))

;; =============================================================================
;; Grant digest
;; =============================================================================

(defn- canonical-value
  "`v` with every map and set in sorted order and keywords as strings, so its
   printed form does not depend on construction order."
  [v]
  (cond
    (map? v)        (into (sorted-map)
                          (map (fn [[k x]] [(if (keyword? k) (name k) (str k)) (canonical-value x)]))
                          v)
    (set? v)        (vec (sort (map (comp str canonical-value) v)))
    (sequential? v) (mapv canonical-value v)
    (keyword? v)    (name v)
    :else           v))

(defn- sha256-hex [^String s]
  (let [d (.digest (java.security.MessageDigest/getInstance "SHA-256") (utf8 s))]
    (apply str (map #(format "%02x" (bit-and (long %) 0xff)) d))))

(defn grant-digest
  "Digest of an effective grant (wire form). nil, an unrestricted child,
   digests to \"unrestricted\". Map order, set order and keyword-vs-string
   keys do not change it."
  [grant-wire]
  (if (nil? grant-wire)
    "unrestricted"
    (str "sha256:" (sha256-hex (pr-str (canonical-value grant-wire))))))

;; =============================================================================
;; Mint and verify
;; =============================================================================

(def ^:private token-prefix "hac1")

(defn- b64url ^String [^bytes b]
  (.encodeToString (.withoutPadding (java.util.Base64/getUrlEncoder)) b))

(defn- un-b64url ^bytes [^String s]
  (try (.decode (java.util.Base64/getUrlDecoder) s) (catch Exception _ nil)))

(defn claims
  "The claims of a child's credential. The clock is the caller's:
   `issued-at-ms` and `ttl-ms` are given."
  [{:keys [kid agent-id parent-id depth grant issued-at-ms ttl-ms]}]
  {:v            version
   :kid          (str kid)
   :agent-id     (str agent-id)
   :parent-id    (when-not (str/blank? (some-> parent-id str)) (str parent-id))
   :depth        (long (or depth 0))
   :grant-digest (grant-digest grant)
   :issued-at-ms (long issued-at-ms)
   :expires-ms   (+ (long issued-at-ms) (long ttl-ms))})

(defn mint
  "The wire token for `claims`, signed through the `signer` port."
  ^String [signer claims]
  (let [payload (canonical-bytes claims)
        sig     ((:sign signer) payload)]
    (str token-prefix "." (b64url payload) "." (b64url sig))))

(def max-clock-skew-ms
  "How far in the future an issue time may lie before it is refused."
  60000)

(defn agent-part
  "The agent part of a transport caller id (`<agent>:<instance>`), or nil."
  [caller-id]
  (when-not (str/blank? (some-> caller-id str))
    (first (str/split (str caller-id) #":" 2))))

(defn verify
  "Check `token` for a request claiming `caller-id` at `now-ms`.
   -> {:ok claims} or {:error reason :message text}. Reasons: :malformed
   :bad-signature :unknown-key :expired :not-yet-valid :agent-mismatch.
   Never throws."
  [signer token caller-id now-ms]
  (let [fail  (fn [k msg] {:error k :message msg})
        parts (when (string? token) (str/split token #"\." -1))]
    (try
      (if-not (and (= 3 (count parts)) (= token-prefix (first parts)))
        (fail :malformed "not a hac1 token")
        (let [payload (un-b64url (nth parts 1))
              sig     (un-b64url (nth parts 2))]
          (cond
            (or (nil? payload) (nil? sig))
            (fail :malformed "token is not base64url")

            (not (true? ((:verify signer) payload sig)))
            (fail :bad-signature "signature does not verify")

            :else
            (let [c (parse-canonical payload)]
              (cond
                (nil? c)
                (fail :malformed "payload is not canonical")

                (not= version (:v c))
                (fail :malformed "unknown version")

                (not= (str (:kid signer)) (:kid c))
                (fail :unknown-key "signed under another key id")

                (>= (long now-ms) (long (:expires-ms c)))
                (fail :expired "credential expired")

                (> (long (:issued-at-ms c)) (+ (long now-ms) max-clock-skew-ms))
                (fail :not-yet-valid "issued in the future")

                (not= (:agent-id c) (agent-part caller-id))
                (fail :agent-mismatch "credential names another agent")

                :else {:ok c})))))
      (catch Exception e
        (fail :malformed (str "unverifiable: " (ex-message e)))))))

;; =============================================================================
;; Policy
;; =============================================================================

(def modes #{:observe :enforce})

(defn decide
  "What a request's identity is worth. Pure.

   Input:
     :mode          :observe or :enforce; anything else reads as :observe.
     :claimant      what the host's registry says the caller id is:
                      :spawned      a registered spawned agent
                      :coordinator  a coordinator session, which has no
                                    parent to mint for it
                      :unknown      anything else
     :verification  nil (no credential), {:ok claims} or {:error reason}.

   Output:
     :verified?  true only for a credential that verified. A credential that
                 failed is NEVER identity, in either mode.
     :allow?     false only under :enforce, for a request that claims a
                 registered spawned agent's id without a valid credential.
     :anomaly    nil, :missing or :invalid: what the host logs and counts.
     :reason     text, when anomalous."
  [{:keys [mode claimant verification]}]
  (let [enforce?  (= :enforce mode)
        verified? (contains? verification :ok)
        failed?   (contains? verification :error)
        spawned?  (= :spawned claimant)
        anomaly   (cond
                    failed?                        :invalid
                    (and spawned? (not verified?)) :missing
                    :else                          nil)]
    (cond-> {:verified? verified?
             :allow?    (not (and enforce? spawned? (not verified?)))
             :anomaly   anomaly}
      (= :missing anomaly) (assoc :reason "the caller claims a spawned agent's id and carries no credential")
      (= :invalid anomaly) (assoc :reason (str "credential refused: " (name (:error verification)))))))
