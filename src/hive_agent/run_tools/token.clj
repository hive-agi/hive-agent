(ns hive-agent.run-tools.token
  "The one-time bearer token of a run-tools endpoint, as a value that cannot
   leak by accident: it prints, logs and str's as [REDACTED], so an ex-info,
   a log map or an archived record carrying it shows nothing. The raw string
   is read only through `reveal`, by the endpoint's auth check and by the
   attachment that hands it to the CLI."
  (:require [malli.core :as m])
  (:import [java.security MessageDigest SecureRandom]
           [java.util Base64]))

(deftype Token [^String value]
  Object
  (toString [_] "[REDACTED]")
  (equals [this other] (identical? this other))
  (hashCode [this] (System/identityHashCode this)))

(defmethod print-method Token [_ ^java.io.Writer w] (.write w "#token[REDACTED]"))

(defn token? [x] (instance? Token x))

(def ^:private rng (delay (SecureRandom.)))

(defn mint
  "A fresh token: 32 bytes of SecureRandom, base64url without padding."
  []
  (let [bytes (byte-array 32)]
    (.nextBytes ^SecureRandom @rng bytes)
    (->Token (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) bytes))))

(defn reveal
  "The raw token string. Callers put it on the wire, never in a log."
  [^Token t]
  (.-value t))

(defn matches?
  "True when PRESENTED (a string or nil) equals token T, compared in constant
   time."
  [^Token t presented]
  (boolean
   (and (string? presented)
        (MessageDigest/isEqual (.getBytes ^String (.-value t) "UTF-8")
                               (.getBytes ^String presented "UTF-8")))))

(m/=> token? [:=> [:cat :any] :boolean])
(m/=> mint [:=> [:cat] [:fn token?]])
(m/=> reveal [:=> [:cat [:fn token?]] :string])
(m/=> matches? [:=> [:cat [:fn token?] :any] :boolean])
