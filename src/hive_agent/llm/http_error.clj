;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.llm.http-error
  "The text a failed OpenAI-compatible HTTP response carries, as kept on the
   thrown API error."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.loop.transcript.entry :as entry]
            [hive-system.pattern.core :as pattern]))

(def max-error-body-chars
  "Longest error body kept on a thrown API error."
  4096)

(defn error-body
  "The text of a non-2xx response BODY, at most `max-error-body-chars` long.
   A String passes through; a stream or byte array is read to its end and
   closed; nil or an unreadable body is \"\"."
  [body]
  (let [s (cond
            (nil? body)    ""
            (string? body) body
            :else          (try (slurp body)
                                (catch Exception _unreadable-body-is-empty
                                  ;; slurp closes what it read; an unreadable
                                  ;; stream is still ours to release.
                                  (when (instance? java.io.Closeable body)
                                    (try (.close ^java.io.Closeable body)
                                         (catch Exception _already-closed nil)))
                                  "")))]
    (if (> (count s) max-error-body-chars) (subs s 0 max-error-body-chars) s)))

(def max-message-chars
  "Longest provider message an exception message quotes."
  300)

(def jwt-pattern
  "The named pattern of a JWT-shaped token: three base64url segments joined
   by dots, the first starting eyJ (an OAuth access token, e.g. Kimi's)."
  (do (pattern/register-pattern!
       #:pattern{:id   :hive-agent.redact/jwt
                 :expr "eyJ[A-Za-z0-9_-]{4,}\\.[A-Za-z0-9_-]{4,}\\.[A-Za-z0-9_-]*"})
      :hive-agent.redact/jwt))

(defn mask-jwts
  "S with every `jwt-pattern` occurrence replaced by \"<redacted>\"."
  [s]
  (reduce (fn [acc {:match/keys [start end]}]
            (str (subs acc 0 start) "<redacted>" (subs acc end)))
          s
          (reverse (:ok (pattern/scan jwt-pattern s)))))

(defn shown-text
  "S with its JWT-shaped tokens masked (`mask-jwts`), cut to
   `max-message-chars`, when it carries no other secret (a bearer token, key
   or secret-named field: `entry/redact-arguments` leaves it unchanged), else
   \"<redacted>\". nil or blank is nil."
  [s]
  (when (and (string? s) (not (str/blank? s)))
    (let [s   (mask-jwts s)
          cut (if (> (count s) max-message-chars) (subs s 0 max-message-chars) s)]
      (if (= cut (entry/redact-arguments cut)) cut "<redacted>"))))

(defn api-message
  "The message an OpenAI-compatible error BODY text carries (error.message,
   else a top-level message or a string error), or nil when BODY is not such JSON."
  [body]
  (let [parsed (try (json/read-str (str body))
                    (catch Exception _not-json nil))
        err    (when (map? parsed) (get parsed "error"))]
    (cond
      (and (map? err) (string? (get err "message"))) (get err "message")
      (string? err)                                  err
      (and (map? parsed) (string? (get parsed "message"))) (get parsed "message")
      :else nil)))

(defn api-error-message
  "The exception message for PROVIDER's non-2xx STATUS with error BODY text:
   the status, then the API's own message (`api-message`, through
   `shown-text`) when the body names one."
  [provider status body]
  (str (name provider) " API error: " status
       (when-let [m (shown-text (api-message body))] (str ": " m))))

(defn network-error-message
  "The exception message for PROVIDER's network failure with CAUSE-MESSAGE,
   shown through `shown-text`."
  [provider cause-message]
  (str (name provider) " network error"
       (when-let [m (shown-text cause-message)] (str ": " m))))
