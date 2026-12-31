(ns hive-agent.llm.http-error-test
  "A failed OpenAI-compatible response keeps its body on the thrown error for
   every provider (Kimi included), streamed or not, capped in length."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-agent.llm.http-error :as http-error]
            [hive-agent.llm.openrouter :as openrouter]
            [hive-agent.loop.transcript.entry :as entry])
  (:import [java.io BufferedReader InputStreamReader]
           [java.net ServerSocket]
           [java.nio.charset StandardCharsets]))

(defn- bytes-of [^String s] (.getBytes s StandardCharsets/UTF_8))

(def ^:private kimi-400
  "{\"error\":{\"message\":\"Invalid model kimi\",\"type\":\"invalid_request_error\"}}")

(defn- stream-placeholder
  "Pre-fix: a streamed body was never read."
  [body]
  (if (string? body) body "<stream>"))

(defn- redacted [_body] "<redacted>")

(defn- untruncated [body]
  (cond (nil? body) "" (string? body) body :else (slurp body)))

(deftrifecta error-body-contract
  hive-agent.llm.http-error/error-body
  {:golden-path "test/golden/llm/http-error-body.edn"
   :cases       {:string      kimi-400
                 :nil         nil
                 :bytes       (bytes-of kimi-400)
                 :long-string (apply str (repeat 5000 "x"))
                 :long-bytes  (bytes-of (apply str (repeat 5000 "y")))}
   :xf          (fn [s] [(count s) (subs s 0 (min 80 (count s)))])
   :gen         (gen/one-of [(gen/return nil) gen/string
                             (gen/fmap bytes-of gen/string-alphanumeric)])
   :pred        #(and (string? %) (<= (count %) http-error/max-error-body-chars))
   :mutations   [["stream-placeholder" stream-placeholder]
                 ["redacted" redacted]
                 ["untruncated" untruncated]]})

(defn api-error-case
  "api-error-message for one [provider status body]."
  [[provider status body]]
  (http-error/api-error-message provider status body))

(def ^:private kimi-jwt
  "A JWT-shaped Kimi OAuth access token."
  "eyJhbGciOiJSUzI1NiIsInR5cCI6IkpXVCJ9.eyJzdWIiOiJraW1pLXVzZXIiLCJleHAiOjE3OTEwMDAwMDB9.c2lnbmF0dXJlLWJ5dGVz")

(def api-error-inputs
  {:kimi-message   [:kimi 400 kimi-400]
   :top-message    [:openrouter 402 "{\"message\":\"Insufficient credits\"}"]
   :string-error   [:groq 429 "{\"error\":\"rate limited\"}"]
   :bearer-echo    [:kimi 401 "{\"error\":{\"message\":\"bad header Bearer abcdefghijklmnopqrstuvwxyz012345\"}}"]
   :jwt-echo       [:kimi 401 (str "{\"error\":{\"message\":\"token " kimi-jwt " expired\"}}")]
   :not-json       [:kimi 502 "<html>Bad Gateway</html>"]
   :empty          [:chatgpt 500 ""]
   :truncated-json [:kimi 400 "{\"error\":{\"message\":\"cut"]})

(defn- always-redacted [[provider status body]]
  (str (name provider) " API error: " status
       (when (http-error/api-message body) ": <redacted>")))

(defn- secret-shown [[provider status body]]
  (str (name provider) " API error: " status
       (when-let [m (http-error/api-message body)] (str ": " m))))

(defn- jwt-shown
  "shown-text without JWT masking: only `entry/redact-arguments` decides."
  [[provider status body]]
  (str (name provider) " API error: " status
       (when-let [m (http-error/api-message body)]
         (str ": " (if (= m (entry/redact-arguments m)) m "<redacted>")))))

(defn- no-bearer? [s]
  (= s (entry/redact-arguments s)))

(defn- no-jwt? [s]
  (= s (http-error/mask-jwts s)))

(deftrifecta api-error-message-contract
  hive-agent.llm.http-error-test/api-error-case
  {:golden-path "test/golden/llm/api-error-message.edn"
   :cases       api-error-inputs
   :gen         (gen/elements (vals api-error-inputs))
   :pred        #(and (string? %) (str/includes? % " API error: ") (no-bearer? %) (no-jwt? %))
   :num-tests   50
   :mutations   [["always-redacted" always-redacted]
                 ["secret-shown"    secret-shown]
                 ["jwt-shown"       jwt-shown]]})

(deftest a-jwt-is-masked-and-the-rest-of-the-message-kept
  (is (= "kimi network error: token <redacted> expired"
         (http-error/network-error-message :kimi (str "token " kimi-jwt " expired")))))

(deftest a-network-failure-names-its-cause-unless-it-holds-a-secret
  (is (= "kimi network error: Connection refused"
         (http-error/network-error-message :kimi "Connection refused")))
  (is (= "kimi network error: <redacted>"
         (http-error/network-error-message :kimi "Authorization: Bearer abcdefghijklmnopqrstuvwxyz")))
  (is (= "kimi network error" (http-error/network-error-message :kimi nil))))

;; =============================================================================
;; Through the real HTTP boundary
;; =============================================================================

(defn- answering-server
  "A socket that answers every request with HTTP STATUS and BODY.
   Answers {:port n :close (fn [])}."
  [status ^String body]
  (let [ss (ServerSocket. 0)
        t  (doto (Thread.
                  (fn []
                    (try
                      (while (not (.isClosed ss))
                        (with-open [s (.accept ss)]
                          (let [in  (BufferedReader. (InputStreamReader. (.getInputStream s) StandardCharsets/UTF_8))
                                len (loop [len 0]
                                      (let [line (.readLine in)]
                                        (if (or (nil? line) (str/blank? line))
                                          len
                                          (recur (if (str/starts-with? (str/lower-case line) "content-length:")
                                                   (parse-long (str/trim (subs line 15)))
                                                   len)))))
                                _   (dotimes [_ len] (.read in))
                                out (.getOutputStream s)
                                b   (bytes-of body)]
                            (.write out (bytes-of (str "HTTP/1.1 " status " Bad Request\r\n"
                                                       "Content-Type: application/json\r\n"
                                                       "Content-Length: " (alength b) "\r\n"
                                                       "Connection: close\r\n\r\n")))
                            (.write out b)
                            (.flush out))))
                      (catch Exception _ nil))))
             (.setDaemon true)
             (.start))]
    {:port  (.getLocalPort ss)
     :close (fn [] (.interrupt t) (.close ss))}))

(deftest kimi-error-bodies-are-kept-streamed-or-not
  (let [{:keys [port close]} (answering-server 400 kimi-400)
        request @(resolve 'hive-agent.llm.openrouter/do-request-with-retry)
        url     (str "http://127.0.0.1:" port "/v1/chat/completions")
        failure (fn [stream?]
                  (try (request url :kimi {"Content-Type" "application/json"}
                                {:model "kimi" :messages []} stream?
                                {:conn-timeout 2000 :socket-timeout 5000})
                       nil
                       (catch clojure.lang.ExceptionInfo e e)))]
    (try
      (doseq [stream? [false true]]
        (testing (str "stream? " stream?)
          (let [e    (failure stream?)
                data (ex-data e)]
            (is (= 400 (:status data)))
            (is (= :kimi (:provider data)))
            (is (= kimi-400 (:body data)))
            (is (= "kimi API error: 400: Invalid model kimi" (ex-message e))
                "the message quotes the API's own error text, as the body does"))))
      (finally (close)))))
