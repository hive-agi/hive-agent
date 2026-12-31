(ns hive-agent.run-tools.handlers
  "Local handlers a scope may route a verb to instead of the host dispatcher
   (:scope/handlers in hive-agent.run-tools.scope). One is needed when the
   host tool cannot honour a guard all the way: the host web fetcher follows
   redirects it never re-checks, so `:public-fetch` fetches here and re-checks
   EVERY hop against the :public-url guard.

   Adding a handler is adding a `handle` method."
  (:require [basic-tools-mcp.web.text :as text]
            [clojure.string :as str]
            [hive-agent.run-tools.guards :as guards]
            [malli.core :as m])
  (:import [java.net URI]
           [java.net.http HttpClient HttpClient$Redirect HttpRequest HttpResponse
            HttpResponse$BodyHandlers]
           [java.time Duration]))

(defmulti handle
  "Run the call ARGS under handler KEY with guard context CTX. Return
   {:text :error?}; never throw."
  (fn [key _ctx _args] key))

(defmethod handle :default [key _ _]
  {:text (str "Error: no local handler " key) :error? true})

;; ---------------------------------------------------------------------------
;; :public-fetch

(def max-redirects 5)
(def max-body-chars 200000)

(def ^:private ^HttpClient client
  (delay (.. (HttpClient/newBuilder)
             (followRedirects HttpClient$Redirect/NEVER)
             (connectTimeout (Duration/ofSeconds 10))
             build)))

(defn http-send
  "Production HTTP port: one GET of URL, redirects NOT followed. Returns
   {:status :headers {lower-name [values]} :body string}."
  [url timeout-ms]
  (let [req (.. (HttpRequest/newBuilder (URI/create url))
                (timeout (Duration/ofMillis timeout-ms))
                (header "User-Agent" "hive-agent-run-tools/1")
                GET build)
        ^HttpResponse resp (.send ^HttpClient @client req (HttpResponse$BodyHandlers/ofString))]
    {:status  (.statusCode resp)
     :headers (into {} (map (fn [[k v]] [(str/lower-case k) (vec v)]))
                    (.map (.headers resp)))
     :body    (.body resp)}))

(defn redirect-target
  "The absolute URL RESPONSE redirects to from URL, or nil."
  [url {:keys [status headers]}]
  (when (#{301 302 303 307 308} status)
    (when-let [loc (first (get headers "location"))]
      (try (str (.resolve (URI. url) ^String loc))
           (catch Exception _ nil)))))

(defn- format-body [url {:keys [status headers body]}]
  (let [ct     (first (get headers "content-type"))
        raw    (str body)
        html?  (or (some-> ct str/lower-case (str/includes? "html"))
                   (str/starts-with? (str/triml raw) "<"))
        clean  (if html? (text/html->text raw) raw)
        capped (subs clean 0 (min max-body-chars (count clean)))]
    {:text   (str "HTTP " status " — " url "\n\n" capped)
     :error? (>= status 400)}))

(defn- safe-send [send url timeout-ms]
  (try (send url timeout-ms)
       (catch Exception e {:failure (.getMessage e)})))

(defn fetch
  "GET URL through SEND (the HTTP port), following at most `max-redirects`
   redirects and admitting EVERY hop through the :public-url guard under CTX
   first. Returns {:text :error?}."
  [send ctx url timeout-ms]
  (loop [current url hops 0]
    (let [admitted (guards/admit :public-url ctx current)]
      (if (guards/refused? admitted)
        {:text   (str "Error: " (:message admitted)
                      (when (pos? hops) (str " (after " hops " redirect(s))")))
         :error? true}
        (let [resp (safe-send send current timeout-ms)
              next-url (when-not (:failure resp) (redirect-target current resp))]
          (cond
            (:failure resp) {:text (str "Error: fetch failed: " (:failure resp)) :error? true}
            (and next-url (< hops max-redirects)) (recur next-url (inc hops))
            next-url {:text "Error: too many redirects." :error? true}
            :else (format-body current resp)))))))

(defmethod handle :public-fetch [_ ctx {:keys [url timeout_ms]}]
  (fetch (or (:http-send ctx) http-send) ctx url
         (if (and (integer? timeout_ms) (< 0 timeout_ms 60001)) timeout_ms 30000)))

(m/=> http-send [:=> [:cat :string :int] :map])
(m/=> redirect-target [:=> [:cat :string :map] [:maybe :string]])
(m/=> fetch [:=> [:cat ifn? :map :string :int] [:map [:text :string] [:error? :boolean]]])
