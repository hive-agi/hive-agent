;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.auth.auth-code-listener
  "Loopback HTTP listener for OAuth authorization callback — Layer 3.

   ISP-narrow protocol: `start!` (bind a server, return control handle)
   and `stop!` (idempotent shutdown). Single-shot — the listener
   delivers one callback then refuses further requests.

   Implementation uses `com.sun.net.httpserver.HttpServer`, the JDK
   built-in HTTP server. No new deps. ~50 lines of glue. GraalVM-
   friendly. The hive-agent project has no ring/jetty/http-kit; we
   refuse to add one for ~50 lines of callback handling.

   Trust boundary: `state` is validated INSIDE the listener. A
   request with mismatched/missing state is rejected at the wire
   (returns 400 to the browser, delivers an err to the await
   promise). The `expected-state` cofx is part of the listener's
   construction, not threaded from the FSM after the fact — bad
   state never leaves this layer.

   Why a protocol over a function: callers want a `stop-fn` they can
   invoke from a finally block. Wrapping in a record with explicit
   start/stop makes the lifecycle visible at the call site rather
   than hidden in a closure."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-agent.auth.schema :as as])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress URLDecoder]
           [java.util.concurrent Executors TimeUnit]))

;; =============================================================================
;; Query parsing — pure
;; =============================================================================

(defn ^:private url-decode ^String [^String s]
  (URLDecoder/decode s "UTF-8"))

(m/=> url-decode [:=> [:cat :string] :string])

(defn parse-query-string
  "Parse a `?key=value&...` query string into a string-keyed map.
   Returns {} for nil/empty input. Repeated keys: last wins (callers
   should not send repeated OAuth params)."
  [^String query]
  (if (or (nil? query) (str/blank? query))
    {}
    (into {}
          (for [pair  (str/split query #"&")
                :when (seq pair)
                :let  [[k v] (str/split pair #"=" 2)]]
            [(url-decode k) (url-decode (or v ""))]))))

(def CallbackParams
  "A parsed callback query: string keys to decoded string values."
  [:map-of :string :string])

(m/=> parse-query-string [:=> [:cat [:maybe :string]] CallbackParams])

(defn classify-callback
  "Classify a parsed callback param map against `expected-state`.

   Returns hive-dsl.result. Variants:
     ok  → {:code \"...\" :state \"...\"}
     err → :auth.callback/missing-code
           :auth.callback/state-mismatch
           :auth.callback/provider-error  (with :error + :error-description)"
  [params ^String expected-state]
  (cond
    (get params "error")
    (r/err :auth.callback/provider-error
           {:provider-error      (get params "error")
            :error-description   (get params "error_description")
            :error-uri           (get params "error_uri")})

    (not (get params "code"))
    (r/err :auth.callback/missing-code
           {:received-keys (vec (keys params))})

    (not= (get params "state") expected-state)
    (r/err :auth.callback/state-mismatch
           {:received (get params "state")
            :expected-prefix (subs expected-state 0 (min 8 (count expected-state)))})

    :else
    (r/ok {:code (get params "code") :state (get params "state")})))

(def CallbackResult
  "What classify-callback delivers to the await promise."
  [:or
   [:map [:ok [:map [:code :string] [:state :string]]]]
   [:map [:error [:enum :auth.callback/provider-error
                  :auth.callback/missing-code
                  :auth.callback/state-mismatch]]]])

(m/=> classify-callback [:=> [:cat CallbackParams :string] CallbackResult])

;; =============================================================================
;; HTML responses — minimal, copy-paste safe
;; =============================================================================

(def ^:private success-html
  "<!doctype html><html><head><meta charset='utf-8'><title>hive-agent</title></head><body style='font-family:sans-serif;text-align:center;padding:4em;'><h2>Login complete</h2><p>You can close this tab and return to your terminal.</p></body></html>")

(defn ^:private error-html [^String reason]
  (str "<!doctype html><html><head><meta charset='utf-8'><title>hive-agent</title></head><body style='font-family:sans-serif;text-align:center;padding:4em;'><h2>Login failed</h2><p>" reason "</p><p>You can close this tab and retry from your terminal.</p></body></html>"))

(m/=> error-html [:=> [:cat :string] :string])

(defn ^:private respond!
  [^HttpExchange exchange ^long status ^String body-str]
  (let [body-bytes (.getBytes body-str "UTF-8")]
    (.add (.getResponseHeaders exchange) "Content-Type" "text/html; charset=utf-8")
    (.sendResponseHeaders exchange status (alength body-bytes))
    (with-open [os (.getResponseBody exchange)]
      (.write os body-bytes))))

(m/=> respond!
  [:=> [:cat [:fn {:gen/schema :nil :gen/fmap (fn [_] (proxy [HttpExchange] []))}
              #(instance? HttpExchange %)]
        :int :string]
   :nil])

;; =============================================================================
;; Protocol
;; =============================================================================

(defprotocol IAuthCodeListener
  (start! [this opts]
    "Bind a loopback server. Returns hive-dsl.result wrapping the
     control handle:

       :port         — bound port (echoed for the case port=0 was passed)
       :await-fn     — 0-arg fn; blocks until callback or returns timeout
       :stop-fn      — 0-arg fn; idempotent shutdown

     Required opts:
       :expected-state — for CSRF validation; bad state yields
                         err and returns 400 to the browser
     Optional opts:
       :port          — bind port; 0 = OS-chosen free port (default 0)
       :timeout-ms    — await-fn returns err :auth.callback/timeout
                        after this; default 120000")
  (stop! [this handle]
    "Idempotent shutdown of the handle returned by start!. Returns
     hive-dsl.result/ok nil regardless of whether already stopped."))

;; =============================================================================
;; JdkHttpServerListener — production
;; =============================================================================

(defn ^:private build-handler
  "Construct the HttpHandler that fires once, validates state, and
   delivers the result to `result-promise`."
  [result-promise expected-state]
  (reify HttpHandler
    (handle [_ exchange]
      (let [^HttpExchange ex exchange
            uri (.getRequestURI ex)
            path (.getPath uri)]
        (cond
          (not= "/callback" path)
          (respond! ex 404 (error-html (str "Unknown path: " path)))

          (realized? result-promise)
          (respond! ex 410 (error-html "Callback already received."))

          :else
          (let [params (parse-query-string (.getQuery uri))
                cls    (classify-callback params expected-state)]
            (deliver result-promise cls)
            (if (r/ok? cls)
              (respond! ex 200 success-html)
              (respond! ex 400 (error-html (str (:error cls)))))))))))

(m/=> build-handler
  [:=> [:cat [:fn {:gen/schema :nil :gen/fmap (fn [_] (promise))} #(instance? clojure.lang.IPending %)]
        :string]
   [:fn {:gen/schema :nil :gen/fmap (fn [_] (build-handler (promise) "state"))}
    #(instance? HttpHandler %)]])

(defrecord JdkHttpServerListener []
  IAuthCodeListener

  (start! [_ {:keys [expected-state port timeout-ms]
              :or {port 0 timeout-ms 120000}}]
    (r/try-effect*
     :auth.listener/bind-failed
     (let [server         (HttpServer/create (InetSocketAddress. "127.0.0.1" (int port)) 0)
           result-promise (promise)
           executor       (Executors/newSingleThreadExecutor)
           started?       (atom true)
           stop-fn        (fn []
                            (when (compare-and-set! started? true false)
                              (try (.stop server 0) (catch Exception _))
                              (try (.shutdownNow executor) (catch Exception _))))
           await-fn       (fn []
                            (let [v (deref result-promise timeout-ms ::timeout)]
                              (if (= v ::timeout)
                                (r/err :auth.callback/timeout {:after-ms timeout-ms})
                                v)))]
       (.createContext server "/callback"
                       (build-handler result-promise expected-state))
       (.setExecutor server executor)
       (.start server)
       {:port      (.getPort (.getAddress server))
        :await-fn  await-fn
        :stop-fn   stop-fn})))

  (stop! [_ {:keys [stop-fn]}]
    (when stop-fn (stop-fn))
    (r/ok nil)))

;; =============================================================================
;; StubAuthCodeListener — test seam
;; =============================================================================

(defrecord StubAuthCodeListener [will-deliver]
  IAuthCodeListener
  (start! [_ {:keys [_expected-state]}]
    (r/ok {:port 0
           :await-fn (fn [] will-deliver)
           :stop-fn  (fn [] nil)}))
  (stop! [_ _handle] (r/ok nil)))

;; =============================================================================
;; Constructors
;; =============================================================================

(defn default-listener
  "Production listener — JDK built-in HttpServer."
  []
  (->JdkHttpServerListener))

(defn stub-listener
  "Test-only listener. `will-deliver` should be a hive-dsl.result that
   the await-fn returns synchronously when called.

   Usage:
     (stub-listener (r/ok {:code \"abc\" :state \"xyz\"}))
     (stub-listener (r/err :auth.callback/timeout {}))"
  [will-deliver]
  (->StubAuthCodeListener will-deliver))

(def Listener
  "An IAuthCodeListener implementation (the port the FSM drives)."
  [:fn {:gen/schema :nil
        :gen/fmap   (fn [_] (->StubAuthCodeListener {:ok {:code "c" :state "s"}}))}
   #(satisfies? IAuthCodeListener %)])

(m/=> default-listener [:=> [:cat] Listener])

(m/=> stub-listener [:=> [:cat as/AnyResult] Listener])
