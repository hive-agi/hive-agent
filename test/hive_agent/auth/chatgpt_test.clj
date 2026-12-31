(ns hive-agent.auth.chatgpt-test
  "Facets for the pure half of hive-agent.auth.chatgpt. Tokens are unsigned
   fixture JWTs built here; no auth.json is read and no endpoint is called."
  (:require [clojure.data.json :as json]
            [hive-agent.auth.chatgpt :as cg]
            [hive-schemas.test :refer [deftrifecta-from-schema]])
  (:import [java.util Base64]))

(defn- fake-jwt
  "An unsigned JWT carrying CLAIMS. A fixture, never a real token."
  [claims]
  (let [enc #(.encodeToString (.withoutPadding (Base64/getUrlEncoder)) (.getBytes ^String % "UTF-8"))]
    (str (enc "{\"alg\":\"none\"}") "." (enc (json/write-str claims)) ".sig")))

(def ^:private Token
  "A fixture token with an `exp` (seconds), or with no expiry at all."
  [:string {:gen/schema [:maybe [:int {:min 0 :max 4000000000}]]
            :gen/fmap   #(fake-jwt (if % {:exp %} {:sub "fixture"}))}])

(deftrifecta-from-schema needs-refresh?
  hive-agent.auth.chatgpt/needs-refresh?
  {:in        [:cat Token [:int {:min 0 :max 4000000000000}]]
   :out       :boolean
   :rel       (fn [[tok now] out]
                (let [exp (:exp (cg/jwt-claims tok))]
                  (= out (or (nil? exp) (<= (* 1000 exp) (+ now cg/refresh-margin-ms))))))
   :num-tests 200})

(deftrifecta-from-schema refresh-request
  hive-agent.auth.chatgpt/refresh-request
  {:in  [:cat :string]
   :out [:map [:grant_type [:= "refresh_token"]] [:refresh_token :string] [:client_id :string]]
   :rel (fn [[rt] out] (= out {:grant_type "refresh_token" :refresh_token rt :client_id cg/client-id}))})

(deftrifecta-from-schema merge-refreshed
  hive-agent.auth.chatgpt/merge-refreshed
  {:in        [:cat [:maybe cg/Auth] [:maybe cg/RefreshResponse] :int]
   :out       [:map [:tokens cg/Tokens] [:last_refresh :string]]
   ;; a token the response omits keeps the prior one; the stamp is NOW
   :rel       (fn [[auth resp now] out]
                (and (every? #(= (get-in out [:tokens %]) (or (get resp %) (get-in auth [:tokens %])))
                             [:access_token :id_token :refresh_token])
                     (= (str now) (:last_refresh out))))
   :num-tests 200})
