(ns hive-agent.swarm.mcp-tool-json-params-test
  "Structured dispatch params must survive a route whose schema has no slot for
   them. `swarm ling-wave dispatch` is such a route: the live swarm tool does not
   declare `providers`, so an MCP client sends the array as its JSON TEXT.
   Before this was pinned, `wave-spec-from-params` mapped `normalize-provider`
   over that string's characters and `kget` threw
   `contains? not supported on type: java.lang.Character` out of the raw leaf."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.swarm.mcp-tool :as mt]
            [hive-agent.swarm.wave-params :as wp]))

(def ^:private spec-from wp/wave-spec-from-params)

(def ^:private providers
  [{"provider" "venice" "model" "deepseek-v4-flash" "cwd" "/work/a"}
   {"provider" "venice" "model" "kimi-k2-7-code" "count" 2 "cwd" "/work/b"}])

(defn- refusal [resp]
  (when (:isError resp) (edn/read-string (:text resp))))

(deftest json-text-providers-build-the-same-spec-as-data
  (is (= (spec-from {:task "t" :providers providers})
         (spec-from {:task "t" :providers (json/write-str providers)})))
  (is (= [:venice :venice]
         (mapv :provider (:providers (spec-from {:task "t" :providers (json/write-str providers)}))))))

(deftest json-text-tasks-decode
  (is (= ["a" "b"]
         (:tasks (spec-from {:tasks (json/write-str ["a" "b"]) :strategy "zip"
                             :providers providers})))))

(deftest numeric-strings-coerce
  (let [spec (spec-from {:task "t" :member_timeout_ms "600000"
                         :providers [{"provider" "venice" "count" "3"}]})]
    (is (= 600000 (:member-timeout-ms spec)))
    (is (= 3 (-> spec :providers first :count)))))

(deftest the-string-false-does-not-share-a-profile
  (is (not (contains? (spec-from {:task "t" :providers providers :allow_shared_profile "false"})
                      :allow-shared-profile?)))
  (is (:allow-shared-profile? (spec-from {:task "t" :providers providers :allow_shared_profile "true"}))))

(deftest malformed-params-are-refused-not-thrown
  (testing "each malformed shape answers :wave/invalid-spec naming the param"
    (doseq [[params param] [[{:task "t" :providers "[{\"provider\": "} "providers"]
                            [{:task "t" :providers "\"venice\""} "providers"]
                            [{:task "t" :providers {"provider" "venice"}} "providers"]
                            [{:task "t" :providers ["venice"]} "providers"]
                            [{:task "t" :providers providers :member_timeout_ms "soon"} "member_timeout_ms"]]]
      (let [body (refusal (mt/handle-dispatch params))]
        (is (= :wave/invalid-spec (:error body)) (pr-str params))
        (is (= param (get-in body [:details :param])) (pr-str params))))))

(def ^:private gen-provider
  (gen/let [provider (gen/elements ["venice" "openrouter" "groq"])
            model    (gen/one-of [(gen/return nil) gen/string-alphanumeric])
            cnt      (gen/one-of [(gen/return nil) (gen/choose 1 4)])
            cwd      (gen/one-of [(gen/return nil) (gen/fmap #(str "/w/" %) gen/string-alphanumeric)])]
    (cond-> {"provider" provider}
      model (assoc "model" model)
      cnt   (assoc "count" cnt)
      cwd   (assoc "cwd" cwd))))

(defspec json-projection-is-transparent 100
  (prop/for-all [ps (gen/vector gen-provider 1 5)]
    (= (spec-from {:task "t" :providers ps})
       (spec-from {:task "t" :providers (json/write-str ps)}))))
