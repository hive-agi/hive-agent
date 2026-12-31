(ns hive-agent.llm.message-test
  "Invariant: a canonical message reads identically whatever key style or role
   spelling its producer used. These readers are the single vocabulary the
   wire codecs and the tool-pair verifier share, so a gap here reappears as an
   opaque provider 400."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-agent.llm.message :as msg]))

;; =============================================================================
;; mget — key-style tolerance
;; =============================================================================

(deftest mget-reads-either-key-style
  (testing "keyword key"
    (is (= "user" (msg/mget {:role "user"} :role))))
  (testing "string key"
    (is (= "user" (msg/mget {"role" "user"} :role))))
  (testing "keyword wins when both are present"
    (is (= "kw" (msg/mget {:role "kw" "role" "str"} :role))))
  (testing "absent key and non-map"
    (is (nil? (msg/mget {} :role)))
    (is (nil? (msg/mget nil :role)))
    (is (nil? (msg/mget "not-a-map" :role)))))

;; =============================================================================
;; role — canonicalization
;; =============================================================================

(deftest role-canonicalizes
  (testing "string, keyword and mixed case all canonicalize"
    (is (= "user" (msg/role {:role "user"})))
    (is (= "user" (msg/role {:role :user})))
    (is (= "user" (msg/role {:role "User"})))
    (is (= "user" (msg/role {"role" "USER"}))))
  (testing "absent or blank role is nil, never a fabricated default"
    (is (nil? (msg/role {})))
    (is (nil? (msg/role {:content "orphan"})))
    (is (nil? (msg/role {:role ""})))))

(deftest known-role-set
  (testing "the canonical set is exactly the four roles the format admits"
    (is (= #{"user" "assistant" "system" "tool"} msg/known-roles))
    (is (every? msg/known-role? msg/known-roles))
    (is (not (msg/known-role? "developer")))
    (is (not (msg/known-role? nil)))))

;; =============================================================================
;; content accessors
;; =============================================================================

(deftest content-accessors-tolerate-both-styles
  (testing "content"
    (is (= "hi" (msg/content {:content "hi"})))
    (is (= "hi" (msg/content {"content" "hi"}))))
  (testing "tool-calls defaults to empty, never nil"
    (is (= [] (msg/tool-calls {})))
    (is (= [{:id "t1"}] (msg/tool-calls {:tool_calls [{:id "t1"}]})))
    (is (= [{"id" "t1"}] (msg/tool-calls {"tool_calls" [{"id" "t1"}]}))))
  (testing "tool-call-id"
    (is (= "t1" (msg/tool-call-id {:tool_call_id "t1"})))
    (is (= "t1" (msg/tool-call-id {"tool_call_id" "t1"})))
    (is (nil? (msg/tool-call-id {})))))

(deftest text-of-flattens-content
  (testing "a string passes through"
    (is (= "hi" (msg/text-of "hi"))))
  (testing "a block vector contributes its text blocks, either key style"
    (is (= "ab" (msg/text-of [{:type "text" :text "a"} {:type "text" :text "b"}])))
    (is (= "ab" (msg/text-of [{"type" "text" "text" "a"} {"type" "text" "text" "b"}]))))
  (testing "non-text blocks contribute nothing"
    (is (= "a" (msg/text-of [{:type "text" :text "a"}
                             {:type "tool_use" :id "t1" :name "f"}]))))
  (testing "nil is the empty string, not nil"
    (is (= "" (msg/text-of nil)))))

;; =============================================================================
;; Properties
;; =============================================================================

(def ^:private gen-role-token
  (gen/elements ["user" "assistant" "system" "tool"]))

(defspec role-is-key-style-invariant 100
  (prop/for-all [r gen-role-token
                 c gen/string-alphanumeric]
    (= (msg/role {:role r :content c})
       (msg/role {"role" r "content" c})
       (msg/role {:role (keyword r) :content c})
       r)))

(defspec role-of-a-known-role-is-always-known 100
  (prop/for-all [r gen-role-token]
    (msg/known-role? (msg/role {:role r}))))

(defspec accessors-never-throw 100
  (prop/for-all [m (gen/one-of [(gen/return nil)
                                gen/string-alphanumeric
                                gen/small-integer
                                (gen/map gen/keyword gen/string-alphanumeric)])]
    (do (msg/role m) (msg/content m) (msg/tool-calls m) (msg/tool-call-id m)
        true)))
