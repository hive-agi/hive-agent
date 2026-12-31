;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.tools.agent.broadcast-test
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-agent.swarm.tools.agent.broadcast :as broadcast]))

(def rows
  [{:slave/id "mine" :slave/parent "coordinator:one" :slave/project-id "p"}
   {:slave/id "sibling" :slave/parent "coordinator:one" :slave/project-id "p"}
   {:slave/id "other" :slave/parent "coordinator:two" :slave/project-id "p"}
   {:slave/id "nested" :slave/parent "mine" :slave/project-id "p"}
   {:slave/id "foreign" :slave/parent "coordinator:two" :slave/project-id "q"}
   {:slave/id "dead" :slave/parent "coordinator:one" :slave/project-id "p"
    :slave/status :completed}])

(defn- stub-host [calls]
  {:all-slaves (constantly rows)
   :dispatch (fn [id prompt]
               (swap! calls conj [id prompt])
               {:text (json/write-str {:task-id (str "task-" id)})})})

(defn- data [result]
  (json/read-str (:text result) :key-fn keyword))

(deftest broadcasts-only-to-caller-children-by-default
  (let [calls (atom [])
        result (broadcast/handle-broadcast* (stub-host calls)
                                            {:prompt "brief" :_caller_id "coordinator:one"})]
    (is (= ["mine" "sibling"] (:recipient-ids (data result))))
    (is (= 2 (:delivered-count (data result))))
    (is (= [["mine" "brief"] ["sibling" "brief"]] @calls))
    (is (= ["task-mine" "task-sibling"] (:task-ids (data result))))))

(deftest explicit-audience-does-not-silently-escape-session
  (let [calls (atom [])
        host (stub-host calls)]
    (is (= ["mine" "sibling"] (:recipient-ids (data (broadcast/handle-broadcast*
                                                    host {:prompt "brief" :_caller_id "coordinator:one" :scope "session"})))))
    (is (= ["mine" "sibling"] (:recipient-ids (data (broadcast/handle-broadcast*
                                                    host {:prompt "brief" :_caller_id "mine" :scope "session"})))))
    (is (= ["mine" "nested" "other" "sibling"]
           (:recipient-ids (data (broadcast/handle-broadcast*
                                 host {:prompt "brief" :scope "project" :project_id "p"})))))
    (is (= ["foreign" "mine" "nested" "other" "sibling"]
           (:recipient-ids (data (broadcast/handle-broadcast* host {:prompt "brief" :scope "all"})))))))

(deftest absent-identity-and-empty-scope-send-nothing
  (let [calls (atom [])
        host (stub-host calls)]
    (doseq [params [{:prompt "brief"}
                    {:prompt "brief" :_caller_id "coordinator:lost"}
                    {:prompt "brief" :scope "project"}
                    {:prompt "brief" :scope "unknown" :_caller_id "coordinator:one"}]]
      (is (:isError (broadcast/handle-broadcast* host params))))
    (is (empty? @calls))))

(deftest partial-delivery-identifies-only-successful-recipients
  (let [host {:all-slaves (constantly rows)
              :dispatch (fn [id _]
                          (if (= id "mine")
                            {:isError true :text "busy"}
                            {:text (json/write-str {:task-id (str "task-" id)})}))}
        result (data (broadcast/handle-broadcast* host {:prompt "brief" :_caller_id "coordinator:one"}))]
    (is (= ["sibling"] (:recipient-ids result)))
    (is (= [{:id "mine" :reason "dispatch-refused" :error "busy"}] (:failed result)))
    (is (= 1 (:delivered-count result)))))

(deftest a-thrown-dispatch-names-the-target-and-the-cause
  (testing "an exception with no message still yields a reason (its class), and the cause chain"
    (let [host {:all-slaves (constantly rows)
                :dispatch (fn [id _]
                            (case id
                              "mine" (throw (ex-info "" {} (IllegalStateException. "ling process gone")))
                              "sibling" (throw (NullPointerException.))))}
          result (broadcast/handle-broadcast* host {:prompt "brief" :_caller_id "coordinator:one"})
          text (:text result)]
      (is (:isError result) "reaching nobody is an error, not an empty success")
      (is (clojure.string/includes? text "reached none of its 2 recipient(s)"))
      (is (clojure.string/includes? text "mine (dispatch-threw): clojure.lang.ExceptionInfo; caused by: ling process gone"))
      (is (clojure.string/includes? text "sibling (dispatch-threw): java.lang.NullPointerException")))))

(deftest a-silent-refusal-is-still-given-a-reason
  (let [host {:all-slaves (constantly rows)
              :dispatch (fn [id _]
                          (if (= id "mine")
                            {:isError true :text ""}
                            {:text nil}))}
        text (:text (broadcast/handle-broadcast* host {:prompt "brief" :_caller_id "coordinator:one"}))]
    (is (clojure.string/includes? text "mine (dispatch-refused): dispatch returned an error with no message"))
    (is (clojure.string/includes? text "sibling (bad-dispatch-result): dispatch returned no result text"))))

(deftest dispatch-outcome-is-structured
  (is (= {:id "x" :task-id "t"}
         (broadcast/dispatch-outcome (fn [_ _] {:text (json/write-str {:task-id "t"})}) "x" "p")))
  (is (= {:id "x" :reason :dispatch-refused :error "Agent not found: x"}
         (broadcast/dispatch-outcome (fn [_ _] {:isError true :text "Agent not found: x"}) "x" "p")))
  (is (= {:id "x" :reason :dispatch-threw :error "boom"}
         (broadcast/dispatch-outcome (fn [_ _] (throw (RuntimeException. "boom"))) "x" "p"))))

(deftest exception-reason-never-blank
  (is (= "java.lang.RuntimeException" (broadcast/exception-reason (RuntimeException.))))
  (is (= "outer; caused by: inner"
         (broadcast/exception-reason (ex-info "outer" {} (ex-info "inner" {}))))))

(deftest an-empty-scope-names-the-caller-and-the-parents-it-saw
  (let [text (:text (broadcast/handle-broadcast* (stub-host (atom []))
                                                 {:prompt "brief" :_caller_id "coordinator:lost"}))]
    (is (clojure.string/includes? text "for caller \"coordinator:lost\""))
    (is (clojure.string/includes? text "coordinator:one (2)")
        "the live lings' parents are listed, so a parent-id mismatch is visible")
    (is (not (clojure.string/includes? text "dead")))))

(deftest children-reach-every-ling-the-pulse-shows-under-the-caller
  (testing "a live ling the registry lost (no row, or a row the stale filter
            hid) but `ss pulse parent=<caller>` lists is still reached"
    (let [asked   (atom [])
          calls   (atom [])
          nudged  (atom [])
          host    {:all-slaves (constantly rows)
                   :beats (fn [parent]
                            (swap! asked conj parent)
                            (get {"coordinator:one" ["mine" "pin-a" "pin-b"]
                                  "coordinator:two" ["elsewhere"]}
                                 parent))
                   :dispatch (fn [id prompt]
                               (swap! calls conj [id prompt])
                               {:text (json/write-str {:task-id (str "task-" id)})})
                   :nudge (fn [id prompt]
                            (swap! nudged conj [id prompt])
                            {:type "text" :text (str "nudged " id)})}
          result  (data (broadcast/handle-broadcast* host {:prompt "halt" :_caller_id "coordinator:one"}))]
      (is (= ["mine" "pin-a" "pin-b" "sibling"] (:recipient-ids result)))
      (is (= 4 (:delivered-count result)))
      (is (= #{["mine" "halt"] ["sibling" "halt"]} (set @calls))
          "a ling with a registry row is dispatched to as before")
      (is (= #{["pin-a" "halt"] ["pin-b" "halt"]} (set @nudged))
          "a pulse-only ling has no row to dispatch to, so it is nudged")
      (is (= ["coordinator:one"] @asked) "only the caller's own lineage is read")
      (is (not-any? #{"elsewhere" "other" "foreign" "nested"} (:recipient-ids result))))))

(deftest pulse-lings-never-widen-the-audience
  (is (= ["mine" "pin-a" "sibling"]
         (broadcast/recipients rows "coordinator:one" "children" nil ["pin-a" "coordinator:one" "" "mine"]))
      "the caller itself and blank ids are never recipients")
  (is (= ["mine" "nested" "other" "sibling"]
         (broadcast/recipients rows nil "project" "p" ["pin-a"]))
      "project scope ignores pulse lings")
  (is (= ["mine" "pin-a" "sibling"]
         (broadcast/recipients rows "mine" "session" nil ["pin-a"]))
      "session scope adds the session's pulse lings")
  (is (= "coordinator:one" (broadcast/lineage-parent rows "mine" "session")))
  (is (nil? (broadcast/lineage-parent rows "coordinator:one" "all")))
  (testing "a host without :beats keeps the registry-only answer"
    (is (= ["mine" "sibling"] (broadcast/recipients rows "coordinator:one" "children" nil)))))
