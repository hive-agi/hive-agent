;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.loop.inbox
  "A running loop's inbox: messages sent to a ling while its run is live
   (a coordinator nudge, an `ss reply`) wait here and are injected as user
   messages at the run's next turn boundary.

   The inbox is an atom over {:open? bool :msgs [msg]}. It is OPEN while the
   run can still take a message and CLOSED once the run has decided to end,
   atomically with that decision (`drain-or-close!`), so an offer either
   lands in a run that will read it or is refused and the sender knows to
   start a new run. No message is ever accepted into a run that has already
   stopped reading.

   ORIGIN is a structured value {:origin/kind :human|:agent|:coordinator
   :origin/principal str}, stamped by the transport that delivered the
   message and never read out of a message body: a JSON object a NATS
   publisher sends cannot choose its own origin. `inbound` takes the origin
   as an argument and renders the injected user message's header from it,
   escaping a leading \"[message from\" in the body so a body cannot forge the
   header (H1)."
  (:require [clojure.string :as str]))

(defn make
  "A fresh, open, empty inbox."
  []
  (atom {:open? true :msgs []}))

(def coordinator-origin
  "The origin of a message sent as plain text: a coordinator dispatch, an
   `ss reply`, a NATS inbox delivery. Stamped by the transport."
  {:origin/kind :coordinator :origin/principal "coordinator"})

(defn human-origin
  "The origin of a message a person sends through a vessel: kind :human,
   principal `principal` (default \"human\")."
  ([] (human-origin "human"))
  ([principal] {:origin/kind :human :origin/principal (str (or principal "human"))}))

(defn agent-origin
  "The origin of a message an agent sends: kind :agent, principal `principal`."
  [principal] {:origin/kind :agent :origin/principal (str principal)})

(def header-prefix
  "The words a forged header would begin with; a body that starts with them
   is escaped before it is injected."
  "[message from")

(defn escape-header
  "TEXT with a leading \"[message from\" neutralised (a backslash), so a body
   cannot forge the origin header. Pure."
  [text]
  (let [s (str text)]
    (if (str/starts-with? (str/lower-case s) (str/lower-case header-prefix))
      (str "\\" s)
      s)))

(defn origin-of
  "The structured origin MSG itself carries \u2014 a say! map's \u2014 else the
   coordinator origin. Reads only a map's :origin, never a body's text; a
   transport that must not honour a body origin stamps it explicitly instead
   (see `inbound`). Pure."
  [msg]
  (or (when (and (map? msg) (map? (:origin msg))) (:origin msg))
      coordinator-origin))

(defn inbound
  "MSG as a queued message, read as {:origin origin :text text}. ORIGIN is the
   transport's authenticated origin for this message and is used as-is \u2014 it
   is NEVER read from MSG, so a JSON object body carrying :origin or :from
   cannot choose it. A map carrying :text is its :text; anything else is the
   plain text (str MSG). Pure."
  ([msg] (inbound msg coordinator-origin))
  ([msg origin]
   {:origin (or origin coordinator-origin)
    :text   (if (and (map? msg) (contains? msg :text)) (str (:text msg)) (str msg))}))

(defn user-message
  "The user message an `inbound` message is injected as. A coordinator
   message is its text, its leading \"[message from\" escaped; any other
   origin is named on the first line, rendered from the structured origin, so
   the model, and the transcript entry the message is recorded as, both show
   where it came from. Pure."
  [{:keys [origin text]}]
  (let [kind      (:origin/kind origin)
        principal (str (:origin/principal origin))
        body      (escape-header text)]
    {:role    "user"
     :content (if (= :coordinator kind)
                body
                (str "[message from " principal "]\n" body))}))

(defn offer!
  "Queue MSG unless the inbox is closed. True when it was queued."
  [inbox msg]
  (let [[before _] (swap-vals! inbox (fn [{:keys [open?] :as s}]
                                       (if open? (update s :msgs conj msg) s)))]
    (boolean (:open? before))))

(defn drain!
  "Take every queued message (possibly none), leaving the inbox open."
  [inbox]
  (if inbox
    (let [[before _] (swap-vals! inbox assoc :msgs [])]
      (vec (:msgs before)))
    []))

(defn drain-or-close!
  "The end-of-run decision: take the queued messages, or, when there are
   none, close the inbox in the same step so nothing can arrive after the
   run decided to end."
  [inbox]
  (if inbox
    (let [[before _] (swap-vals! inbox (fn [{:keys [msgs] :as s}]
                                         (if (seq msgs)
                                           (assoc s :msgs [])
                                           (assoc s :open? false))))]
      (vec (:msgs before)))
    []))

(defn close!
  "Close the inbox; returns whatever was still queued (undelivered)."
  [inbox]
  (if inbox
    (let [[before _] (swap-vals! inbox assoc :open? false :msgs [])]
      (vec (:msgs before)))
    []))

(defn open?
  [inbox]
  (boolean (and inbox (:open? @inbox))))
