;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.swarm.card-claims
  "`agent claim-cards`: claim a batch of kanban cards for the caller, all or
   none.

   The host claims ONE card atomically (hive-mcp.tools.kanban.events/
   dispatch-claim!) and its ok does not prove the caller holds the card: a
   done card answers ok with nothing written, and so does a card held by the
   caller's parent. So every card is read before and after, and only the
   holder read back counts.

   The host has no verb that clears or hands over a claim, and its steal does
   not take a claim from the caller's own lineage. The one safe route is a
   move of a card in todo to todo: no transition, claim cleared. Hence:
     - a claim is undone, or taken over from the parent, only in todo
     - a card in doing or review is claimed only when it is the one card to
       take, because its claim could not be undone

   Two limits, both visible in the answer:
     - An undo is not exact. A claim given back to its earlier holder gets a
       new :since (`restored`), and an undo can fail (`not_undone`, with who
       holds the card now).
     - Reads and writes are separate commits. Calls of this verb run one at a
       time in the process, but an `agent spawn` or a `kanban update` can
       still change a card between them. Each card is therefore read again
       after its claim and after its undo, and an ok says what that read
       found, not that nothing changed since.

   One limit the answer does NOT show: the release clears whatever claim it
   finds. When a third agent steals the card between our last read and our
   release, its claim is erased, and that agent and the caller are both told
   ok. Only a release in the host that checks the expected owner can close
   this; it would replace `host-hand-over!`.

   Pure: `relation`, `refusal-why`, `plan`, `task-ids`. Effects go through
   `Ports`."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-agent.sixth-sense.arm :as arm]
            [hive-agent.swarm.kinship :as kinship]
            [hive-agent.swarm.response :refer [mcp-error mcp-json]]
            [hive-agent.tools.caller :as caller]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]))

;; ── contracts ────────────────────────────────────────────────────────────────

(def Relation
  "Who holds a card, seen from the caller. :unknown: it could not be read."
  [:enum :free :caller :parent :live :dead :unknown])

(def Card
  "A card as read. A nil :status is a card the store does not have."
  [:map [:id :string] [:status [:maybe :string]] [:holder [:maybe :string]]
   [:since [:maybe :string]] [:relation Relation]])

(def Who [:map [:caller :string] [:parent [:maybe :string]]])

(def Opts [:map [:take-from-parent? {:optional true} [:maybe :boolean]]])

(def Refusal
  [:map [:id :string] [:holder [:maybe :string]] [:since [:maybe :string]] [:why :string]])

(def Answer
  ":restored are the cards given back to their earlier holder under a new
   :since, :not_undone the cards whose undo failed, with their holder now."
  [:map [:ok :boolean] [:claimed [:sequential :string]] [:refused [:sequential Refusal]]
   [:restored {:optional true}
    [:sequential [:map [:id :string] [:holder :string] [:since [:maybe :string]]]]]
   [:not_undone {:optional true} [:sequential Refusal]]])

(def Ports
  "What the verb needs of the host. :claim! and :hand-over! answer a map that
   carries :error and :message when they failed.
     :read-card     (fn [id]) -> {:status :holder :since}, nil when absent
     :claim!        (fn [{:task-id :owner}])
     :hand-over!    (fn [{:task-id :to}]) takes the claim off a card in todo
                    and claims it for :to, or for nobody when :to is nil. The
                    one place that knows how; a release or transfer verb of
                    the host would replace it.
     :holder-live?  (fn [owner])
     :same-session? (fn [a b]) do two coordinator ids name one session
     :parent-of     (fn [agent-id]) -> the agent whose call spawned it, as the
                    host recorded it, or nil. Not the `parent` a spawn names:
                    that one is routing and may be anybody"
  [:map [:read-card ifn?] [:claim! ifn?] [:hand-over! ifn?]
   [:holder-live? ifn?] [:same-session? ifn?] [:parent-of ifn?]])

;; ── pure ─────────────────────────────────────────────────────────────────────

(def max-batch
  "The most cards one call takes. A call holds the lock of this verb over all
   its reads and writes, so a long one would stall every other caller."
  50)

(defn- json-text? [x]
  (and (string? x) (str/starts-with? (str/trim x) "[")))

(defn- json-list
  "The JSON array TEXT holds, or nil when it is not valid JSON."
  [text]
  (try (json/read-str text) (catch Exception _ nil)))

(defn task-ids
  "TASK_IDS as a sorted vector of distinct ids: a collection, a JSON array as
   text, or text separated by commas or spaces."
  [task_ids]
  (let [ids (cond
              (json-text? task_ids) (json-list task_ids)
              (string? task_ids)    (str/split task_ids #"[,\s]+")
              :else                 task_ids)]
    (into [] (comp (map str) (map str/trim) (remove str/blank?) (distinct))
          (sort (map str ids)))))

(defn- ids-problem
  "Why TASK_IDS, read as IDS, cannot be claimed, or nil."
  [task_ids ids]
  (cond
    (and (json-text? task_ids) (nil? (json-list task_ids)))
    "task_ids starts with [ but is not valid JSON"

    (empty? ids)
    "task_ids is required (array of kanban card ids)"

    (< max-batch (count ids))
    (str "task_ids names " (count ids) " cards, and one call takes at most " max-batch)))

(defn relation
  "Who HOLDER is to the caller. SAME? compares two owner ids, LIVE? measures
   one."
  [{:keys [same? live?]} {:keys [caller parent]} holder]
  (cond
    (nil? holder)                       :free
    (same? holder caller)               :caller
    (and parent (same? holder parent))  :parent
    (live? holder)                      :live
    :else                               :dead))

(defn- todo? [card] (= "todo" (:status card)))

(defn- parent-why
  [{:keys [status holder] :as card} take-from-parent?]
  (cond
    (not take-from-parent?)
    (str "held by your parent " holder "; pass take_from_parent=true to take it over")
    (not (todo? card))
    (str "held by your parent " holder " and in " status
         ": the host can hand over a claim only in todo")))

(defn refusal-why
  "Why CARD may not be claimed, or nil. :several? says the call takes more
   than one card."
  [{:keys [status holder relation] :as card} {:keys [several? take-from-parent?]}]
  (cond
    (nil? status)     "no kanban card has this id"
    (= "done" status) "the card is done, and a done card is never claimed"
    :else
    (case relation
      :caller nil
      :parent (parent-why card take-from-parent?)
      :live   (str "held by " holder ", which is still live")
      (when (and several? (not (todo? card)))
        (str "in " status ": its claim could not be undone if another card is refused; claim it alone")))))

(defn- refusal [card why]
  (assoc (select-keys card [:id :holder :since]) :why why))

(defn plan
  "What to do with CARDS: {:refused [Refusal ...]}, or {:take [Card ...]}, the
   ones the caller does not hold yet."
  [cards opts]
  (let [others  (into [] (remove #(= :caller (:relation %))) cards)
        opts    {:several? (< 1 (count others)) :take-from-parent? (:take-from-parent? opts)}
        refused (into [] (keep #(some->> (refusal-why % opts) (refusal %))) cards)]
    (if (seq refused) {:refused refused} {:take others})))

;; ── effects ──────────────────────────────────────────────────────────────────

(defn- attempt
  "(f arg), or an :error map when it throws."
  [f arg]
  (try (f arg)
       (catch Exception e
         {:error :card-claims/threw :message (or (ex-message e) (str (class e)))})))

(defn- same-owner? [ports a b]
  (or (= (kinship/canonical-id a) (kinship/canonical-id b))
      (boolean ((:same-session? ports) a b))))

(defn- look
  "Card ID as it is now. Throws when the store cannot be read."
  [ports who id]
  (let [{:keys [status holder since]} ((:read-card ports) id)]
    {:id id :status status :holder holder :since since
     :relation (relation {:same? #(same-owner? ports %1 %2) :live? (:holder-live? ports)}
                         who holder)}))

(defn- look-again
  "`look` after a write: a card that cannot be read is :unknown."
  [ports who id]
  (try (look ports who id)
       (catch Exception _
         {:id id :status nil :holder nil :since nil :relation :unknown})))

(defn- hand-over-if!
  "Hand card ID over to TO while it is in todo and held by RELATION, read
   again right before; an :error map otherwise."
  [ports who {:keys [id relation to]}]
  (let [now (look-again ports who id)]
    (if (and (todo? now) (= relation (:relation now)))
      (attempt (:hand-over! ports) {:task-id id :to to})
      {:error :card-claims/changed
       :message (str "the card changed meanwhile: " (or (:status now) "unreadable")
                     ", held by " (or (:holder now) "nobody"))})))

(defn- claim-failure
  "Why the claim answered RES did not make the caller the holder of card NOW."
  [{:keys [status holder relation]} {:keys [error message]}]
  (cond
    (= :unknown relation)                          "the card could not be read back"
    (and error (not= :kanban/claim-refused error)) (or message (str error))
    (= :dead relation)                             (str "held by " holder ", which is dead, but the host"
                                                        " keeps a claim for the lineage of its holder")
    holder                                         (str "held by " holder)
    (= "done" status)                              "the card was moved to done meanwhile"
    :else                                          "the host recorded no claim"))

(defn- take-one!
  "Claim CARD for the caller and read it again. nil when the caller holds it,
   else a Refusal naming the holder found."
  [ports {:keys [caller] :as who} {:keys [id relation]}]
  (let [res (if (= :parent relation)
              (hand-over-if! ports who {:id id :relation :parent :to caller})
              (attempt (:claim! ports) {:task-id id :owner caller}))
        now (look-again ports who id)]
    (when-not (= :caller (:relation now))
      (refusal now (claim-failure now res)))))

(defn- undo-step!
  "Give card BEFORE back to the holder it had, or to nobody. A card someone
   else holds by now is theirs and is left alone. An :error map when a step
   failed."
  [ports who {:keys [id holder]}]
  (case (:relation (look-again ports who id))
    :caller (hand-over-if! ports who {:id id :relation :caller :to holder})
    :free   (when holder (attempt (:claim! ports) {:task-id id :owner holder}))
    nil))

(defn- undo-one!
  "Undo the claim on card BEFORE and read the card again. nil when it is as it
   was, {:restored ..} when its holder has it back under a new :since, else
   {:not_undone ..} naming who holds it now."
  [ports who {:keys [id holder since] :as before}]
  (let [res   (undo-step! ports who before)
        now   (look-again ports who id)
        back? (if holder
                (and (:holder now) (same-owner? ports holder (:holder now)))
                (not (contains? #{:caller :unknown} (:relation now))))]
    (cond
      (:error res)
      {:not_undone (refusal now (or (:message res) (str (:error res))))}

      (not back?)
      {:not_undone (refusal now (claim-failure now nil))}

      (and holder (not= since (:since now)))
      {:restored (select-keys now [:id :holder :since])})))

(defn- refused-answer
  "The answer of a refused batch; UNDONE are the `undo-one!` outcomes."
  [refused undone]
  (let [restored   (into [] (keep :restored) undone)
        not-undone (into [] (keep :not_undone) undone)]
    (cond-> {:ok false :claimed [] :refused refused}
      (seq restored)   (assoc :restored restored)
      (seq not-undone) (assoc :not_undone not-undone))))

(defn run-batch!
  "Claim the cards IDS (sorted) for (:caller WHO), all or none. Everything
   that can be refused from a read is refused before the first write; at a
   refusal after that, the claims this call took are undone, last first."
  [ports who ids opts]
  (let [{:keys [refused take]} (plan (mapv #(look ports who %) ids) opts)]
    (if (seq refused)
      (refused-answer refused [])
      (loop [[card & more] take, taken ()]
        (if (nil? card)
          {:ok true :claimed (vec ids) :refused []}
          (if-let [no (take-one! ports who card)]
            (refused-answer [no] (mapv #(undo-one! ports who %) (cons card taken)))
            (recur more (cons card taken))))))))

(defonce ^:private batch-lock (Object.))

(defn claim-batch!
  "`run-batch!`, one call at a time in this process: two children of one
   parent could otherwise each release the claim the other just took."
  [ports who ids opts]
  (locking batch-lock (run-batch! ports who ids opts)))

;; ── the host ─────────────────────────────────────────────────────────────────

(def ^:private host-syms
  '{:get-entry     hive-mcp.vectordb.kanban-facade/get-entry-by-id
    :kanban-entry? hive-mcp.tools.kanban.predicates/kanban-entry?
    :normalize     hive-mcp.tools.kanban.predicates/normalize-status
    :status        hive-mcp.tools.kanban.transitions/current-status
    :claim-of      hive-mcp.tools.kanban.claim/claim-of
    :holder-live?  hive-mcp.tools.kanban.claim/holder-live?
    :same-session? hive-mcp.tools.kanban.claim/same-session?
    :records       hive-mcp.tools.kanban.claim/read-session-records
    :records-dir   hive-mcp.tools.kanban.claim/sessions-dir
    :claim!        hive-mcp.tools.kanban.events/dispatch-claim!
    :move!         hive-mcp.tools.kanban.events/dispatch-move!
    :get-slave     hive-mcp.swarm.datascript.queries/get-slave})

(defn- host-card
  "The Card facts of card ID through the host vars HOST, or nil when it is no
   kanban card. A store that answers a failure map throws."
  [{:keys [get-entry kanban-entry? normalize status claim-of]} id]
  (let [entry (get-entry id)]
    (when (and (map? entry) (false? (:success? entry)))
      (throw (ex-info (str "the kanban store could not be read for " id) {:id id})))
    (when (and entry (kanban-entry? entry))
      (let [{:keys [owner since]} (claim-of (:content entry))]
        {:status (normalize (status entry)) :holder owner :since since}))))

(defn- host-hand-over!
  "The :hand-over! port over hive-mcp, which has no verb for it: a move from
   todo to todo clears the claim, then :to claims the card. Between the two
   the card has no holder and anyone may take it. :internal? keeps the card's
   reset-context stamp. A card that was no longer in todo was really moved:
   that is an :error, never silent."
  [{:keys [move! claim!]} {:keys [task-id to]}]
  (let [res  (move! {:task-id task-id :new-status "todo" :internal? true})
        from (get-in res [:ok :kanban/track-movement :from])]
    (cond
      (:error res) res
      from         {:error :card-claims/moved
                    :message (str "the card was moved from " from
                                  " to todo while its claim was cleared")}
      to           (claim! {:task-id task-id :owner to})
      :else        res)))

(defn host-ports
  "The Ports over the hosting hive-mcp, or nil when it lacks one of them."
  []
  (let [host (update-vals host-syms try-resolve)]
    (when (every? some? (vals host))
      {:read-card     #(host-card host %)
       :claim!        (:claim! host)
       :hand-over!    #(host-hand-over! host %)
       :holder-live?  (:holder-live? host)
       :same-session? (fn [a b] ((:same-session? host) a b ((:records host) @(:records-dir host))))
       ;; never :slave/parent: any spawn may name any agent there
       :parent-of     #(:slave/spawned-by ((:get-slave host) %))})))

;; ── the verb ─────────────────────────────────────────────────────────────────

(defn- calling-agent
  "The ling whose tool call is running, else the transport's `_caller_id`, in
   its one spelling (no project or transport suffix); nil for none and for a
   coordinator lane that names no session."
  [{:keys [_caller_id]}]
  (kinship/canonical-id (arm/caller-id (or caller/*ling-id* _caller_id))))

(defn- answer->mcp [answer]
  (cond-> (mcp-json answer)
    (not (:ok answer)) (assoc :isError true)))

(defn- claim-for!
  [ports agent ids params]
  (try
    (let [parent (some-> ((:parent-of ports) agent) str not-empty)]
      (answer->mcp (claim-batch! ports {:caller agent :parent parent} ids
                                 {:take-from-parent? (contains? #{true "true"} (:take_from_parent params))})))
    (catch Exception e
      (mcp-error (str "claim-cards claimed nothing: " (or (ex-message e) (class e)))))))

(defn handle-claim-cards*
  "`handle-claim-cards` through PORTS (nil: the host has no kanban claims)."
  [ports params]
  (let [ids     (task-ids (:task_ids params))
        problem (ids-problem (:task_ids params) ids)
        agent   (calling-agent params)]
    (cond
      problem       (mcp-error problem)
      (nil? agent)  (mcp-error "claim-cards needs a caller: this call names no ling and no coordinator session")
      (nil? ports)  (mcp-error "this host has no kanban claims (hive-mcp.tools.kanban.events)")
      :else         (claim-for! ports agent ids params))))

(defn handle-claim-cards
  "MCP handler of `agent claim-cards`: claim the cards task_ids for the
   caller, all or none. Answers {ok, claimed, refused [{id holder since why}]}.
   A refused batch adds restored [{id holder since}] for a claim given back
   under a new since, and not_undone [{id holder since why}] for an undo that
   failed, naming who holds the card now."
  [params]
  (handle-claim-cards* (host-ports) params))

(m/=> task-ids [:=> [:cat :any] [:vector :string]])
(m/=> relation [:=> [:cat [:map [:same? ifn?] [:live? ifn?]] Who [:maybe :string]] Relation])
(m/=> refusal-why [:=> [:cat Card [:map [:several? {:optional true} :boolean]]] [:maybe :string]])
(m/=> plan [:=> [:cat [:sequential Card] Opts]
            [:map [:refused {:optional true} [:vector Refusal]] [:take {:optional true} [:vector Card]]]])
(m/=> run-batch! [:=> [:cat Ports Who [:sequential :string] Opts] Answer])
(m/=> claim-batch! [:=> [:cat Ports Who [:sequential :string] Opts] Answer])
(m/=> host-ports [:=> [:cat] [:maybe Ports]])
(m/=> handle-claim-cards* [:=> [:cat [:maybe Ports] [:maybe :map]] [:map [:type :string] [:text :string]]])
(m/=> handle-claim-cards [:=> [:cat [:maybe :map]] [:map [:type :string] [:text :string]]])
