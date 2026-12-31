;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-agent.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-agent.provider.wave
  "L2 Pipeline: route a wave's members, and a single ling's spawn ctx, onto
   runnable ProviderRefs.

   Every ctx passes through `ling-route/plan`; the one effect here is the
   injected :key-of port a table vendor's key route asks for its credential.
   A member is refused before it spawns, because an unroutable member
   otherwise dies on its first turn and the wave reports N dead lings instead
   of one bad argument."
  (:require [hive-agent.provider.catalog :as cat]
            [hive-agent.provider.ling-route :as lr]
            [hive-agent.provider.vendors :as vendors]
            [hive-dsl.result :as r]
            [hive-spi.addon.headless :as headless]
            [clojure.string :as str]
            [hive-agent.llm.router :as router]))

(defn resolve-member
  "Route one member (or a single ling's ctx) against ENV
   {:table :catalog :key-of :fallbacks :default-model :default-request :auth}.

   Ok: the ctx `ling-route/apply-route` wrote, plus :api-key when its route
   bills a table vendor's key. :key-of (fn [route-entry] -> key or nil),
   :fallbacks (fn [] -> model chain) and :default-model (fn [] -> the host's
   configured model id) are ports; absent, a table key route is refused
   :route/key-unavailable, no fallback chain is stamped and a model-less ctx
   gets its route's table default. :default-request is the {:provider :model}
   an unnamed member is routed as, or a 0-arg fn answering it (what
   `provider.host/routing-env` supplies through `default-request`), so a wave
   member naming neither provider nor model runs on the same default a single
   ling does. :auth is the default for a ctx with none of its own.
   The 3-arity routes against table T and catalog CAT with no ports."
  ([member t cat] (resolve-member member {:table t :catalog cat}))
  ([member {:keys [table catalog key-of fallbacks default-model default-request auth]}]
   (let [dflt (if (fn? default-request) (default-request) default-request)]
     (r/let-ok [p (lr/plan table catalog member
                           {:auth            auth
                            :default-request dflt
                            :default-model   (when default-model (default-model))
                            :fallback-models (when fallbacks (fallbacks))})]
       (lr/with-key p (when-let [e (:key-entry p)]
                        (when key-of (key-of e))))))))

(defn profile-refusal
  "nil, or the :wave/anthropic-no-profile refusal for resolved MEMBERS.

   A member whose route table T marks :profile-required? (its OAuth token
   lives in the process credential-store default, where a 401 force-refresh
   on an unset profile disturbs every other default-profile ling) needs
   :profile unless it carries :allow-shared-profile?. Every other route is
   exempt. The :hint names the offenders' vendors by their table :label."
  [t members]
  (let [vendor-of (fn [m] (get-in m [:provider/ref :provider/vendor]))
        offenders (into [] (keep-indexed
                            (fn [i m]
                              (let [{v :provider/vendor s :provider/substrate} (:provider/ref m)]
                                (when (and (vendors/profile-required? t v s)
                                           (nil? (:profile m))
                                           (not (:allow-shared-profile? m)))
                                  i))))
                        members)
        labels    (into (sorted-set)
                        (keep #(get-in t [(vendor-of (nth members %)) :label]))
                        offenders)]
    (when (seq offenders)
      (r/err :wave/anthropic-no-profile
             {:offenders offenders
              :hint      (str "give each " (str/join "/" labels)
                              " member a profile, or pass allow_shared_profile=true")}))))

(defn resolve-members
  "Resolve every member against ENV (see resolve-member), or refuse naming the
   first that could not route; then apply `profile-refusal` over ENV's table.
   The flag :allow-shared-profile? is consumed.

   The refusal is the wave's own, and it carries :cause, the L1 reason. Merging
   the inner result directly would let its :error silently replace this one.
   The 3-arity routes against table T and catalog CAT with no ports."
  ([members t cat] (resolve-members members {:table t :catalog cat}))
  ([members env]
   (loop [i 0 out [] xs (vec members)]
     (if (empty? xs)
       (or (profile-refusal (:table env) out)
           (r/ok (mapv #(dissoc % :allow-shared-profile?) out)))
       (let [res (resolve-member (first xs) env)]
         (if-let [m (:ok res)]
           (recur (inc i) (conj out m) (subvec xs 1))
           (r/err :wave/unroutable-member
                  (-> res
                      (dissoc :ok :error)
                      (assoc :cause        (:error res)
                             :member-index i
                             :member       (first xs))))))))))

(defn substrate-opts
  "The provider universe a wave is constructed with, derived from ONE routing
   ENV {:table :catalog :key-of? :fallbacks? :default-request?}.

   :known-providers is the set the spec gate admits; :resolve-fn routes what
   the gate admitted; :env is kept for `single-ling-backend`. All come from the
   same ENV so the gate and the resolver cannot disagree about what exists.
   Shaped for `ling-wave/->ling-wave`. The 2-arity is ENV {:table t :catalog cat}."
  ([t cat] (substrate-opts {:table t :catalog cat}))
  ([env]
   {:known-providers (cat/addressable (:table env) (:catalog env))
    :env             env
    :resolve-fn      (fn resolve-wave-members [members]
                       (resolve-members members env))}))
(defn route-ling
  "Route a single ling: its spawn CTX and SPAWN-OPTS against ENV, with the
   spawn's :auth (when the opts carry one) as the default. Result over
   [routed-ctx spawn-opts]: :auth is consumed, and the opts' :api-key (the
   host's key injection) survives only for a key-only vendor, whose key the
   LLM layer resolves itself."
  [env ctx spawn-opts]
  (r/let-ok [c (resolve-member ctx (assoc env :auth (:auth spawn-opts)))]
    (r/ok [c (cond-> (dissoc spawn-opts :auth)
               (contains? (:table env) (get-in c [:provider/ref :provider/vendor]))
               (dissoc :api-key))])))

(def refusal-detail-keys
  "The route-refusal fields that say what was asked and what to do, shown to
   the caller of a refused single ling or wave."
  [:vendor :provider :model :model-vendor :pin :auth :wanted :reachable :hint :fix :available :got])

(defn refusal
  "The ex-info a refused single-ling route throws. hive-mcp prints only the
   message, so the message names the cause and the fields that say what to do."
  [res]
  (let [detail (select-keys res refusal-detail-keys)]
    (ex-info (str "Ling cannot route: " (:error res)
                  (when (seq detail) (str " " (pr-str detail))))
             (assoc (dissoc res :ok :error) :error :ling/unroutable :cause (:error res)))))

(def routed-keys
  "The ctx keys routing writes; a dispatch ctx carries the spawn's values of these."
  [:provider/ref :provider :model :auth-mode :api-key :fallback-models])

(defn dispatch-ctx
  "The ctx a dispatch reaches the backend with. With ROUTED (the routed ctx
   the door kept for this id), the host's CTX with every `routed-keys` entry
   replaced by ROUTED's (a key ROUTED lacks is removed). Without it, CTX routed
   afresh against ENV. Result over the ctx."
  [env routed ctx]
  (if routed
    (r/ok (merge (apply dissoc ctx :auth routed-keys) (select-keys routed routed-keys)))
    (r/let-ok [[c _] (route-ling env ctx {})]
      (r/ok c))))

(defn door-call
  "What the single-ling door does with one host call, as data. VERB is
   :spawn, :dispatch or :kill; ROUTED is the routed ctx the door holds for
   CTX's id, or nil. Result over {:ctx :opts :keep}: the ctx and opts the
   backend is called with, and the routed ctx the door holds for that id
   afterwards (nil forgets it). A refused route is the route's error."
  [env routed verb ctx opts]
  (case verb
    :spawn    (r/let-ok [[c o] (route-ling env ctx opts)]
                (r/ok {:ctx c :opts o :keep c}))
    :dispatch (r/let-ok [c (dispatch-ctx env routed ctx)]
                (r/ok {:ctx c :opts opts :keep c}))
    :kill     (r/ok {:ctx ctx :opts opts :keep nil})))

(defn single-ling-backend
  "The backend the host's single-ling door reaches: BACKEND with every spawn
   and dispatch ctx routed first (`door-call` over the :env of OPTS, as built
   by substrate-opts), so a plain `agent spawn` runs on its vendor's OAuth
   subscription unless it names a key-only vendor, and every later dispatch
   runs on the route its spawn took. A refused route throws `refusal` before
   the backend is called. Kill forgets the id's route; status and interrupt
   pass through. OPTS without :env leaves BACKEND unchanged.

   ROUTES is the atom {ling-id routed-ctx} the door reads and writes; doors
   built over the same atom share every ling's route (production passes
   `door-routes/store`). The 2-arity owns a fresh atom."
  ([backend opts] (single-ling-backend backend opts (atom {})))
  ([backend opts routes]
   (if-let [env (:env opts)]
     (let [call! (fn [verb ctx o f]
                   (let [res (door-call env (get @routes (:id ctx)) verb ctx o)]
                     (if-let [{c :ctx o' :opts keep :keep} (:ok res)]
                       (let [out (f c o')]
                         (swap! routes #(if keep (assoc % (:id ctx) keep) (dissoc % (:id ctx))))
                         out)
                       (throw (refusal res)))))]
       (reify headless/IHeadlessBackend
         (headless-id [_] (headless/headless-id backend))
         (headless-spawn! [_ ctx spawn-opts]
           (call! :spawn ctx spawn-opts #(headless/headless-spawn! backend %1 %2)))
         (headless-dispatch! [_ ctx task-opts]
           (call! :dispatch ctx task-opts #(headless/headless-dispatch! backend %1 %2)))
         (headless-status [_ ctx ds-status]
           (headless/headless-status backend ctx ds-status))
         (headless-kill! [_ ctx]
           (call! :kill ctx nil (fn [c _] (headless/headless-kill! backend c))))
         (headless-interrupt! [_ ctx]
           (headless/headless-interrupt! backend ctx))))
     backend)))

(defn headless-registration
  "Opts the host's single-ling door registers under, built at registration
   time (never at ns load, so a provider added in config is admitted):
   :chat-points tells hive-mcp this backend reads spawn :resume and
   :chat-run-id, so it forwards them instead of refusing the spawn.
   :provides is every provider the door serves: the router's known provider
   keys plus the keyword spellings OPTS (`substrate-opts`) can route, so the
   host's spawn-mode gate refuses a provider no route serves. Every spelling
   of a vendor-table vendor (codex, chatgpt, gpt, google, agy, claude, kimi)
   is served too, opts or not: the door runs those subscriptions, so it must
   never declare it serves only Claude and OpenRouter."
  [opts]
  {:priority     10
   :capabilities #{:chat-points}
   :provides     (-> (set (router/known-provider-keys))
                     (into (keys (vendors/oauth-aliases vendors/seed-table)))
                     (into (filter keyword?) (:known-providers opts)))})

(defn substrate-tally
  "How many resolved members run on each substrate. The wave reports this so an
   operator can see what a run will be billed against before it starts."
  [members]
  (frequencies (keep (comp :provider/substrate :provider/ref) members)))
