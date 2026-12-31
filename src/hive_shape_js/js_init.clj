;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.js-init
  "The `hive.shape.js` IAddon: the JavaScript and TypeScript tiers, plugged
   into hive-shape.

   An ADAPTER and nothing else. `initialize!` puts this library's two
   descriptors into hive-shape's language-tier registry and `shutdown!` takes
   back only what this addon put there; a consumer reaches JS and TS through
   hive-shape, never by naming this library.

   Thread-safe, idempotent. Registers nothing at load."
  (:require [hive-addon.protocol :as proto]
            [hive-shape.lang.registry :as tiers]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.boundary.node :as node]
            [hive-shape-js.descriptor :as d]
            [malli.core :as m]))

(def ^:private languages (sort (keys d/descriptors)))

(defn- ours?
  "True when the registry currently holds THIS library's tier for `language`."
  [language]
  (= (get d/descriptors language) (tiers/tier language)))

(defn- register-all!
  "Register every descriptor. Answers `:registered`, `:already-there` or a
   refusal naming the language that failed.

   All or nothing: when a later language is refused, every language THIS call
   registered is retracted again, so a failed initialize leaves the registry
   as it found it (the addon is then not initialized and its shutdown would
   never retract them)."
  []
  (let [fresh (atom [])
        r (reduce
           (fn [acc language]
             (let [tier (get d/descriptors language)]
               (if (= tier (tiers/tier language))
                 acc
                 (try
                   (tiers/register! tier)
                   (swap! fresh conj language)
                   acc
                   (catch clojure.lang.ExceptionInfo e
                     (reduced
                      {:success? false
                       :errors [(str "hive-shape-js could not register " language ": "
                                     (ex-message e))]
                       :metadata (merge {:language language} (ex-data e))}))))))
           {:success? true
            :errors []
            :metadata {:languages (vec languages)
                       :file-extensions (into {} (map (fn [[l t]] [l (:extensions t)]) d/descriptors))
                       :entry-points (count (d/entry-symbols (get d/descriptors (first languages))))}}
           languages)]
    (when-not (:success? r)
      (doseq [language @fresh]
        (when (ours? language)
          (tiers/unregister! language))))
    r))

(defn- retract-all!
  "Unregister every language whose registry value is IDENTICAL to what this
   addon registered. A tier somebody else installed with `:replace?` is not
   ours to remove."
  []
  (doseq [language languages]
    (when (ours? language)
      (tiers/unregister! language))))

(defn- helper-probe
  "What the health report says about the analyzer helper."
  []
  (let [node? (node/available?)]
    (cond
      (not node?) {:available? false
                   :reason (str (name node/tool) " is not runnable: "
                                (:reason (node/unrunnable)))}
      :else (let [v (jsast/version)]
              (if (:error v)
                {:available? false :reason (str (:error v) ": " (:reason v))}
                {:available? true
                 :node (node/banner)
                 :typescript (:typescript v)})))))

(defn- make-addon
  [_constructor-config]
  (let [state (atom {:initialized? false})]
    (reify
      proto/IAddon
      (addon-id [_] "hive.shape.js")
      (addon-type [_] :native)
      (capabilities [_] #{:shape/lang-tier :health-reporting})

      (initialize! [_ _config]
        (if (:initialized? @state)
          {:success? true :already-initialized? true}
          (let [r (register-all!)]
            (when (:success? r)
              (reset! state {:initialized? true}))
            r)))

      (shutdown! [_]
        (when (:initialized? @state)
          (retract-all!))
        (reset! state {:initialized? false})
        nil)

      (tools [_] [])
      (excluded-tools [_] #{})
      (schema-extensions [_] {})

      (health [_]
        (cond
          (not (:initialized? @state))
          {:status :down :details {:reason "not initialized"}}

          (not (every? ours? languages))
          {:status :degraded
           :details {:reason "another tier holds a language this addon registers"
                     :languages (vec (remove ours? languages))}}

          :else
          (let [p (helper-probe)]
            ;; The tiers are registered and answering; the ANALYZER may not
            ;; be. Reported, so a health reader sees which.
            {:status (if (:available? p) :ok :degraded)
             :details (merge {:languages (vec languages)} p)})))

      (hooks [_] {}))))

(defn addon-ctor
  "Pure manifest constructor: config -> IAddon. The mounter owns registration
   and lifecycle; hive-shape-js never self-registers."
  [config]
  (make-addon config))

(m/=> ours? [:=> [:cat :keyword] :boolean])
(m/=> addon-ctor [:=> [:cat [:maybe :map]]
                  [:fn {:error/message "an IAddon"} proto/addon?]])
