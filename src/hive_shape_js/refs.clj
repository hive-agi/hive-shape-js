;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.refs
  "Every reference site of one indexed declaration, as hive-shape's
   RefsAnswer, through the compiler's own `ts.LanguageService`
   `findReferences`.

   RESOLVED, NOT LEXICAL: a site is an identifier the compiler binds to the
   declaration, so a name inside a string or a comment is never a site, and
   a same-named declaration elsewhere is never one either. Re-exports and
   import bindings are followed by the compiler.

   Sites are `[col, end-col)` on a 1-based line, END-EXCLUSIVE. Exactly one
   is `:def`: the site at the declaration's NAME token, which this tier reads
   from the index rather than from the compiler's definition span (an import
   alias is a definition to the compiler too). A site whose text is not the
   name (an aliased `import { X as Y }` renames the binding, so `Y` is not a
   splice of `X`) is left out, since a rename splices the name.

   `:confidence`: the definition is `1.0`; a use the compiler bound to it is
   `likely` (0.9) in TypeScript; in JavaScript, where the binding of a member
   reached through an untyped receiver is the compiler's inference, a member
   use is `member-use` (0.5)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.calc.ids :as ids]
            [hive-shape-js.index :as index]
            [hive-shape-js.port :as port]))

(def ^:const likely 0.9)
(def ^:const member-use 0.5)
(def ^:const unlikely 0.3)

(def ^:private js-extensions #{"js" "mjs" "cjs" "jsx"})

(defn- js-file?
  [rel]
  (contains? js-extensions
             (str/lower-case (or (second (re-find #"\.([^./]+)$" (str rel))) ""))))

(defn find-decl
  "The declaration `id` names among `decls-of`'s files, or nil."
  [{:keys [files]} id]
  (some (fn [{:keys [decls]}] (some #(when (= id (:id %)) %) decls)) files))

(defn sites
  "The helper's refs answer plus the declaration it was asked about -> the
   RefsAnswer sites. Pure."
  [decl answer]
  (let [nm (:name decl)
        def-key [(:file decl) (:name-line decl) (:name-col decl)]
        member? (boolean (:parent decl))
        rows (->> (:sites answer)
                  (filter #(= nm (:text %)))
                  (map (fn [s]
                         (let [def? (= def-key [(:file s) (:line s) (:col s)])]
                           {:file (str (:file s))
                            :line (:line s)
                            :col (:col s)
                            :end-col (:end-col s)
                            :kind (if def? :def :use)
                            :text nm
                            :confidence (cond def? 1.0
                                              (and member? (js-file? (:file s))) member-use
                                              :else likely)})))
                  (sort-by (juxt (comp #(if (= :def %) 0 1) :kind) :file :line :col))
                  vec)]
    (if (some #(= :def (:kind %)) rows)
      rows
      (into [{:file (:file decl) :line (:name-line decl) :col (:name-col decl)
              :end-col (:name-end-col decl) :kind :def :text nm :confidence 1.0}]
            rows))))

(defn refs
  "Every site of the declaration `id` under `root`, addressed by the id
   `index-module` minted, answering a RefsAnswer or `{:error :reason}`.

   opts: `:host` (an IAstSource, default `jsast/*host*`)."
  [root id opts]
  (let [host (or (:host opts) jsast/*host*)
        parsed (ids/parse id)
        dir (io/file (str root))]
    (cond
      (not (and parsed (not (str/blank? (:name parsed)))))
      {:error :refs/unreadable-id
       :reason (str "not an id this tier mints: " (pr-str id))}

      (not (.isDirectory dir))
      {:error :refs/invalid-root
       :reason (str "not a directory: " (pr-str (str root)))}

      :else
      (let [abs (.getAbsolutePath dir)
            a (try (port/index-of host abs)
                   (catch Throwable t {:error :refs/host-failed :reason (ex-message t)}))]
        (if (:error a)
          a
          (let [ds (index/decls-of (str root) a)
                d (find-decl ds id)]
            (cond
              (nil? d)
              {:error :refs/unknown-id
               :reason (str "no declaration under " (str root) " has the id " (pr-str id))}

              (not (:name-line d))
              {:error :refs/no-name-token
               :reason (str (pr-str id) " has no name token to find references of")}

              :else
              (let [r (try (port/refs-of host abs (:file d) (:name d)
                                         {:line (:name-line d) :col (:name-col d)})
                           (catch Throwable t {:error :refs/host-failed :reason (ex-message t)}))]
                (if (:error r)
                  r
                  {:root (str root)
                   :id (str id)
                   :name (:name d)
                   :sites (sites d r)
                   :errors (vec (concat (:errors ds) (map str (:errors r))))})))))))))

(defn def-site-of
  "The one `:def` site among an answer's sites, or nil."
  [answer]
  (first (filter (comp #{:def} :kind) (:sites answer))))
