;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.imports
  "The file's DEPENDENCY DECLARATIONS: ES import specifiers and declarations.

   ## How an ImportPath is spelled

   An ImportPath is spelled the way JavaScript spells it in a file header:

   - a BARE module specifier, `./store` or `node:fs`: the whole module. `:remove`
     drops every import declaration from it; `:add` introduces a side-effect
     import `import './store';` when none from it exists.
   - an IMPORT DECLARATION, `import { a, b as c } from './x'`,
     `import type { T } from './t'`, `import D from 'm'`,
     `import * as ns from 'm'`, `import 'm'`: exactly those bindings. `:add`
     merges named and default bindings into an existing import of the same
     module and the same `type`-ness, or inserts a new declaration in sorted
     position in the leading import block. `:remove` drops those bindings and
     the declaration once nothing is left of it.

   `import type` stays distinct from a value import: a type binding is never
   merged into a value declaration nor the reverse. Side-effect imports and
   namespace imports are never merged into. A declaration whose clause this
   namespace cannot read (a comment inside the braces, import attributes) is
   left alone by binding edits and still dropped by a bare-module removal.

   CommonJS `require` is a stated limit of the tier: a path spelled with
   `require(` is refused by name rather than half-edited.

   The compiler, not a pattern, locates the declarations (their character
   spans come from `jsast`), and the edited source must still parse clean
   whenever the input did."
  (:require [clojure.string :as str]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.edit :as edit]
            [hive-shape.lang.schema :as ls]))

;; =============================================================================
;; Reading one declaration's text (pure)
;; =============================================================================

(def ^:private decl-re
  "An import declaration: optional `type`, optional clause, the module in
   quotes, optional semicolon. `import type from 'm'` is a DEFAULT binding
   named `type`, hence the lookahead."
  #"(?s)\A\s*import\s+(?:(type)\s+(?!from\b))?(?:(.*?)\s+from\s+)?(['\"])([^'\"]+)\3\s*(;)?\s*\z")

(def ^:private ident "[A-Za-z_$][\\w$]*")

(def ^:private clause-re
  (re-pattern (str "(?s)\\A(?:(" ident ")\\s*(?:,\\s*|\\z))?"
                   "(?:\\*\\s*as\\s+(" ident ")|\\{([^}]*)\\})?\\s*\\z")))

(def ^:private spec-re
  (re-pattern (str "(?s)\\A(?:(type)\\s+(?=\\S))?([\\w$]+|'[^']*'|\"[^\"]*\")"
                   "(?:\\s+as\\s+(" ident "))?\\z")))

(defn- read-spec
  [s]
  (when-let [[_ t nm as] (re-matches spec-re (str/trim s))]
    (cond-> {:name nm}
      t (assoc :type? true)
      as (assoc :as as))))

(defn- read-clause
  "The bindings of an import clause, or nil when it cannot be read."
  [clause]
  (when-let [[_ dflt ns braces] (re-matches clause-re (str/trim clause))]
    (let [raw (when braces (remove str/blank? (str/split braces #",")))
          specs (map read-spec raw)]
      (when (and (or dflt ns braces) (every? some? specs))
        (cond-> {:named (vec specs)
                 :braces? (some? braces)
                 :multiline? (boolean (and braces (str/includes? braces "\n")))
                 :indent (or (when braces (second (re-find #"\n([ \t]+)\S" braces)))
                             "  ")}
          dflt (assoc :default dflt)
          ns (assoc :ns ns))))))

(defn read-import
  "One import declaration's text as data, or nil when it is not one this
   namespace can read. A side-effect import has `:side-effect? true`."
  [text]
  (when-let [[_ t clause q module semi] (re-matches decl-re (str text))]
    (let [base {:module module :quote q :semi? (some? semi) :type? (some? t)}]
      (if (nil? clause)
        (when-not t (assoc base :side-effect? true :named []))
        (when-let [c (read-clause clause)]
          (merge base c))))))

(defn- render-spec
  [{:keys [name as type?]}]
  (str (when type? "type ") name (when as (str " as " as))))

(defn render-import
  "An import declaration's text from its data. Inverse of `read-import` up to
   whitespace: a multi-line brace list stays multi-line, one name per line
   with a trailing comma, at the indentation it was read with."
  [{:keys [module quote semi? type? side-effect? default ns named multiline? indent]}]
  (let [q (or quote "'")
        from (str q module q (when semi? ";"))
        braces (when (seq named)
                 (if multiline?
                   (str "{\n" (apply str (map #(str (or indent "  ") (render-spec %) ",\n") named)) "}")
                   (str "{ " (str/join ", " (map render-spec named)) " }")))
        parts (remove nil? [default (when ns (str "* as " ns)) braces])]
    (if (or side-effect? (empty? parts))
      (str "import " from)
      (str "import " (when type? "type ") (str/join ", " parts) " from " from))))

(defn- refusal
  [error reason & {:as more}]
  (merge {:error error :reason reason} more))

(defn read-path
  "One ImportPath as data: `{:module m :bare? true}` for a bare module
   specifier, the `read-import` data for a declaration, or a refusal."
  [path]
  (let [p (str/trim (str path))]
    (cond
      (re-find #"\brequire\s*\(" p)
      (refusal :imports/commonjs-unsupported
               (str "CommonJS require is a stated limit of the JS tier; only ES "
                    "import declarations are edited: " (pr-str path)))

      (re-find #"^import\b" p)
      (or (read-import p)
          (refusal :imports/unreadable-path
                   (str "not an import declaration this tier can read: " (pr-str path))))

      (re-find #"[\s;'\"`(){}]" p)
      (refusal :imports/unreadable-path
               (str "a bare module specifier carries no quotes, spaces or punctuation: "
                    (pr-str path)))

      :else {:module p :bare? true})))

;; =============================================================================
;; Locating the declarations (the compiler's spans)
;; =============================================================================

(defn- parse-source
  "The helper's answer for `source`: TypeScript first, TSX when TypeScript
   reports diagnostics and TSX does not (a JSX buffer), as `edit` does."
  [source]
  (let [a (jsast/parse-of source {:lang :ts})]
    (if (or (:error a) (empty? (:diagnostics a)))
      a
      (let [b (jsast/parse-of source {:lang :ts :script-kind "tsx"})]
        (if (and (not (:error b)) (empty? (:diagnostics b))) b a)))))

(defn located
  "Every top-level import declaration of `source` in source order, each
   `{:start :end :text}` plus its `read-import` data under `:import` (nil when
   unreadable), or a refusal when the source could not be parsed."
  [source]
  (let [a (parse-source source)]
    (if (:error a)
      a
      (vec (for [{:keys [kind start end name]} (:declarations a)
                 :when (= "ImportDeclaration" kind)
                 :let [text (subs source start end)]]
             {:start start :end end :text text
              :module (str/replace (str name) #"^['\"]|['\"]$" "")
              :import (read-import text)})))))

(defn- line-start [^String s i]
  (let [j (.lastIndexOf s "\n" (int (dec i)))] (inc j)))

(defn- line-end
  "Index just past the newline ending the line holding `i`, or the length."
  [^String s i]
  (let [j (.indexOf s "\n" (int i))] (if (neg? j) (count s) (inc j))))

(defn- delete-span
  "`source` without [start, end); the whole line(s) go when the declaration
   is alone on them, so no blank line is left where it stood."
  [^String source start end]
  (let [ls (line-start source start)
        le (line-end source end)
        alone? (and (str/blank? (subs source ls start))
                    (str/blank? (subs source end (max end (dec le))))
                    (or (= le (count source)) (= \newline (.charAt source (dec le)))))]
    (if alone?
      (str (subs source 0 ls) (subs source le))
      (str (subs source 0 start) (subs source end)))))

(defn- splice-span
  [^String source start end text]
  (str (subs source 0 start) text (subs source end)))

;; =============================================================================
;; Bindings (pure)
;; =============================================================================

(defn- spec-key
  "A named binding's identity: its name, its local alias and whether it is a
   type binding, either by `import type` or by an inline `type`."
  [decl-type? {:keys [name as type?]}]
  [name as (boolean (or decl-type? type?))])

(defn- strip
  "`imp` without the bindings of `path`, or nil when nothing is left of it."
  [imp path]
  (let [gone (set (map #(spec-key (:type? path) %) (:named path)))
        named (vec (remove #(gone (spec-key (:type? imp) %)) (:named imp)))
        imp' (cond-> (assoc imp :named named)
               (and (:default path) (= (:default path) (:default imp))
                    (= (:type? path) (:type? imp))) (dissoc :default)
               (and (:ns path) (= (:ns path) (:ns imp))
                    (= (:type? path) (:type? imp))) (dissoc :ns))]
    (when (or (:default imp') (:ns imp') (seq named))
      imp')))

(defn- missing
  "The bindings of `path` that none of `imps` (one module's readable
   declarations) already has, as path data, or nil when all are present."
  [path imps]
  (let [have (set (mapcat (fn [i] (map #(spec-key (:type? i) %) (:named i))) imps))
        named (vec (remove #(have (spec-key (:type? path) %)) (:named path)))
        has? (fn [k] (some #(and (= (k path) (k %)) (= (:type? path) (:type? %))) imps))
        p (cond-> (assoc path :named named)
            (and (:default path) (has? :default)) (dissoc :default)
            (and (:ns path) (has? :ns)) (dissoc :ns))]
    (when (or (:default p) (:ns p) (seq named)) p)))

(defn- merge-target?
  "True when the bindings of `p` may be folded into declaration `imp`."
  [imp p]
  (and imp (not (:side-effect? imp)) (not (:ns imp)) (not (:ns p))
       (= (:type? imp) (:type? p))
       (not (and (:default p) (:default imp)))
       ;; `import type` names a default or a brace list, never both
       (not (and (:type? p) (or (:default p) (:default imp))))))

(defn- fold
  [imp p]
  (cond-> (update imp :named (fnil into []) (:named p))
    (:default p) (assoc :default (:default p))
    (seq (:named p)) (assoc :braces? true)))

;; =============================================================================
;; One op against the source
;; =============================================================================

(defn- of-module [locs module] (filter #(= module (:module %)) locs))

(defn remove-one
  "`source` without the import `p` (read-path data) names. Declarations are
   rewritten from the last to the first so earlier spans stay valid."
  [source locs p]
  (reduce (fn [s {:keys [start end import]}]
            (cond
              (:bare? p) (delete-span s start end)
              (nil? import) s
              :else (if-let [left (strip import p)]
                      (splice-span s start end (render-import left))
                      (delete-span s start end))))
          source
          (reverse (of-module locs (:module p)))))

(def ^:private header-line
  "A line that belongs in front of the first import: a shebang, a comment, a
   directive such as 'use strict', or a blank line."
  #"^(?:#!.*|\s*(?://.*|/\*.*|\*.*|['\"]use [\w ]+['\"];?\s*)?)$")

(defn- top-of-file
  "Where a first import goes: after the header lines, before the first line
   of code. Answers `[index blank-after?]`."
  [^String source]
  (let [ls (str/split source #"\n" -1)
        n (count (take-while #(re-matches header-line %) (butlast ls)))
        ;; give back trailing blank lines so the import sits after the header
        n (- n (count (take-while str/blank? (reverse (take n ls)))))
        idx (reduce + (map #(inc (count %)) (take n ls)))]
    [(min idx (count source))
     (not (str/blank? (nth ls n "")))]))

(defn- style
  "The quote and semicolon style of the file's first readable import."
  [locs]
  (let [i (some :import locs)]
    {:quote (or (:quote i) "'") :semi? (if i (:semi? i) true)}))

(defn- insert-new
  "`source` with `decl` (import data) inserted in sorted position among the
   leading import block, or at the top of a file that has none."
  [^String source locs decl]
  (let [text (render-import (merge decl (style locs)))
        m (:module decl)]
    (if (empty? locs)
      (let [[i blank?] (top-of-file source)
            sep (if (and (pos? i) (not= \newline (.charAt source (dec i)))) "\n" "")]
        (str (subs source 0 i) sep text "\n" (when (and blank? (< i (count source))) "\n")
             (subs source i)))
      (if-let [after (first (filter #(pos? (compare (:module %) m)) locs))]
        (let [i (line-start source (:start after))]
          (str (subs source 0 i) text "\n" (subs source i)))
        (let [i (line-end source (:end (last locs)))
              nl (if (= \newline (.charAt source (dec i))) "" "\n")]
          (str (subs source 0 i) nl text "\n" (subs source i)))))))

(defn add-one
  "`source` with the import `p` (read-path data) present: merged into a
   declaration of the same module and `type`-ness when one can take it,
   otherwise a new declaration in sorted position. Already present is a no-op."
  [source locs p]
  (let [mine (of-module locs (:module p))]
    (if (:bare? p)
      (if (seq mine)
        source
        (insert-new source locs {:module (:module p) :side-effect? true :named []}))
      (if-let [want (missing p (keep :import mine))]
        (if-let [{:keys [start end import]} (first (filter #(merge-target? (:import %) want) mine))]
          (splice-span source start end (render-import (fold import want)))
          (insert-new source locs want))
        source))))

;; =============================================================================
;; The entry
;; =============================================================================

(defn edit-imports
  "Apply `ops` to `source`'s import declarations: `:remove` first, then
   `:add`, each path against the source the previous one left. Answers
   `{:ok source}`, or a refusal: ops that are not an ImportOps, a path this
   tier cannot read (CommonJS `require` by name), a source the compiler
   cannot be asked about, or an edit whose output no longer parses clean."
  [source ops]
  (if-not (ls/valid-import-ops? ops)
    {:error :imports/not-import-ops
     :reason (str "not an ImportOps: " (pr-str ops))}
    (let [steps (concat (map #(vector :remove %) (:remove ops))
                        (map #(vector :add %) (:add ops)))
          read (map (fn [[op p]] [op (read-path p)]) steps)
          bad (first (filter (comp :error second) read))]
      (cond
        (not (string? source))
        {:error :hive-shape-js/not-source
         :reason (str "edit-imports wants source text, got " (pr-str (type source)))}

        bad (second bad)

        (empty? read) {:ok source}

        :else
        (let [before (parse-source source)
              out (when-not (:error before)
                    (reduce (fn [s [op p]]
                              (let [locs (located s)]
                                (if (:error locs)
                                  (reduced locs)
                                  ((if (= op :remove) remove-one add-one) s locs p))))
                            source read))]
          (cond
            (:error before) before
            (map? out) out
            (= out source) {:ok source}
            (and (empty? (:diagnostics before))
                 (seq (:diagnostics (parse-source out))))
            {:error :imports/edit-broke-the-source
             :reason "the edited source no longer parses clean; nothing was changed"
             :diagnostics (:diagnostics (parse-source out))}
            :else {:ok out}))))))
