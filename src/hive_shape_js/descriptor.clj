;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.descriptor
  "What hive-shape-js can do for JavaScript and TypeScript, published as a
   VALUE.

   Requires no other namespace of this library, registers nothing, calls
   nothing at load. Entry points are SYMBOLS, not vars: a var would load the
   namespace it points at.

   TWO tiers, one library. `:javascript` claims js/mjs/cjs/jsx and
   `:typescript` claims ts/mts/cts/tsx; both point at the same entry
   namespaces, because the TypeScript compiler API parses both and the script
   kind is data (the file extension, or an `opts :lang` value), never a
   second code path."
  (:require [hive-shape.lang.schema :as ls]))

(defn- tier
  "One tier for `language` claiming `extensions`.

   `:formatter` is nil ON PURPOSE: JavaScript has no canonical formatter, so
   the oracle is the parser and an edit verifies when the result has zero
   syntactic diagnostics and the edited declaration re-parses to the same
   kind. prettier, biome and deno fmt get their say in `:check`, named when
   they refuse and never reported as passing when absent.

   `:extents` come from the compiler's own AST (`getStart`/`getEnd`), grown
   over the leading JSDoc and decorators, and a class, interface, enum or
   namespace member is an addressable declaration of its own.

   `:index` reports the declarations plus the import graph, `:refs` answers
   through `ts.LanguageService`, so a name in a string or a comment is never a
   site and each site states a `:confidence`. `:index` is the one entry each
   tier names for itself (`index-javascript` / `index-typescript`): its
   answer states a language, and a shared entry cannot tell which tier asked."
  [language extensions]
  {:language   language
   :extensions extensions
   :comment    {:line "//" :block ["/*" "*/"]}
   :render     {:file 'hive-shape-js.render/render-file
                :node 'hive-shape-js.render/render}
   :extent     'hive-shape-js.edit/decl-extent
   :edit       {:replace-decl      'hive-shape-js.edit/replace-decl
                :replace-decl-with 'hive-shape-js.edit/replace-decl-with
                :insert-decl-after 'hive-shape-js.edit/insert-decl-after
                :delete-decl       'hive-shape-js.edit/delete-decl}
   :verify     'hive-shape-js.edit/verify
   :validate   'hive-shape-js.schema/node?
   :formatter  nil
   :parse      'hive-shape-js.parse/parse
   :index      (symbol "hive-shape-js.index" (str "index-" (name language)))
   :refs       'hive-shape-js.refs/refs
   :check      'hive-shape-js.check/check-module
   :pattern    'hive-shape-js.rewrite/pattern
   :imports    'hive-shape-js.imports/edit-imports
   :evidence   {:contract 'hive-shape-js.evidence/contract
                :lower    'hive-shape-js.evidence/lower}})

(def javascript
  "The `:javascript` tier: js, mjs, cjs and jsx."
  (tier :javascript #{"js" "mjs" "cjs" "jsx"}))

(def typescript
  "The `:typescript` tier: ts, mts, cts and tsx."
  (tier :typescript #{"ts" "mts" "cts" "tsx"}))

(def descriptors
  "Both tiers this library registers, keyed by language."
  {:javascript javascript
   :typescript typescript})

(defn valid-descriptor?
  "True iff `d` conforms to hive-shape's LangTier."
  [d]
  (ls/valid-tier? d))

(defn entry-symbols
  "Every symbol `d` names, in one flat vector. Pure."
  [d]
  (ls/entry-symbols d))
