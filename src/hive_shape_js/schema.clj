;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.schema
  "The tier's DOMAIN: its value objects, as malli schemas.

   `:kind` is this tier's vocabulary (`hive-shape-js.vocab`, derived from the
   compiler), `:tag` is the compiler's own `ts.SyntaxKind` name (OPEN: the
   compiler grows). Every Decl carries `:src`, its own exact bytes, so a node
   renders back to what it came from.

   A parsed FILE is the SEGMENTS of the source: each declaration, and the
   raw gap between them, in order. That is what makes `render . parse` the
   identity — comments, blank lines, a shebang, a directive prologue and the
   author's own layout are bytes in a gap like any other, not something a
   renderer has to reconstruct."
  (:require [hive-shape-js.vocab :as vocab]
            [malli.core :as m]))

(def Lang
  "The two script kinds this library parses. The script kind is DATA: the
   file extension or an `opts :lang` value, never a second code path."
  [:enum :js :ts])

(def Extent
  "A declaration's span, 1-based and inclusive at both ends."
  [:map {:closed true}
   [:start-line pos-int?]
   [:end-line pos-int?]])

(def ^:const file-kind
  "The one kind that is a whole file rather than a declaration in one."
  :js/file)

(def ^:const gap-kind
  "The one kind that is OURS rather than the compiler's: the text between two
   declarations. The compiler's tree discards it, and a tier that discarded it
   too would delete every comment on the next rewrite that passed through."
  :js/gap)

(defn kind?
  "True iff `k` names a node kind this tier can hold: a kind the derived
   vocabulary produces, the gap, or the file."
  [k]
  (boolean (and (keyword? k)
                (or (= gap-kind k) (= file-kind k) (contains? (vocab/kinds) k)))))

(def Kind
  "A node kind: a keyword naming a class of the compiler's AST, or one of
   ours (`:js/gap`, `:js/file`)."
  [:fn {:error/message "not a JavaScript or TypeScript node kind"} #'kind?])

(def Decl
  "One addressable declaration.

   `:src` is the declaration's exact bytes, INCLUDING its leading JSDoc and
   its decorators, so an edit that replaces it replaces what documents it too
   and a render returns what the parse read.

   `:line`/`:end-line` are 1-based and inclusive; `:start`/`:end` are the
   compiler's character offsets, `:end` EXCLUSIVE, which is what a byte-exact
   slice is cut from. `:name-line`/`:name-col`/`:name-end-col` locate the NAME
   token when the declaration has one; a constructor, an index signature or a
   default-exported anonymous declaration has none, and the keys are then
   absent rather than guessed."
  [:map {:closed false}
   [:id :string]
   [:kind Kind]
   [:tag [:string {:min 1}]]
   [:name :string]
   [:module :string]
   [:src :string]
   [:line pos-int?]
   [:end-line pos-int?]
   [:start nat-int?]
   [:end nat-int?]
   [:exported :boolean]
   [:lang Lang]
   [:test :boolean]
   [:parent {:optional true} :string]
   [:name-line {:optional true} pos-int?]
   [:name-col {:optional true} pos-int?]
   [:name-end-col {:optional true} pos-int?]
   [:members {:optional true} [:sequential [:map]]]])

(def Gap
  "The text between two declarations, carried verbatim so it survives a
   round-trip. May be empty: two adjacent declarations with no space between
   them are a legitimate input and a legitimate gap."
  [:map {:closed false}
   [:kind [:= :js/gap]]
   [:segment [:= :gap]]
   [:src :string]])

(def Segment
  "What a file is a sequence of."
  [:or Gap Decl])

(def File
  "A parsed file: every byte of it, in order.

   `:src` is the whole source, so `render-file` has two independent paths to
   the same answer and the tests assert they agree: the concatenation of
   `:segments`, and this copy. A file whose segments were edited renders the
   segments; until then they ARE the source."
  [:map {:closed false}
   [:kind [:= :js/file]]
   [:src :string]
   [:lang Lang]
   [:module {:optional true} [:maybe :string]]
   [:path {:optional true} [:maybe :string]]
   [:segments [:sequential Segment]]
   [:decls [:sequential Decl]]
   [:diagnostics {:optional true} [:sequential :map]]])

(def Node
  "What `:validate` admits: a Decl, a Gap, or a whole file."
  [:or Decl Gap File])

(def Site
  "One occurrence of a name, as `refs` answers it. `:end-col` is
   END-EXCLUSIVE, so `[col, end-col)` on that line is exactly the name."
  [:map
   [:file :string]
   [:line pos-int?]
   [:col pos-int?]
   [:end-col pos-int?]
   [:kind [:enum :def :use]]
   [:text :string]
   [:confidence {:optional true} number?]])

(def valid-file? (m/validator File))
(def valid-decl? (m/validator Decl))
(def valid-segment? (m/validator Segment))

(defn node?
  "True iff `x` is a Node. The descriptor's `:validate` entry: it GATES, so a
   value from no form vocabulary at all answers false rather than throwing."
  [x]
  (try (m/validate Node x) (catch Exception _e false)))

(defn decl? [x] (try (m/validate Decl x) (catch Exception _e false)))
(defn extent? [x] (try (m/validate Extent x) (catch Exception _e false)))
(defn site? [x] (try (m/validate Site x) (catch Exception _e false)))

(defn gap
  "The gap node for `src`."
  [src]
  {:kind gap-kind :segment :gap :src src})

(defn gap?
  "True iff `x` is a gap node."
  [x]
  (boolean (and (map? x) (= gap-kind (:kind x)))))

(defn file?
  "True iff `x` is a parsed file."
  [x]
  (boolean (and (map? x) (= file-kind (:kind x)))))

(defn segments-consistent?
  "True iff `file`'s declarations and gaps put together are exactly its own
   `:src`. The property `render-file` relies on, stated as a predicate so a
   test can assert it on every file of a corpus."
  [file]
  (and (m/validate File file)
       (= (:src file) (apply str (map :src (:segments file))))
       (= (count (:decls file))
          (count (remove gap? (:segments file))))))

(m/=> kind? [:=> [:cat :any] :boolean])
(m/=> node? [:=> [:cat :any] :boolean])
(m/=> file? [:=> [:cat :any] :boolean])
(m/=> gap? [:=> [:cat :any] :boolean])
(m/=> segments-consistent? [:=> [:cat :any] :boolean])
