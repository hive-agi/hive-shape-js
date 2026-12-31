;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.edit
  "Extents, the four edit operations, and the verify postcondition.

   ## The oracle is the parser

   JavaScript has no canonical formatter, so this tier follows
   hive-shape-python: an edit verifies when the result has ZERO syntactic
   diagnostics from the pinned TypeScript compiler. A project's prettier,
   biome or deno fmt get their say in `:check`, not here.

   ## The extent is a measurement

   The compiler reports every declaration's character span, already grown
   over its leading JSDoc and decorators (`hive-shape-js.parse`). Members of a
   class, interface, enum or namespace arrive nested under `:members`, each
   with its own span, so a method is addressable by its own line.

   ## Every edit is pure and line-based

   Source text in, candidate source out; nothing writes a file. An edit
   replaces WHOLE LINES `start-line`..`end-line`, the same unit `:extent`
   is spelled in, so replacing a declaration by its own extent text is the
   identity. The input is verified FIRST and the output AFTER: an edit whose
   output the parser rejects is refused with the diagnostics attached, and
   the original is never handed back as though it had been edited."
  (:require [clojure.string :as str]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.calc.lines :as lines]
            [hive-shape-js.parse :as parse]
            [hive-shape-js.render :as render]
            [malli.core :as m]))

(def ^:dynamic *host*
  "The `IAstSource` extents and verification are read from. Read at CALL time,
   so a test rebinds it (or `jsast/*host*`) rather than redefining anything.
   nil defers to `jsast/*host*`."
  nil)

(defn- host-of
  [opts]
  (or (:host opts) *host* jsast/*host*))

(defn- parse-opts
  "The opts `parse` is handed: the language selectors and the host."
  [opts]
  (assoc (select-keys opts [:lang :script-kind :path]) :host (host-of opts)))

(defn- parse-file
  "`source` parsed for an extent or a verify.

   A caller that names the script kind (`:lang`, `:script-kind`, `:path`)
   gets exactly that parser. One that names none, which is how hive-shape's
   contract arities call (`(replace-decl source line text)`), gets the
   TypeScript parser, and when that reports diagnostics the TSX parser is
   asked too: JSX is a syntax error to the plain TypeScript parser, so a
   `.jsx` or `.tsx` buffer edited through the contract would otherwise be
   refused as unclean. The TSX answer is taken only when it parses with zero
   diagnostics; otherwise the TypeScript answer, diagnostics and all, stands."
  [source opts]
  (let [po (parse-opts opts)
        f (parse/parse source po)]
    (if (or (parse/script-kind opts)
            (:error f)
            (empty? (:diagnostics f)))
      f
      (let [g (parse/parse source (assoc po :script-kind "tsx"))]
        (if (and (not (:error g)) (empty? (:diagnostics g))) g f)))))

;; =============================================================================
;; Line arithmetic that keeps every byte
;; =============================================================================

(defn- parts
  "`source` split on LF keeping trailing empty strings, so joining with LF is
   the identity (unlike `str/split-lines`, which drops trailing blank lines)."
  [source]
  (str/split source #"\n" -1))

(defn- splice
  "`source` with lines `a`..`b` (1-based, inclusive) replaced by `text`'s
   lines. `b` = `a` - 1 inserts before line `a`. nil `text` deletes."
  [source a b text]
  (let [ps (parts source)
        new (when (some? text) (parts text))]
    (str/join "\n" (concat (take (dec a) ps) new (drop b ps)))))

(defn- indentation
  "The leading whitespace of line `n` of `source`."
  [source n]
  (or (re-find #"^[ \t]*" (nth (parts source) (dec n) "")) ""))

(defn- trim-trailing-newlines
  "Drop trailing newlines only, never trailing spaces of the last line, so a
   replace by a declaration's own text stays the identity."
  [s]
  (str/replace s #"(\r?\n)+\z" ""))

(defn fit-indent
  "`text` indented to `ind` when it arrives flush left and `ind` is not
   empty, so a member written without its container's indentation lands
   inside the body. Text already indented is the author's layout and is left
   alone."
  [ind text]
  (let [ls (parts text)
        first-line (first (remove str/blank? ls))]
    (if (or (empty? ind) (nil? first-line) (re-find #"^\s" first-line))
      text
      (str/join "\n" (map #(if (str/blank? %) % (str ind %)) ls)))))

;; =============================================================================
;; Verify
;; =============================================================================

(defn diagnostics
  "The parser's syntactic diagnostics for `source`, or a refusal map when the
   parser could not be asked."
  ([source] (diagnostics source nil))
  ([source opts]
   (let [f (parse-file source opts)]
     (if (:error f) f (vec (:diagnostics f))))))

(defn verify
  "Source -> `{:ok source}` when the parser oracle reports zero syntactic
   diagnostics, else a refusal carrying them under `:diagnostics`.

   The tier's `:verify` entry and the postcondition every edit re-asserts.
   opts `:lang`/`:path` pick the script kind (a `.js` file is parsed as JS)."
  ([source] (verify source nil))
  ([source opts]
   (if-not (string? source)
     {:error :hive-shape-js/not-source
      :reason (str "verify wants source text, got " (pr-str (type source)))}
     (let [ds (diagnostics source opts)]
       (cond
         (map? ds) ds
         (empty? ds) {:ok source}
         :else {:error :hive-shape-js/syntax
                :reason (str (count ds) " syntactic diagnostic(s), first at line "
                             (:line (first ds)) ": " (:message (first ds)))
                :diagnostics ds})))))

;; =============================================================================
;; Extent
;; =============================================================================

(defn- flatten-decls
  "Every declaration of a File, members included, outermost first, each
   tagged with its nesting `::depth`."
  [decls]
  (letfn [(walk [d depth]
            (cons (assoc d ::depth depth)
                  (mapcat #(walk % (inc depth)) (:members d))))]
    (mapcat #(walk % 0) decls)))

(defn- locate
  "The declaration line `line` addresses among `ds`: one STARTING on it wins,
   the outermost first; otherwise the innermost one covering it, so a line
   inside a method body addresses the method."
  [ds line]
  (or (first (filter #(= line (:line %)) ds))
      (last (sort-by ::depth (filter #(<= (:line %) line (:end-line %)) ds)))))

(defn- find-decl
  "The File and the declaration at `line`, as `[file decl]`, or a refusal."
  [source line opts]
  (let [n (if (string? source) (lines/line-count source) 0)]
    (cond
      (not (string? source))
      {:error :hive-shape-js/not-source
       :reason (str "an extent needs source text, got " (pr-str (type source)))}

      (not (lines/in-range? source line))
      {:error :extent/out-of-range
       :reason (str "line " (pr-str line) " is outside a source of " n " lines")}

      :else
      (let [f (parse-file source opts)]
        (if (:error f)
          f
          (if-let [d (locate (flatten-decls (:decls f)) line)]
            [f d]
            {:error :extent/no-declaration
             :reason (str "line " line " lies in no declaration: it is a comment, "
                          "a blank line or a statement (an expression such as "
                          "`module.exports = ...` is not a declaration)")}))))))

(defn decl-extent
  "The 1-based inclusive line range of the declaration at `line`, as
   `{:start-line n :end-line n :js/kind k :js/name s :js/col c}`, or a map
   carrying `:error`.

   Exact from the AST, grown over leading JSDoc and decorators. Members of a
   class, interface, enum or namespace are addressable by their own line. An
   out-of-range line is refused as `:extent/out-of-range`, never clamped; a
   line in no declaration as `:extent/no-declaration`. opts `:end-line`, when
   given, is authoritative (a caller holding an indexed end avoids nothing,
   but stays consistent with the other tiers)."
  ([source line] (decl-extent source line nil))
  ([source line opts]
   (let [r (find-decl source line opts)]
     (if (map? r)
       r
       (let [[_ d] r
             st (lines/starts source)
             col (inc (- (:start d) (nth st (dec (:line d)))))]
         (cond-> {:start-line (:line d)
                  :end-line (:end-line d)
                  :js/kind (:kind d)
                  :js/name (:name d)
                  :js/col col}
           (:end-line opts) (assoc :end-line (:end-line opts))))))))

;; =============================================================================
;; Edits
;; =============================================================================

(defn- crlf-text
  "`text`'s lines carrying `\\r` when the source they land in is CRLF, so a
   splice does not mix line endings. `last-cr?` says whether the last
   replaced line ended with one (the final line of a file may not)."
  [source text last-cr?]
  (if-not (str/includes? source "\r\n")
    text
    (let [ls (mapv #(str/replace % #"\r\z" "") (parts text))
          n (count ls)]
      (str/join "\n" (map-indexed (fn [i l] (if (or (< i (dec n)) last-cr?) (str l "\r") l))
                                  ls)))))

(defn- target
  "The declaration at `line` with what an edit needs: its extent, its own
   text, the anchor line's indentation.

   Edits replace WHOLE lines, so a declaration that shares its first line
   with code before it, or its last line with CODE after it, is refused by
   name: a whole-line edit would change that code too. A trailing list
   separator (`,` of an enum member, `;`) and a trailing comment on the last
   line travel with the declaration."
  [source line opts]
  (let [r (find-decl source line opts)]
    (if (map? r)
      r
      (let [[f d] r
            st (lines/starts source)
            line-start (nth st (dec (:line d)))
            before (subs source line-start (:start d))
            end-line-end (if (< (:end-line d) (count st))
                           (dec (nth st (:end-line d)))
                           (count source))
            after (str/trim (subs source (min (:end d) end-line-end) end-line-end))
            shared (fn [where what]
                     {:error :edit/shared-line
                      :reason (str "the " (name (:kind d)) " " (pr-str (:name d))
                                   " shares its " where " line with " (pr-str what)
                                   "; a whole-line edit would change that code too")})]
        (cond
          (not (str/blank? before)) (shared "first" (str/trim before))
          (not (re-matches #"[,;]?\s*((//|/\*).*)?" after))
          (shared "last" after)
          :else
          {:file f :decl d
           :start-line (:line d) :end-line (:end-line d)
           :indent (indentation source (:line d))
           :own (lines/extent-slice source (:line d) (:end-line d))})))))

(defn- edited
  "Hold `candidate` (a thunk) to the parser oracle. The INPUT is checked
   first and separately, so a caller learns which side was unclean; the
   output is refused with its diagnostics, never returned as edited."
  [source opts deleted f]
  (let [in (verify source opts)]
    (if (:error in)
      (assoc in :error :edit/input-not-clean
             :reason (str "the source already had syntax errors BEFORE the edit, "
                          "so no edit was attempted: " (:reason in)))
      (let [candidate (f)
            out (verify candidate opts)]
        (if (:error out)
          (assoc out :error :edit/introduces-syntax-error
                 :reason (str "the edit would leave source the parser rejects: "
                              (:reason out))
                 :candidate candidate)
          {:ok true :source candidate :deleted-text deleted})))))

(defn- last-cr?
  [source n]
  (str/ends-with? (nth (parts source) (dec n) "") "\r"))

(defn replace-decl
  "Replace the declaration at `line` in `source` with `new-text`.

   -> `{:ok true :source s :deleted-text t}` | refusal. Whole lines
   `start-line`..`end-line` are replaced, so replacing a declaration with its
   own extent text is the identity. A flush-left replacement for an indented
   member is indented to the member's column."
  ([source line new-text] (replace-decl source line new-text nil))
  ([source line new-text opts]
   (let [t (target source line opts)]
     (cond
       (:error t) t
       (not (string? new-text))
       {:error :edit/not-text
        :reason (str "replace-decl wants replacement text, got " (pr-str (type new-text)))}
       :else
       (let [{:keys [start-line end-line indent own]} t
             text (crlf-text source
                             (fit-indent indent (trim-trailing-newlines new-text))
                             (last-cr? source end-line))]
         (edited source opts own
                 #(splice source start-line end-line text)))))))

(defn replace-decl-with
  "Replace the declaration at `line` with the rendering of `node`."
  [source line node]
  (let [t (render/render node)]
    (if (string? t)
      (replace-decl source line t nil)
      t)))

(defn insert-decl-after
  "Insert `new-text` as a declaration after the one at `line`, indented like
   its sibling the anchor when it arrives flush left.

   Spacing follows the siblings too: a top-level declaration is separated by
   one blank line; a MEMBER gets one only when the anchor is already preceded
   or followed by a blank line, so `Red,\\n  Green,` stays tight.

   -> `{:ok true :source s :deleted-text \"\"}` | refusal."
  ([source line new-text] (insert-decl-after source line new-text nil))
  ([source line new-text opts]
   (let [t (target source line opts)]
     (cond
       (:error t) t
       (not (string? new-text))
       {:error :edit/not-text
        :reason (str "insert-decl-after wants text, got " (pr-str (type new-text)))}
       :else
       (let [{:keys [end-line indent decl]} t
             ps (parts source)
             next-blank? (str/blank? (nth ps end-line ""))
             prev-blank? (and (> (:start-line t) 1)
                              (str/blank? (nth ps (- (:start-line t) 2))))
             gap? (or (zero? (::depth decl 0)) next-blank? prev-blank?)
             body (fit-indent indent (trim-trailing-newlines new-text))
             text (crlf-text source (str (when gap? "\n") body)
                             (last-cr? source end-line))]
         (edited source opts ""
                 #(splice source (inc end-line) end-line text)))))))

(defn delete-decl
  "Remove the declaration at `line`, with ONE adjacent blank line: the
   following one when blank, else the preceding one when blank. Taking both
   would fuse two declarations the author separated.

   -> `{:ok true :source s :deleted-text t}` | refusal."
  ([source line] (delete-decl source line nil))
  ([source line opts]
   (let [t (target source line opts)]
     (if (:error t)
       t
       (let [{:keys [start-line end-line own]} t
             ps (parts source)
             n (count ps)
             follows? (and (< end-line n) (str/blank? (nth ps end-line))
                           ;; the last part of a newline-terminated file is the
                           ;; empty string after the final LF, not a blank line
                           (< (inc end-line) n))
             ;; the preceding blank goes only when nothing follows in this
             ;; block (end of file or a closing bracket); otherwise taking it
             ;; would fuse the previous declaration with the next one
             last-in-block? (let [nxt (nth ps end-line nil)]
                              (or (nil? nxt) (>= (inc end-line) n)
                                  (re-find #"^\s*[}\])]" nxt)))
             precedes? (and (> start-line 1) last-in-block?
                            (str/blank? (nth ps (- start-line 2))))
             from (if (and (not follows?) precedes?) (dec start-line) start-line)
             to (if follows? (inc end-line) end-line)]
         (edited source opts own #(splice source from to nil)))))))

(m/=> verify [:function [:=> [:cat :any] :map] [:=> [:cat :any [:maybe :map]] :map]])
(m/=> decl-extent [:function
                   [:=> [:cat :any :any] :map]
                   [:=> [:cat :any :any [:maybe :map]] :map]])
(m/=> replace-decl [:function
                    [:=> [:cat :any :any :any] :map]
                    [:=> [:cat :any :any :any [:maybe :map]] :map]])
(m/=> replace-decl-with [:=> [:cat :any :any :any] :map])
(m/=> insert-decl-after [:function
                         [:=> [:cat :any :any :any] :map]
                         [:=> [:cat :any :any :any [:maybe :map]] :map]])
(m/=> delete-decl [:function
                   [:=> [:cat :any :any] :map]
                   [:=> [:cat :any :any [:maybe :map]] :map]])
