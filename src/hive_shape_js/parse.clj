;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.parse
  "JavaScript / TypeScript source text -> node. The inverse of
   hive-shape-js.render.

   ## Every byte reaches the answer

   A file is a sequence of SEGMENTS: each top-level declaration, and the raw
   gap between them, in order. The compiler reports a declaration's span as
   character offsets (`getStart`/`getEnd`, the extent already grown over its
   leading JSDoc and decorators), so the tier slices the source at those
   offsets and what is left over becomes the gaps. A shebang, a `'use strict'`
   directive prologue, a comment between two functions, the author's own
   blank lines: all of that is bytes in a gap like any other, which is what
   makes `render . parse` the identity.

   If the compiler's spans ever disagree with the text — overlap, run
   backwards, or point past the end — `parse` REFUSES rather than slicing
   around it, because a span the tier cannot trust is a render that would
   silently drop or duplicate source.

   ## A syntax error is a value

   A source with diagnostics is still a parse answer: the File carries
   `:diagnostics` and its segments still account for every byte, so a broken
   buffer can be read, addressed and rendered. Refusing it here would make
   `verify` — whose whole job is to look at the diagnostics — re-parse by
   hand. What is refused is input that is not a string, a host that could not
   answer, and spans that do not fit."
  (:require [clojure.string :as str]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.calc.ids :as ids]
            [hive-shape-js.calc.kinds :as kinds]
            [hive-shape-js.calc.lines :as lines]
            [hive-shape-js.port :as port]
            [hive-shape-js.schema :as s]
            [hive-shape-js.vocab :as vocab]
            [malli.core :as m]))

(defn available?
  "True iff a JavaScript or TypeScript AST can be read right now. Never
   throws."
  ([] (available? jsast/*host*))
  ([host] (port/available? host)))

;; =============================================================================
;; Which parser
;; =============================================================================

(def ^:private extension->script-kind
  {"js" "js" "mjs" "mjs" "cjs" "cjs" "jsx" "jsx"
   "ts" "ts" "mts" "mts" "cts" "cts" "tsx" "tsx"})

(defn script-kind
  "The compiler script kind a request asks for: an explicit `:script-kind`, an
   explicit `:lang`, else the file at `:path`'s extension, else nil.

   Nil means the host's own default, which is the TypeScript parser: the
   script kind is DATA a caller states, never something guessed from what the
   text happens to look like."
  [opts]
  (let [explicit (or (:script-kind opts)
                     (some-> (:lang opts) name))]
    (if-not (str/blank? (str explicit))
      (get extension->script-kind (str/lower-case (str explicit)) (str explicit))
      (when-let [p (:path opts)]
        (let [s (str p)
              i (str/last-index-of s ".")]
          (when (and i (< i (dec (count s))))
            (get extension->script-kind (str/lower-case (subs s (inc i))))))))))

(defn lang-of
  "The `:js` or `:ts` a parse result belongs to, from what was asked for and
   what the host reported.

   A `.jsx` or `.js` file is `:js`, a `.tsx`/`.ts`/`.mts`/`.cts` is `:ts`. The
   script kind decides; the extension is what asked for the script kind. With
   nothing asked the host's own answer is taken."
  [opts reported]
  (let [sk (str (or (script-kind opts) ""))
        reported (str (or reported ""))]
    (cond
      (contains? #{"js" "jsx" "mjs" "cjs"} sk) :js
      (contains? #{"ts" "tsx" "mts" "cts"} sk) :ts
      (= reported "js") :js
      :else :ts)))

;; =============================================================================
;; Promote: the helper's answer as a VALUE -> the tier's nodes. Pure.
;; =============================================================================

(def ^:const anonymous
  "The name a declaration with none of its own carries in its ID only.
   A constructor, an index signature, a call signature and a
   default-exported anonymous class have no name token; their `:name` stays
   empty — that is the truth — and only the id needs something to stand on."
  "anonymous")

(defn- span-error
  "Why the helper's row cannot be used, or nil when it can."
  [d]
  (let [{:keys [start end start-line end-line]} d]
    (cond
      (str/blank? (str (:kind d)))
      {:error :hive-shape-js/bad-declaration
       :reason "the parser reported a declaration with no kind"}

      (not (contains? (vocab/declaration-tags) (str (:kind d))))
      {:error :hive-shape-js/unknown-kind
       :reason (str "the parser reported " (pr-str (:kind d))
                    ", which the derived vocabulary does not hold. "
                    "Regenerate resources/hive_shape_js/node-kinds.edn with "
                    "dev/derive_vocab.clj: a kind this tier cannot name is a "
                    "node the schema would refuse.")}

      (or (not (nat-int? start)) (not (nat-int? end))
          (not (pos-int? start-line)) (not (pos-int? end-line)))
      {:error :hive-shape-js/bad-declaration
       :reason (str "the parser reported a declaration without a usable span: "
                    (pr-str (select-keys d [:kind :name :start :end :start-line :end-line])))}

      (> start end)
      {:error :hive-shape-js/bad-span
       :reason (str "the parser reported [" start "," end ") for "
                    (pr-str (:name d)) ", which runs backwards")}

      :else nil)))

(defn- name-token
  "The name token's coordinates, when the declaration has one."
  [np]
  (when (and (map? np) (pos-int? (:line np)) (pos-int? (:col np)))
    (let [w (max 1 (- (or (:end np) 0) (or (:start np) 0)))]
      {:name-line (:line np)
       :name-col (:col np)
       :name-end-col (+ (:col np) w)})))

(defn promote-decl
  "One helper declaration row -> a Decl, or `{:error ...}` when its span does
   not fit `source`.

   Pure: the helper's answer is a VALUE handed in, never a call out.
   `container` is the dot-joined name path of the declaring containers, so a
   class member's id reads `src.store/Store.save`."
  [source module lang container d]
  (let [start (:start d)
        end (:end d)
        src (when (and (nat-int? start) (nat-int? end) (<= start end))
              (lines/slice source start end))]
    (if-let [e (span-error d)]
      e
      (if (nil? src)
        {:error :hive-shape-js/span-out-of-range
         :reason (str "declaration " (pr-str (:name d)) " spans [" start "," end
                      ") of a " (count source) "-character source")}
        (let [nm (str (:name d))
              kind-kw (kinds/tag->kind (:kind d))
              id-name (if (str/blank? nm) (name kind-kw) nm)
              extent (lines/offsets->extent source start end)
              row (cond-> {:id (ids/mint module container id-name)
                           :kind kind-kw
                           :tag (str (:kind d))
                           :name nm
                           :module (str module)
                           :src src
                           :line (:start-line extent)
                           :end-line (:end-line extent)
                           :start start
                           :end end
                           :exported (boolean (:exported d))
                           :lang lang
                           :test false}
                    (not (str/blank? container)) (assoc :parent container)
                    (name-token (:name-pos d)) (merge (name-token (:name-pos d))))
              child (if (str/blank? container)
                      (when-not (str/blank? nm) nm)
                      (str container "." (if (str/blank? nm) id-name nm)))]
          (if-let [ms (seq (:members d))]
            (let [promoted (ids/uniquify
                            (mapv #(promote-decl source module lang child %) ms))
                  bad (first (filter :error promoted))]
              (if bad bad (assoc row :members promoted)))
            row))))))

(defn- tail-gap
  "The segments after the last declaration, or a lone empty gap when the file
   had no declarations at all.

   An empty file is legal and common, and it is a File with one empty gap:
   `render-file` of it is the empty string, not a refusal."
  [segs tail]
  (if (empty? segs)
    [(s/gap (str tail))]
    (if (pos? (count (str tail))) (conj segs (s/gap tail)) segs)))

(defn promote-file
  "The helper's answer as VALUEs, the source they describe and the request's
   options -> a File, or `{:error ...}`. Pure.

   Walks the declarations in the order the compiler reported them, slicing the
   gap before each and the declaration itself out of `source`. The bytes that
   lie before no declaration are a trailing gap."
  ([source answer] (promote-file source answer nil))
  ([source answer opts]
   (let [lang (lang-of opts (:language answer))
         module (if-let [p (:path opts)] (ids/module-of-path p) "")
         decls (vec (:declarations answer))
         ordered? (loop [i 0 prev -1]
                    (if (>= i (count decls))
                      true
                      (let [sp (:start (nth decls i))]
                        (if (or (not (nat-int? sp)) (< sp prev))
                          false
                          (recur (inc i) sp)))))]
     (cond
       (not (map? answer))
       {:error :hive-shape-js/bad-answer
        :reason (str "the parser answered " (pr-str (type answer)))}

       (not ordered?)
       {:error :hive-shape-js/declarations-unordered
        :reason (str "the parser reported declarations out of source order, "
                     "so a slice cannot be cut against them")}

       :else
       (let [n (count source)]
         (loop [i 0 cursor 0 segs [] out []]
           (if (>= i (count decls))
             (let [tail (lines/slice source cursor n)]
               (if (nil? tail)
                 {:error :hive-shape-js/span-out-of-range
                  :reason (str "a declaration ended past the " n
                               "-character source")}
                 {:kind s/file-kind
                  :src source
                  :lang lang
                  :module module
                  :path (:path opts)
                  :segments (vec (tail-gap segs tail))
                  :decls (vec (ids/uniquify out))
                  :diagnostics (vec (:diagnostics answer))}))
             (let [d (nth decls i)
                   start (:start d)
                   gap-src (lines/slice source cursor start)]
               (cond
                 (not (nat-int? start))
                 {:error :hive-shape-js/bad-declaration
                  :reason (str "declaration " (pr-str (:name d))
                               " carries no start offset")}

                 (nil? gap-src)
                 {:error :hive-shape-js/spans-overlap
                  :reason (str "declaration " (pr-str (:name d)) " starts at "
                               start " inside the previous one that ended at "
                               cursor)}

                 :else
                 (let [promoted (promote-decl source module lang nil d)]
                   (if (:error promoted)
                     promoted
                     (let [segs' (if (pos? (count gap-src))
                                   (conj segs (s/gap gap-src))
                                   segs)]
                       (recur (inc i) (:end promoted)
                              (conj segs' promoted)
                              (conj out promoted))))))))))))))

;; =============================================================================
;; The entry point
;; =============================================================================

(defn- forwarded
  "The opts the host is told: only the keys it reads, and only when set."
  [opts]
  (cond-> {}
    (script-kind opts) (assoc :script-kind (script-kind opts))
    (:path opts) (assoc :path (str (:path opts)))))

(defn parse
  "Source -> a File, or a map carrying `:error`. Total: bad input is a value.

   opts:
     `:lang`          `:js` or `:ts` (or `:jsx`/`:tsx`/`:mjs`/`:cts`...), which
                      forces the script kind
     `:script-kind`   the compiler's own script kind word, when a caller has it
     `:path`          the file the source belongs to: its extension picks the
                      script kind and its path becomes the module id
     `:host`          an `IAstSource` to read from, defaulting to `*host*`

   A refusal is `{:error ... :reason ...}`; a source with syntax errors is NOT
   a refusal — it is a File whose `:diagnostics` says so."
  ([source] (parse source nil))
  ([source opts]
   (let [opts (or opts {})
         host (or (:host opts) jsast/*host*)]
     (if-not (string? source)
       {:error :hive-shape-js/not-source
        :reason (str "parse wants source text, got " (pr-str (type source)))}
       (let [o (forwarded opts)
             answer (try
                      (if (seq o)
                        (port/ast-of host source o)
                        (port/ast-of host source))
                      (catch Throwable t
                        {:error :hive-shape-js/host-failed
                         :reason (ex-message t)}))]
         (if (and (map? answer) (:error answer))
           answer
           (promote-file source answer opts)))))))

(m/=> script-kind [:=> [:cat [:maybe :map]] [:maybe :string]])
(m/=> lang-of [:function
               [:=> [:cat :any :any] [:enum :js :ts]]
               [:=> [:cat :any] [:enum :js :ts]]])
(m/=> promote-decl [:=> [:cat :string :string [:enum :js :ts] [:maybe :string] :map] :map])
(m/=> parse [:function
             [:=> [:cat :any] :map]
             [:=> [:cat :any [:maybe :map]] :map]])
