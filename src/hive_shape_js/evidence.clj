;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.evidence
  "The tier's `:evidence` entry: what a declaration's TYPES and BODY are.

   `contract` answers the signature as ONE malli function schema, `lower`
   answers the body in the kernel surface. The tier states facts;
   `hive-shape.lang.evidence` judges provability and lifts.

   Both read the helper's `fnshape` answer: a function's parameters, their
   type annotations as written, its return annotation and its body as a
   small closed expression tree. A declaration that already carries it under
   `:fn` is not re-read; otherwise its `:src` is sent to the helper through
   `*shape-of*`, read at CALL time, so a test binds a stub instead of
   redefining anything. A class member is wrapped in a class body first,
   because a method is not a statement.

   ## What this tier will not invent

   JavaScript states no types, and TypeScript states them only where they
   were written. A function missing ANY parameter or return annotation has no
   contract and `contract` answers nil, never a signature of `:any`. A
   spelling that exists but does not map becomes `:any` and is NAMED in
   `:unmapped`.

   `number` is an IEEE double, so it is `:double`, not `:int`: claiming a
   natural would let the kernel prove a property of a different program.
   `bigint` is the integer type and is `:int`. `/` lowers to `/`, which the
   kernel refuses as ratio division, because that is what JavaScript's `/`
   is; `%` is truncated remainder, which is `rem`.

   An optional, rest, defaulted or destructured parameter, a type parameter,
   an async function and a generator have no single positional `[:=> ...]`:
   `contract` answers nil and `lower` refuses by name."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-shape-js.boundary.jsast :as jsast]
            [malli.core :as m]))

;; =============================================================================
;; The helper seam
;; =============================================================================

(defn helper-shape
  "The default `*shape-of*`: `src` through the helper's `fnshape` verb.
   Answers the function map, nil when the source declares no function of
   that name, or an `{:error ...}` map."
  [src {:keys [lang name]}]
  (let [a (jsast/run ["fnshape" (json/write-str (cond-> {:lang (clojure.core/name (or lang :ts))}
                                                  name (assoc :name name)))]
                     src)]
    (cond
      (:error a) a
      (pos? (or (:diagnostics a) 0)) {:error :syntax-error :reason "the declaration does not parse on its own"}
      :else (:fn a))))

(def ^:dynamic *shape-of*
  "(fn [src {:lang :name}]) -> the helper's function map | nil | {:error}."
  helper-shape)

(defn- lang-of [decl opts]
  (let [l (or (:lang opts) (:lang decl))]
    (cond
      (#{:js :javascript "js" "javascript"} l) :js
      :else :ts)))

(defn- fn-data
  "The function map for `decl`, or nil when it is not a function, or an
   `{:error}` the helper answered."
  [decl opts]
  (cond
    (:fn opts) (:fn opts)
    (:fn decl) (:fn decl)
    (string? (:src decl))
    (let [member? (some? (:parent decl))
          src (if member? (str "class Evidence {\n" (:src decl) "\n}\n") (:src decl))]
      (*shape-of* src {:lang (lang-of decl opts) :name (:name decl)}))
    :else nil))

;; =============================================================================
;; Types
;; =============================================================================

(def scalar-spellings
  "TypeScript's type words with a malli scalar the kernel can read."
  {"number" :double
   "bigint" :int
   "boolean" :boolean
   "string" :string
   "void" :nil})

(defn- strip-parens [s]
  (let [s (str/trim s)]
    (if (and (str/starts-with? s "(") (str/ends-with? s ")"))
      (recur (subs s 1 (dec (count s))))
      s)))

(defn- split-top
  "`s` split on `sep` where no bracket is open."
  [s sep]
  (loop [i 0 depth 0 start 0 acc []]
    (if (= i (count s))
      (conj acc (subs s start))
      (let [c (.charAt ^String s i)]
        (cond
          (#{\( \[ \< \{} c) (recur (inc i) (inc depth) start acc)
          (#{\) \] \> \}} c) (recur (inc i) (dec depth) start acc)
          (and (zero? depth) (= c sep)) (recur (inc i) depth (inc i) (conj acc (subs s start i)))
          :else (recur (inc i) depth start acc))))))

(defn type-schema
  "One type annotation as written -> `{:schema s :unmapped [spelling ...]}`.
   Pure and total: a spelling this fn does not map is `:any` and is named."
  [spelling]
  (let [s (strip-parens (str spelling))
        unknown {:schema :any :unmapped [s]}
        wrap (fn [head inner]
               (let [{:keys [schema unmapped]} (type-schema inner)]
                 {:schema [head schema] :unmapped unmapped}))
        union (mapv str/trim (split-top s \|))]
    (cond
      (str/blank? s) unknown

      (> (count union) 1)
      (let [nullish #{"null" "undefined"}
            rest-ts (remove nullish union)]
        (if (and (= 1 (count rest-ts)) (< (count rest-ts) (count union)))
          (wrap :maybe (first rest-ts))
          unknown))

      (contains? scalar-spellings s) {:schema (scalar-spellings s) :unmapped []}

      (and (str/ends-with? s "[]") (not (str/starts-with? s "[")))
      (wrap :vector (subs s 0 (- (count s) 2)))

      (re-matches #"(?:Readonly)?Array<(.+)>" s)
      (wrap :vector (second (re-matches #"(?:Readonly)?Array<(.+)>" s)))

      (and (str/starts-with? s "[") (str/ends-with? s "]"))
      (let [inner (subs s 1 (dec (count s)))
            parts (if (str/blank? inner) [] (mapv type-schema (split-top inner \,)))]
        (if (empty? parts)
          unknown
          {:schema (into [:tuple] (map :schema) parts)
           :unmapped (into [] (mapcat :unmapped) parts)}))

      :else unknown)))

(defn- spellable?
  "True when `f`'s signature is one positional `[:cat ...]` can spell."
  [f]
  (and (not (:async f)) (not (:generator f)) (zero? (or (:typeParams f) 0))
       (every? (fn [p] (and (:name p) (not (:optional p)) (not (:rest p)) (not (:default p))))
               (:params f))))

(defn contract-of
  "The helper's function map -> a Contract, or nil when the signature is not
   fully annotated or not positionally spellable. Pure."
  [f]
  (when (and (map? f) (spellable? f)
             (some? (:returnType f))
             (every? (comp some? :type) (:params f)))
    (let [parts (conj (mapv (comp type-schema :type) (:params f))
                      (type-schema (:returnType f)))]
      {:schema [:=> (into [:cat] (map :schema) (pop parts)) (:schema (peek parts))]
       :unmapped (into [] (mapcat :unmapped) parts)
       :arity (count (:params f))})))

;; =============================================================================
;; Bodies
;; =============================================================================

(def operator-heads
  "JavaScript binary operators -> the kernel head each lowers to.

   `===` and `!==` are the comparisons a kernel reads. Loose `==` and `!=`
   coerce, so they are refused by name rather than lowered as if strict.
   `/`, `&&` and `||` lower to the heads the kernel itself refuses by name."
  '{"+" +, "-" -, "*" *, "/" /, "%" rem,
    "<" <, "<=" <=, ">" >, ">=" >=,
    "===" ==, "!==" !=, "&&" and, "||" or})

(defn- refuse [construct & [extra]]
  (merge {:error :unsupported-construct :construct construct} extra))

(defn expression-form
  "A helper expression map -> `{:form f}` or a refusal. `self` is the
   declaring name, so a call of it is recursion. Pure."
  [e self]
  (case (:t e)
    "num" (if (re-matches #"\d+" (str (:v e)))
            {:form (Long/parseLong (str (:v e)))}
            (refuse :non-integer-literal {:value (:v e)}))
    "bool" {:form (boolean (:v e))}
    "id" {:form (symbol (str (:name e)))}
    "paren" (expression-form (:e e) self)

    "binary"
    (if-let [h (operator-heads (:op e))]
      (let [l (expression-form (:l e) self)
            r (expression-form (:r e) self)]
        (cond (:error l) l (:error r) r :else {:form (list h (:form l) (:form r))}))
      (refuse (if (#{"==" "!="} (:op e)) :loose-equality :unsupported-operator) {:op (:op e)}))

    "cond"
    (let [[c a b] (map #(expression-form % self) [(:c e) (:a e) (:b e)])]
      (or (first (filter :error [c a b]))
          {:form (list 'if (:form c) (:form a) (:form b))}))

    "prefix"
    (if (= "!" (:op e))
      (let [x (expression-form (:e e) self)] (if (:error x) x {:form (list 'not (:form x))}))
      (refuse :unsupported-prefix {:op (:op e)}))

    "call"
    (if (= (str self) (:fn e))
      (let [as (mapv #(expression-form % self) (:args e))]
        (or (first (filter :error as)) {:form (apply list (symbol (str self)) (map :form as))}))
      (refuse :foreign-call {:fn (:fn e)}))

    (refuse (keyword (str/lower-case (str (or (:what e) (:t e) "unknown")))))))

(defn- statements-form
  "A statement list -> `{:form f}` or a refusal. Three shapes, nested
   freely: `return e`; `if (c) {...}` followed by more; `if/else`."
  [stmts self]
  (let [[s & more] stmts]
    (cond
      (nil? s) (refuse :empty-body)

      (= "return" (:s s))
      (cond (seq more) (refuse :statement-after-return)
            (nil? (:e s)) (refuse :bare-return)
            :else (expression-form (:e s) self))

      (= "if" (:s s))
      (let [alt (or (:else s) (seq more))]
        (cond
          (nil? alt) (refuse :if-without-alternative)
          (and (:else s) (seq more)) (refuse :statement-after-if)
          :else (let [c (expression-form (:c s) self)
                      t (statements-form (vec (:then s)) self)
                      e (statements-form (vec alt) self)]
                  (or (first (filter :error [c t e]))
                      {:form (list 'if (:form c) (:form t) (:form e))}))))

      :else (refuse (keyword (str/lower-case (str (or (:what s) (:s s) "statement"))))))))

(defn lowering-of
  "The declaring `name` and the helper's function map -> a Lowering, or a
   refusal. Pure. Never a partial form."
  [name f]
  (cond
    (not (map? f)) {:error :not-a-function}
    (not (spellable? f)) (refuse :parameter-form)
    (nil? (:body f)) (refuse :no-body)
    :else
    (let [self (str (or (:name f) name))
          r (if-let [b (:block (:body f))]
              (statements-form (vec b) self)
              (expression-form (:expr (:body f)) self))]
      (if (:error r)
        r
        {:name (symbol self)
         :params (mapv (comp symbol :name) (:params f))
         :body (:form r)}))))

;; =============================================================================
;; The entries
;; =============================================================================

(defn contract
  "`decl`'s signature as ONE malli function schema, or nil when the
   declaration is not a function or does not state every type. `opts` may
   carry `:fn` (the helper's function map, already read) or `:lang`."
  ([decl] (contract decl nil))
  ([decl opts]
   (let [f (fn-data decl opts)]
     (cond
       (nil? f) nil
       (:error f) f
       :else (contract-of f)))))

(defn lower
  "`decl`'s body in the kernel surface, or `{:error ...}`."
  ([decl] (lower decl nil))
  ([decl opts]
   (let [f (fn-data decl opts)]
     (cond
       (nil? f) {:error :not-a-function}
       (:error f) f
       :else (lowering-of (:name decl) f)))))

(m/=> type-schema [:=> [:cat :any] [:map [:schema :any] [:unmapped [:vector :string]]]])
(m/=> contract-of [:=> [:cat :any] [:maybe :map]])
(m/=> lowering-of [:=> [:cat :any :any] :map])
(m/=> contract [:function [:=> [:cat :any] [:maybe :map]] [:=> [:cat :any :any] [:maybe :map]]])
(m/=> lower [:function [:=> [:cat :any] :map] [:=> [:cat :any :any] :map]])
