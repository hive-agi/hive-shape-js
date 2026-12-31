(ns hive-shape-js.evidence-test
  "The evidence entries, held to hive-shape's judgement for both tiers.

   Pure tests feed the helper's `fnshape` answer as a value (`:fn` on the
   declaration, or a stub bound to `*shape-of*`), so they need no node.
   `^:toolchain` tests read real TypeScript and JavaScript through the
   helper."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-js.descriptor :as d]
            [hive-shape-js.evidence :as ev]
            [hive-shape-js.parse :as parse]
            [hive-shape.lang.evidence :as hev]
            [hive-shape.lang.tck :as tck]))

(defn- p [n t] {:name n :type t :optional false :rest false :default false})
(defn- id [n] {:t "id" :name n})
(defn- lit [v] {:t "num" :v (str v)})
(defn- bin [op l r] {:t "binary" :op op :l l :r r})
(defn- ret [e] {:s "return" :e e})

(def fact-fn
  {:name "fact" :kind "FunctionDeclaration" :async false :generator false :typeParams 0
   :returnType "bigint" :params [(p "n" "bigint")]
   :body {:block [{:s "if" :c (bin "===" (id "n") (lit 0)) :then [(ret (lit 1))] :else nil}
                  (ret (bin "*" (id "n") {:t "call" :fn "fact" :args [(bin "-" (id "n") (lit 1))]}))]}})

(def greet-fn
  {:name "greet" :kind "ArrowFunction" :async false :generator false :typeParams 0
   :returnType "string" :params [(p "name" "string")]
   :body {:expr {:t "unsupported" :what "TemplateExpression"}}})

(defn- decl [f] {:name (:name f) :lang :ts :src "<stubbed>" :fn f})

(defn- with-expr [e] (decl (assoc fact-fn :body {:expr e})))

(defn- construct [f] (:construct (ev/lower f)))

(defn- reasons [f] (:reasons (hev/provable d/typescript f)))

(deftest type-spellings
  (is (= {:schema :double :unmapped []} (ev/type-schema "number")) "a JS number is a double, never a Nat")
  (is (= {:schema :int :unmapped []} (ev/type-schema "bigint")))
  (is (= {:schema [:vector :string] :unmapped []} (ev/type-schema "string[]")))
  (is (= {:schema [:vector :boolean] :unmapped []} (ev/type-schema "Array<boolean>")))
  (is (= {:schema [:maybe :int] :unmapped []} (ev/type-schema "bigint | null")))
  (is (= {:schema [:tuple :string :double] :unmapped []} (ev/type-schema "[string, number]")))
  (is (= {:schema :any :unmapped ["string | number"]} (ev/type-schema "string | number")))
  (is (= {:schema [:vector :any] :unmapped ["Widget"]} (ev/type-schema "Widget[]"))))

(deftest contract-and-lowering-of-fact
  (is (= {:schema [:=> [:cat :int] :int] :unmapped [] :arity 1} (ev/contract (decl fact-fn))))
  (is (= '{:name fact :params [n] :body (if (== n 0) 1 (* n (fact (- n 1))))}
         (ev/lower (decl fact-fn))))
  (doseq [tier [d/typescript d/javascript]]
    (is (hev/provable? tier (decl fact-fn)) (pr-str (hev/provable tier (decl fact-fn))))
    (is (= '[(malli.core/=> fact [:=> [:cat :int] :int])
             (ansatz.core/defn fact [n] (if (== n 0) 1 (* n (fact (- n 1)))))]
           (:forms (hev/lift tier (decl fact-fn)))))))

(deftest an-unannotated-function-has-no-contract
  (let [f (decl (assoc fact-fn :returnType nil :params [(p "n" nil)]))]
    (is (nil? (ev/contract f)) "no contract, not an :any one")
    (is (= [:no-contract] (:reasons (hev/provable d/javascript f))))))

(deftest number-is-a-double-never-a-natural
  (let [f (decl (assoc fact-fn :returnType "number" :params [(p "n" "number")]))]
    (is (= {:schema [:=> [:cat :double] :double] :unmapped [] :arity 1} (ev/contract f))
        "the contract states Float, which the kernel reads as Float, not Nat")
    (is (not= [:=> [:cat :int] :int] (:schema (ev/contract f))))))

(deftest unspellable-signatures-refuse-by-parameter-form
  (doseq [f [(assoc-in fact-fn [:params 0 :optional] true)
             (assoc-in fact-fn [:params 0 :rest] true)
             (assoc-in fact-fn [:params 0 :default] true)
             (assoc fact-fn :async true)
             (assoc fact-fn :typeParams 1)]]
    (is (nil? (ev/contract (decl f))))
    (is (= :parameter-form (construct (decl f))))))

(deftest bodies-outside-the-fragment-are-refused-by-name
  (is (= :templateexpression (construct (decl greet-fn))))
  (is (= :loose-equality (construct (with-expr (bin "==" (id "n") (lit 0))))))
  (is (= :foreign-call (construct (with-expr {:t "call" :fn "g" :args []}))))
  (is (= :non-integer-literal (construct (with-expr (lit "1.5")))))
  (is (= [:ratio-division] (reasons (with-expr (bin "/" (id "n") (lit 2))))))
  (is (= [:inequality]
         (reasons (decl (assoc fact-fn :returnType "boolean"
                               :body {:expr (bin "!==" (id "n") (lit 2))}))))))

(deftest not-a-function
  (binding [ev/*shape-of* (fn [_ _] nil)]
    (is (nil? (ev/contract {:name "C" :src "class C {}"})))
    (is (= :not-a-function (:error (ev/lower {:name "C" :src "class C {}"}))))))

(deftest the-helper-is-read-through-the-seam-and-a-member-is-wrapped
  (let [seen (atom [])]
    (binding [ev/*shape-of* (fn [src o] (swap! seen conj [src o]) fact-fn)]
      (ev/contract {:name "fact" :lang :js :src "fact(n) { return n; }" :parent "C"})
      (ev/lower {:name "fact" :src "function fact(n) {}"}))
    (is (= ["class Evidence {\nfact(n) { return n; }\n}\n" {:lang :js :name "fact"}] (first @seen)))
    (is (= {:lang :ts :name "fact"} (second (second @seen))))))

(deftest the-tck-evidence-laws-pass-for-both-languages
  (doseq [tier [d/javascript d/typescript]]
    (let [r (tck/conform tier {:provable-decl (decl fact-fn) :unprovable-decl (decl greet-fn)})
          rows (filter #(= "evidence" (namespace (:law %))) (:runs r))]
      (is (= 6 (count rows)) (str (:language tier) " ran every evidence law"))
      (is (every? :ok rows) (pr-str (remove :ok rows))))))

(deftest ^:toolchain real-typescript-and-javascript-through-the-helper
  (if-not (parse/available?)
    (is true "node or the jsast helper is absent; not measured")
    (let [fact {:name "fact" :lang :ts
                :src (str "export function fact(n: bigint): bigint {\n"
                          "  if (n === 0n) { return 1n; }\n"
                          "  return n * fact(n - 1n);\n}")}
          sq {:name "sq" :lang :ts :src "const sq = (x: bigint): bigint => x * x;"}
          js {:name "add" :lang :js :src "function add(a, b) { return a + b; }"}
          method {:name "twice" :lang :ts :parent "C" :src "twice(n: bigint): bigint { return n + n; }"}]
      (is (= {:schema [:=> [:cat :int] :int] :unmapped [] :arity 1} (ev/contract fact)))
      (is (= '(if (== n 0) 1 (* n (fact (- n 1)))) (:body (ev/lower fact))))
      (is (hev/provable? d/typescript fact))
      (is (= '(* x x) (:body (ev/lower sq))) "a const arrow is a function")
      (is (hev/provable? d/typescript method) "a member is wrapped in a class body")
      (is (nil? (ev/contract js)) "JavaScript states no types")
      (is (= '(+ a b) (:body (ev/lower js))) "but its body still lowers")
      (is (= :syntax-error (:error (ev/lower {:name "f" :src "function f( {"})))))))
