(ns hive-shape-js.edit-test
  "Extents, the four edits and the parser oracle, for TypeScript and
   JavaScript, plus every tck :extent/* and :edit/* behaviour law for both
   tiers.

   Tests marked `^:toolchain` need node and the staged compiler; without them
   they pass unmeasured and say so. The refusal paths that must not reach a
   parser at all run against a recording stub host bound through
   `jsast/*host*`, no with-redefs."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.descriptor :as d]
            [hive-shape-js.edit :as e]
            [hive-shape-js.parse :as parse]
            [hive-shape-js.port :as port]
            [hive-shape.lang.tck :as tck]))

(defn- toolchain? [] (parse/available?))

(def ts
  (str "import { Injectable } from './di';\n\n"
       "/** A shape. */\ninterface Shape {\n  area(): number;\n  name: string;\n}\n\n"
       "enum Color {\n  Red,\n  Green,\n}\n\n"
       "function over(x: string): string;\nfunction over(x: number): number;\n"
       "function over(x: any): any {\n  return x;\n}\n\n"
       "@Injectable()\nexport class Svc {\n  @Input() value = 1;\n\n  run(): void {}\n}\n\n"
       "export default function main() {}\n"))

(def js
  (str "'use strict';\n\nconst add = (a, b) => a + b;\n\n"
       "function mul(a, b) {\n  return a * b;\n}\n\n"
       "class K {\n  go() {}\n}\n\n"
       "module.exports = { add, mul };\n"))

(def jso {:lang :js})

(defn- ext [src line & [opts]]
  (select-keys (e/decl-extent src line opts) [:start-line :end-line :js/kind :js/name :error]))

;; =============================================================================
;; Refusals that never reach a parser
;; =============================================================================

(defn- recording-host
  [calls]
  (reify port/IAstSource
    (available? [_] true)
    (ast-of [_ s] (swap! calls conj s) {:declarations [] :diagnostics []})
    (ast-of [_ s _] (swap! calls conj s) {:declarations [] :diagnostics []})
    (index-of [_ _] {:error :stub})
    (refs-of [_ _ _ _ _] {:error :stub})))

(deftest out-of-range-lines-are-refused-by-name-before-any-parse
  (let [calls (atom [])]
    (binding [jsast/*host* (recording-host calls)]
      (doseq [l [0 -1 4 1000 nil "1" 1.5]]
        (is (= :extent/out-of-range (:error (e/decl-extent "a\nb\nc" l))) (pr-str l))
        (is (= :extent/out-of-range (:error (e/replace-decl "a\nb\nc" l "x"))) (pr-str l))
        (is (= :extent/out-of-range (:error (e/insert-decl-after "a\nb\nc" l "x"))))
        (is (= :extent/out-of-range (:error (e/delete-decl "a\nb\nc" l)))))
      (is (= :hive-shape-js/not-source (:error (e/decl-extent nil 1))))
      (is (= :hive-shape-js/not-source (:error (e/verify 42))))
      (is (empty? @calls) "no parse was asked for an address that cannot exist"))))

(deftest a-line-in-no-declaration-is-refused-by-name
  (let [calls (atom [])]
    (binding [jsast/*host* (recording-host calls)]
      (is (= :extent/no-declaration (:error (e/decl-extent "foo();\n" 1))))
      (is (= 1 (count @calls))))))

(deftest ^:toolchain a-jsx-buffer-edits-through-the-contract-arity
  (if-not (toolchain?)
    (is true "node or the staged compiler is absent: unmeasured")
    (let [src (str "export function Hello({ name }) {\n  return <p>Hello {name}</p>;\n}\n\n"
                   "export const Bye = () => <span>bye</span>;\n")]
      (is (= :hive-shape-js/syntax (:error (e/verify src {:lang :ts})))
          "the plain TypeScript parser refuses JSX, which is why the fallback exists")
      (is (= {:ok src} (e/verify src)) "no script kind named: the TSX parser is asked too")
      (is (= {:start-line 1 :end-line 3}
             (select-keys (e/decl-extent src 1) [:start-line :end-line])))
      (let [a (e/replace-decl src 5 "export const Bye = () => <b>bye</b>;")]
        (is (:ok a) (pr-str a))
        (is (str/includes? (str (:source a)) "<b>bye</b>")))
      (is (= :edit/introduces-syntax-error
             (:error (e/replace-decl src 5 "export const Bye = () => <b>bye</i>;")))
          "a broken JSX replacement is still refused"))))

(deftest a-host-refusal-is-the-answer-never-an-edit
  (binding [jsast/*host* (reify port/IAstSource
                           (available? [_] false)
                           (ast-of [_ _] {:error :jsast/unavailable :reason "stub"})
                           (ast-of [_ _ _] {:error :jsast/unavailable :reason "stub"})
                           (index-of [_ _] nil)
                           (refs-of [_ _ _ _ _] nil))]
    (is (= :jsast/unavailable (:error (e/verify "const a = 1;\n"))))
    (is (= :jsast/unavailable (:error (e/replace-decl "const a = 1;\n" 1 "const a = 2;"))))))

(deftest fit-indent-indents-only-flush-left-text
  (is (= "  a\n\n  b" (e/fit-indent "  " "a\n\nb")))
  (is (= "    a" (e/fit-indent "  " "    a")))
  (is (= "a" (e/fit-indent "" "a"))))

;; =============================================================================
;; Verify: the parser oracle
;; =============================================================================

(deftest ^:toolchain verify-is-the-parser-oracle
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; verify was not measured")
    (do
      (is (= {:ok ts} (e/verify ts)))
      (is (= {:ok js} (e/verify js jso)))
      (let [r (e/verify "function (\n")]
        (is (= :hive-shape-js/syntax (:error r)))
        (is (seq (:diagnostics r)))
        (is (every? :line (:diagnostics r))))
      (testing "the script kind reaches the parser: JSX parses as .jsx, not as .ts"
        (is (:ok (e/verify "const v = <div>{a}</div>;\n" {:lang :jsx})))
        (is (:error (e/verify "const v = <div>{a}</div>;\n" {:lang :ts}))))
      (testing "STATED LIMIT: the oracle is SYNTACTIC. The compiler parses TS
                annotations in a .js file and reports them only as program
                diagnostics (TS8010), which `check` owns, not verify"
        (is (:ok (e/verify "let a: number = 1;\n" jso)))))))

;; =============================================================================
;; Extents
;; =============================================================================

(deftest ^:toolchain typescript-extents-are-exact
  (if-not (toolchain?)
    (is true "toolchain absent")
    (do
      (testing "an interface grows over its JSDoc"
        (is (= {:start-line 3 :end-line 7 :js/kind :js/interface :js/name "Shape"} (ext ts 4)))
        (is (= 3 (:start-line (e/decl-extent ts 3)))))
      (testing "interface and enum members are addressable"
        (is (= {:start-line 5 :end-line 5 :js/kind :js/method-signature :js/name "area"} (ext ts 5)))
        (is (= {:start-line 10 :end-line 10 :js/kind :js/enum-member :js/name "Red"} (ext ts 10))))
      (testing "each overload is its own declaration"
        (is (= [14 14] ((juxt :start-line :end-line) (ext ts 14))))
        (is (= [16 18] ((juxt :start-line :end-line) (ext ts 16))))
        (is (= [16 18] ((juxt :start-line :end-line) (ext ts 17))) "a body line addresses its function"))
      (testing "decorators belong to the class and the member they decorate"
        (is (= {:start-line 20 :end-line 25 :js/kind :js/class :js/name "Svc"} (ext ts 20)))
        (is (= {:start-line 22 :end-line 22 :js/kind :js/property :js/name "value"} (ext ts 22))))
      (testing "export default stays part of the declaration"
        (is (= {:start-line 27 :end-line 27 :js/kind :js/function :js/name "main"} (ext ts 27))))
      (is (= :extent/no-declaration (:error (ext ts 2)))))))

(deftest ^:toolchain javascript-extents-are-exact
  (if-not (toolchain?)
    (is true "toolchain absent")
    (do
      (is (= {:start-line 3 :end-line 3 :js/kind :js/variable :js/name "add"} (ext js 3 jso)))
      (is (= {:start-line 5 :end-line 7 :js/kind :js/function :js/name "mul"} (ext js 6 jso)))
      (is (= {:start-line 9 :end-line 11 :js/kind :js/class :js/name "K"} (ext js 9 jso)))
      (is (= {:start-line 10 :end-line 10 :js/kind :js/method :js/name "go"} (ext js 10 jso)))
      (testing "a directive and a CommonJS export are statements, refused by name"
        (is (= :extent/no-declaration (:error (ext js 1 jso))))
        (is (= :extent/no-declaration (:error (ext js 13 jso))))))))

;; =============================================================================
;; Edits
;; =============================================================================

(deftest ^:toolchain replacing-any-declaration-with-itself-is-identity
  (if-not (toolchain?)
    (is true "toolchain absent")
    (doseq [[src lines opts] [[ts [4 5 10 14 16 20 22 24 27] nil]
                              [js [3 5 9 10] jso]]
            l lines]
      (let [{:keys [start-line end-line]} (e/decl-extent src l opts)
            own (str/join "\n" (subvec (str/split src #"\n" -1) (dec start-line) end-line))
            r (e/replace-decl src l own opts)]
        (is (:ok r) (pr-str l r))
        (is (= src (:source r)) (str "line " l))
        (is (= own (:deleted-text r)))))))

(deftest ^:toolchain replace-lands-and-indents-a-member
  (if-not (toolchain?)
    (is true "toolchain absent")
    (do
      (let [r (e/replace-decl ts 24 "run(): number { return 1; }")]
        (is (:ok r))
        (is (str/includes? (:source r) "\n  run(): number { return 1; }\n"))
        (is (= "  run(): void {}" (:deleted-text r))))
      (let [r (e/replace-decl ts 22 "@Input() value = 2;")]
        (is (str/includes? (:source r) "  @Input() value = 2;\n")))
      (let [r (e/replace-decl js 3 "const add = (a, b) => b + a;" jso)]
        (is (str/includes? (:source r) "const add = (a, b) => b + a;\n")))
      (testing "replace-decl-with renders a parsed node"
        (let [node (first (:decls (parse/parse "function mul(a, b) { return 0; }\n" jso)))
              r (e/replace-decl-with js 5 node)]
          (is (:ok r))
          (is (str/includes? (:source r) "function mul(a, b) { return 0; }\n\nclass K")))))))

(deftest ^:toolchain an-edit-that-breaks-the-parse-is-refused-with-diagnostics
  (if-not (toolchain?)
    (is true "toolchain absent")
    (do
      (let [r (e/replace-decl ts 16 "function over(x: any {")]
        (is (= :edit/introduces-syntax-error (:error r)))
        (is (seq (:diagnostics r)))
        (is (not (contains? r :source)) "the original is never handed back as edited"))
      (let [r (e/insert-decl-after js 5 "function (" jso)]
        (is (= :edit/introduces-syntax-error (:error r))))
      (testing "broken INPUT is named as such, and no edit is attempted"
        (let [r (e/replace-decl "const a = 1;\nfunction (\n" 1 "const a = 2;")]
          (is (= :edit/input-not-clean (:error r)))
          (is (seq (:diagnostics r))))))))

(deftest ^:toolchain insert-follows-sibling-indentation-and-spacing
  (if-not (toolchain?)
    (is true "toolchain absent")
    (do
      (testing "tight enum members stay tight"
        (is (str/includes? (:source (e/insert-decl-after ts 10 "Blue,"))
                           "  Red,\n  Blue,\n  Green,")))
      (testing "blank-separated class members stay separated, at the member column"
        (is (str/includes? (:source (e/insert-decl-after ts 24 "stop(): void {}"))
                           "  run(): void {}\n\n  stop(): void {}\n}")))
      (testing "an interface member"
        (is (str/includes? (:source (e/insert-decl-after ts 5 "perimeter(): number;"))
                           "  area(): number;\n  perimeter(): number;\n  name: string;")))
      (testing "a top-level declaration gets one blank line"
        (let [r (e/insert-decl-after js 3 "const sub = (a, b) => a - b;" jso)]
          (is (= "" (:deleted-text r)))
          (is (str/includes? (:source r)
                             "const add = (a, b) => a + b;\n\nconst sub = (a, b) => a - b;\n\nfunction mul")))))))

(deftest ^:toolchain delete-takes-one-blank-line
  (if-not (toolchain?)
    (is true "toolchain absent")
    (do
      (let [r (e/delete-decl js 5 jso)]
        (is (:ok r))
        (is (= "function mul(a, b) {\n  return a * b;\n}" (:deleted-text r)))
        (is (str/includes? (:source r) "const add = (a, b) => a + b;\n\nclass K")))
      (let [r (e/delete-decl ts 14)]
        (is (str/includes? (:source r) "}\n\nfunction over(x: number): number;\nfunction over(x: any)")))
      (let [r (e/delete-decl ts 24)]
        (is (str/includes? (:source r) "  @Input() value = 1;\n}")))
      (testing "the last declaration of a file keeps the file newline-terminated"
        (let [r (e/delete-decl ts 27)]
          (is (str/ends-with? (:source r) "  run(): void {}\n}\n")))))))

(deftest ^:toolchain a-declaration-sharing-a-line-with-code-is-refused
  (if-not (toolchain?)
    (is true "toolchain absent")
    (do
      (is (= :edit/shared-line (:error (e/replace-decl "const a = 1; const b = 2;\n" 1 "const a = 3;"))))
      (testing "a trailing comment is not code"
        (is (:ok (e/replace-decl "const a = 1; // one\n" 1 "const a = 3;")))))))

(deftest ^:toolchain crlf-sources-keep-their-line-endings
  (if-not (toolchain?)
    (is true "toolchain absent")
    (let [src "const a = 1;\r\n\r\nconst b = 2;\r\n"
          r (e/replace-decl src 1 "const a = 3;")]
      (is (= "const a = 3;\r\n\r\nconst b = 2;\r\n" (:source r)))
      (is (= src (:source (e/replace-decl src 1 (:deleted-text r))))))))

;; =============================================================================
;; The TCK laws
;; =============================================================================

(def fixtures
  {:typescript {:source ts :decl-line 16
                :new-text "function over(x: any): any {\n  return 42;\n}"}
   :javascript {:source js :decl-line 5
                :new-text "function mul(a, b) {\n  return b * a;\n}"}})

(def edit-laws
  #{:verify/accepts-the-fixture
    :extent/covers-the-declaration-line
    :extent/refuses-a-line-outside-the-source
    :edit/replacing-a-declaration-with-itself-is-identity
    :edit/replace-lands-the-new-text-and-still-verifies
    :edit/refuses-an-address-outside-the-source
    :edit/insert-keeps-the-anchor-and-still-verifies
    :edit/delete-removes-the-declaration-and-still-verifies})

(deftest ^:toolchain every-extent-and-edit-law-runs-and-passes-for-both-languages
  (if-not (toolchain?)
    (is true "toolchain absent; the behaviour laws were not measured")
    (doseq [tier [d/javascript d/typescript]]
      (let [r (tck/conform tier (fixtures (:language tier)))
            ran (into {} (map (juxt :law identity)) (:runs r))
            skipped (into #{} (map :law) (:skips r))]
        (doseq [law edit-laws]
          (is (not (skipped law)) (str (:language tier) " skipped " law))
          (is (:ok (ran law)) (str (:language tier) " " law ": " (:detail (ran law)))))))))
