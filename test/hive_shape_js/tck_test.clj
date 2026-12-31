(ns hive-shape-js.tck-test
  "hive-shape's conformance kit, run in FULL against both tiers: every law of
   the descriptor, behaviour and module rungs, with a fixture that supplies
   every input a law reads. The acceptance is all three rungs measured, zero
   failures and zero skips; a limit is never a skip, it is a README line.

   The module rung shells out to node and the staged TypeScript compiler.
   Without them the test passes unmeasured and says so, like every other
   `^:toolchain` test here."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-js.descriptor :as d]
            [hive-shape-js.parse :as parse]
            [hive-shape.lang.tck :as tck]))

(def ts-source
  (str "import { Base } from './shapes/shape';\n"
       "import type { Shape } from './shapes/shape';\n\n"
       "/** Doubles a number. */\n"
       "export function twice(x: number): number {\n"
       "  return x * 2;\n"
       "}\n\n"
       "export class Square extends Base {\n"
       "  constructor(private side: number) {\n"
       "    super();\n"
       "  }\n"
       "  area(): number {\n"
       "    return this.side * this.side;\n"
       "  }\n"
       "}\n\n"
       "export const unit: Shape | null = null;\n"))

(def js-source
  (str "import { Counter } from './lib/counter.js';\n"
       "const legacy = require('./lib/legacy.cjs');\n\n"
       "/** Adds two numbers. */\n"
       "function add(a, b) {\n"
       "  return a + b;\n"
       "}\n\n"
       "class Tally extends Counter {\n"
       "  bump() {\n"
       "    return add(this.n, 1);\n"
       "  }\n"
       "}\n\n"
       "module.exports = { add, Tally, legacy };\n"))

(defn- fact-decl
  "A declaration the kernel fragment carries: bigint in, bigint out,
   arithmetic, `===` and recursion. Read through the helper, as `:parse`
   answers it."
  [lang]
  {:name "fact" :lang lang
   :src (str "function fact(n: bigint): bigint {\n"
             "  if (n === 0n) { return 1n; }\n"
             "  return n * fact(n - 1n);\n}")})

(defn- greet-decl
  "One it does not: a template string is outside the fragment."
  [lang]
  {:name "greet" :lang lang
   :src "function greet(name: string): string { return `hi ${name}`; }"})

(def fixtures
  "Every input a built-in law reads, per language."
  {:typescript {:source        ts-source
                :decl-line     5
                :new-text      "export function twice(x: number): number {\n  return x + x;\n}"
                :absent-import "./nowhere/absent"
                :root          "test/golden/tsmod"
                :provable-decl   (fact-decl :ts)
                :unprovable-decl (greet-decl :ts)
                :ref-id        "src.shapes.shape/Base"}
   :javascript {:source        js-source
                :decl-line     5
                :new-text      "function add(a, b) {\n  return b + a;\n}"
                :absent-import "./nowhere/absent.js"
                :root          "test/golden/jsmod"
                :provable-decl   (fact-decl :ts)
                :unprovable-decl (greet-decl :ts)
                :ref-id        "lib.counter/Counter"}})

(defn- report-of
  "The tck report for `tier` over its full fixture."
  [tier]
  (tck/conform tier (fixtures (:language tier))))

(deftest the-descriptor-rung-holds-without-a-toolchain
  (doseq [tier [d/javascript d/typescript]]
    (let [r (tck/conform tier {})
          desc (get-in r [:rungs :rung/descriptor])]
      (testing (:language tier)
        (is (pos? (:ran desc)))
        (is (zero? (:failed desc)) (str/join "\n" (tck/explain r)))
        (is (zero? (:skipped desc)))))))

(deftest ^:toolchain every-law-of-every-rung-runs-and-passes-for-both-languages
  (if-not (parse/available?)
    (is true "SKIPPED: node or the staged typescript is absent; the behaviour and module rungs were not measured")
    (doseq [tier [d/javascript d/typescript]]
      (let [r (report-of tier)
            lines (str/join "\n" (tck/explain r))]
        (println lines)
        (testing (:language tier)
          (is (:ok r) lines)
          (is (empty? (:skips r)) (str "every law must run; skipped: " (pr-str (:skips r))))
          (doseq [rung [:rung/descriptor :rung/behaviour :rung/module]]
            (let [{:keys [ran failed skipped]} (get-in r [:rungs rung])]
              (is (pos? ran) (str rung " was measured"))
              (is (zero? failed) (str rung " failed " failed))
              (is (zero? skipped) (str rung " skipped " skipped)))))))))
