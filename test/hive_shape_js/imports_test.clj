(ns hive-shape-js.imports-test
  "ES import edits and the rewrite pattern, for TypeScript and JavaScript,
   plus every tck :imports/* behaviour law and a full behaviour-rung
   `tck/conform` for both tiers.

   Tests marked `^:toolchain` need node and the staged compiler; without them
   they pass unmeasured and say so. Refusals that must not reach a parser run
   against a recording stub host bound through `jsast/*host*`."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.descriptor :as d]
            [hive-shape-js.imports :as im]
            [hive-shape-js.parse :as parse]
            [hive-shape-js.port :as port]
            [hive-shape-js.rewrite :as rw]
            [hive-shape.lang.schema :as ls]
            [hive-shape.lang.tck :as tck]))

(defn- toolchain? [] (parse/available?))

(defn- ok [r] (or (:ok r) r))

(def ts
  (str "#!/usr/bin/env node\n'use strict';\n\n"
       "import a, { b as c } from './x';\n"
       "import type { E } from './y';\n"
       "import './side.css';\n"
       "import * as ns from 'z';\n\n"
       "export function f(): number {\n  return 1;\n}\n"))

(def js
  (str "import { readFile } from \"node:fs\"\n"
       "import path from \"node:path\"\n\n"
       "function main() {\n  return path.join('a', 'b');\n}\n"))

;; =============================================================================
;; Pure reading and rendering
;; =============================================================================

(deftest an-import-declaration-reads-and-renders-back
  (doseq [t ["import a, { b as c, type D } from './x';"
             "import type { E } from \"y\""
             "import './side.css';"
             "import * as ns from 'z';"
             "import {\n  a,\n  b,\n} from 'q';"]]
    (is (= t (im/render-import (im/read-import t))) t))
  (is (nil? (im/read-import "import { /* c */ a } from 'q';"))
      "a clause it cannot read is nil, never a guess")
  (is (= "type" (:default (im/read-import "import type from 'm';")))
      "`import type from` binds a default named type"))

(defn- recording-host
  [calls]
  (reify port/IAstSource
    (available? [_] true)
    (ast-of [_ s] (swap! calls conj s) {:declarations [] :diagnostics []})
    (ast-of [_ s _] (swap! calls conj s) {:declarations [] :diagnostics []})
    (index-of [_ _] {:error :stub})
    (refs-of [_ _ _ _ _] {:error :stub})))

(deftest malformed-ops-and-commonjs-are-refused-before-any-parse
  (let [calls (atom [])]
    (binding [jsast/*host* (recording-host calls)]
      (doseq [ops [{:bogus ["x"]} {:add "not-a-sequence"} {:remove [""]} nil]]
        (is (= :imports/not-import-ops (:error (im/edit-imports ts ops))) (pr-str ops)))
      (is (= :imports/commonjs-unsupported
             (:error (im/edit-imports js {:add ["const fs = require('fs')"]}))))
      (is (= :imports/unreadable-path
             (:error (im/edit-imports js {:remove ["'quoted'"]}))))
      (is (= {:ok ts} (im/edit-imports ts {})) "the empty edit asks nothing")
      (is (empty? @calls) "no refusal and no empty edit reached the parser"))))

;; =============================================================================
;; Each op, TypeScript
;; =============================================================================

(deftest ^:toolchain each-op-against-typescript
  (if-not (toolchain?)
    (is true "toolchain absent")
    (let [e #(ok (im/edit-imports ts %))]
      (testing "identity and absent removal"
        (is (= ts (e {})))
        (is (= ts (e {:remove ["absent"]})))
        (is (= ts (e {:remove ["import { nope } from './x'"]}))))
      (testing "remove a whole module, or bindings"
        (is (not (str/includes? (e {:remove ["./x"]}) "./x")))
        (is (str/includes? (e {:remove ["import { b as c } from './x'"]})
                           "import a from './x';"))
        (is (not (str/includes? (e {:remove ["import a, { b as c } from './x'"]}) "./x"))))
      (testing "merge into the same module"
        (is (str/includes? (e {:add ["import { d } from './x'"]})
                           "import a, { b as c, d } from './x';")))
      (testing "import type stays distinct"
        (is (str/includes? (e {:add ["import type { F } from './y'"]})
                           "import type { E, F } from './y';"))
        (let [s (e {:add ["import { F } from './y'"]})]
          (is (str/includes? s "import type { E } from './y';"))
          (is (str/includes? s "import { F } from './y';"))))
      (testing "a new module lands in sorted position in the import block"
        (let [s (e {:add ["import q from './a'"]})]
          (is (< (str/index-of s "./a'") (str/index-of s "./x'")))
          (is (str/starts-with? s "#!/usr/bin/env node\n'use strict';\n"))))
      (testing "side-effect imports"
        (is (str/includes? (e {:add ["./m"]}) "import './m';"))
        (is (= ts (e {:add ["./side.css"]})) "a present module is a no-op")
        (is (not (str/includes? (e {:remove ["./side.css"]}) "side.css"))))
      (testing "already present is a no-op"
        (is (= ts (e {:add ["import * as ns from 'z'"]})))
        (is (= ts (e {:add ["import { b as c } from './x'"]}))))
      (testing ":remove runs before :add"
        (is (str/includes? (e {:remove ["./x"] :add ["import { d } from './x'"]})
                           "import { d } from './x';"))))))

;; =============================================================================
;; Each op, JavaScript
;; =============================================================================

(deftest ^:toolchain each-op-against-javascript
  (if-not (toolchain?)
    (is true "toolchain absent")
    (let [e #(ok (im/edit-imports js %))]
      (is (= js (e {})))
      (is (str/includes? (e {:add ["import { writeFile } from 'node:fs'"]})
                         "import { readFile, writeFile } from \"node:fs\""))
      (testing "a new import copies the file's quote and semicolon style"
        (is (str/includes? (e {:add ["import util from 'node:util'"]})
                           "import util from \"node:util\"\n")))
      (is (not (str/includes? (e {:remove ["node:path"]}) "node:path")))
      (testing "a file with no import gets one after its header"
        (let [s (ok (im/edit-imports "'use strict';\n\nfoo();\n" {:add ["import x from 'x'"]}))]
          (is (= "'use strict';\nimport x from 'x';\n\nfoo();\n" s))))
      (testing "require is a stated limit, refused by name"
        (is (= :imports/commonjs-unsupported
               (:error (im/edit-imports js {:remove ["require('node:fs')"]}))))))))

;; =============================================================================
;; The rewrite pattern
;; =============================================================================

(deftest pattern-refuses-blank-and-non-source-as-values
  (is (= :pattern/blank (:error (rw/pattern "  " {}))))
  (is (= :pattern/not-source (:error (rw/pattern 42 {}))))
  (is (= #{:f :x} (rw/holes "__f(__x) + __X + _y")) "an upper-case or single underscore is no hole"))

(deftest ^:toolchain pattern-answers-a-pattern-answer-with-its-role
  (if-not (toolchain?)
    (is true "toolchain absent")
    (doseq [[snippet role holes] [["__f(__x)" :expr #{:f :x}]
                                  ["__a + __b" :expr #{:a :b}]
                                  ["<div>{__x}</div>" :expr #{:x}]
                                  ["return __x;" :stmt #{:x}]
                                  ["if (__c) { __body(); }" :stmt #{:c :body}]
                                  ["function __name(__a) { return __a; }" :decl #{:name :a}]
                                  ["const __x = __y;" :decl #{:x :y}]
                                  ["interface __i { x: __t }" :decl #{:i :t}]]]
      (let [a (rw/pattern snippet {})]
        (is (ls/valid-pattern-answer? a) (pr-str snippet a))
        (is (= role (:role a)) snippet)
        (is (= holes (:holes a)) snippet))))
  (when (toolchain?)
    (is (= :pattern/unparseable (:error (rw/pattern "foo(" {}))))))

;; =============================================================================
;; The TCK
;; =============================================================================

(def fixtures
  {:typescript {:source (str "import { Injectable } from './di';\n\n"
                             "export class Svc {\n  run(): void {}\n}\n")
                :decl-line 3
                :new-text "export class Svc {\n  run(): number { return 1; }\n}"
                :absent-import "./never-imported"}
   :javascript {:source (str "import path from 'node:path';\n\n"
                             "function mul(a, b) {\n  return a * b;\n}\n")
                :decl-line 3
                :new-text "function mul(a, b) {\n  return b * a;\n}"
                :absent-import "node:never"}})

(def import-laws
  #{:imports/the-empty-edit-is-the-identity
    :imports/removing-an-absent-path-is-a-no-op
    :imports/refuses-ops-that-are-not-import-ops})

(deftest ^:toolchain every-imports-law-runs-and-the-behaviour-rung-is-clean
  (if-not (toolchain?)
    (is true "toolchain absent; the behaviour laws were not measured")
    (doseq [tier [d/javascript d/typescript]]
      (let [r (tck/conform tier (fixtures (:language tier)))
            ran (into {} (map (juxt :law identity)) (:runs r))
            skipped (into #{} (map :law) (:skips r))
            failed (remove :ok (:runs r))]
        (doseq [law import-laws]
          (is (not (skipped law)) (str (:language tier) " skipped " law))
          (is (:ok (ran law)) (str (:language tier) " " law ": " (:detail (ran law)))))
        (is (empty? failed)
            (str (:language tier) " failures: " (pr-str (map (juxt :law :detail) failed))))))))
