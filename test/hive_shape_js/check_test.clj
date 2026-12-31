(ns hive-shape-js.check-test
  "The module gate: cost order, stop at the first refusal, a skipped gate is
   never a pass, and the answer is a CheckAnswer.

   The unit tests inject a stub host, a stub helper, a stub runner and a stub
   tool probe through the dynamic seams; nothing is redefined. Tests marked
   `^:toolchain` run the real compiler and formatter on
   test/golden/checkmod and say so when a tool is absent."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.check :as check]
            [hive-shape-js.descriptor :as d]
            [hive-shape-js.parse :as parse]
            [hive-shape-js.port :as port]
            [hive-shape.lang.schema :as ls]
            [hive-shape.lang.tck :as tck]))

(def clean-root (.getAbsolutePath (io/file "test/golden/checkmod/clean")))
(def typeerr-root (.getAbsolutePath (io/file "test/golden/checkmod/typeerr")))

(defn- stub-host
  "An IAstSource answering `diagnostics` for any source, recording paths."
  [calls diagnostics]
  (reify port/IAstSource
    (available? [_] true)
    (ast-of [_ _s] {:declarations [] :diagnostics diagnostics :language "ts"})
    (ast-of [_ _s opts] (swap! calls conj [:parse (:path opts)])
      {:declarations [] :diagnostics diagnostics :language "ts"})
    (index-of [_ _r] {:files [] :errors []})
    (refs-of [_ _r _f n _p] {:name n :sites [] :errors []})))

(defn- run-with
  "check-module under stubs. Answers [answer calls]."
  [{:keys [diagnostics helper tools exits opts files root]
    :or {diagnostics [] helper {:config "tsconfig.json" :files 1 :diagnostics []}
         tools {:tsconfig? true :package-json? true :prettier nil :biome nil
                :deno "/x/deno" :deno-config? true :npm "/x/npm"}
         exits {} opts {} files [] root clean-root}}]
  (let [calls (atom [])]
    [(binding [jsast/*host* (stub-host calls diagnostics)
               check/*helper* (fn [args _] (swap! calls conj [:helper (first args)]) helper)
               check/*tools* (fn [_] tools)
               check/*runner* (fn [argv _dir]
                                (swap! calls conj [:run (vec argv)])
                                {:exit (get exits (second argv) 0) :out (str (second argv) " said no") :err ""})]
       (check/check-module root files opts))
     @calls]))

(deftest a-clean-module-runs-every-gate-in-cost-order
  (let [[a calls] (run-with {})]
    (is (ls/valid-check-answer? a) (pr-str a))
    (is (true? (:ok a)))
    (is (= ["syntax" "tsc --noEmit -p ." "deno fmt --check"] (mapv :gate (:runs a))))
    (is (every? (comp string? :reason) (:runs a)) "each gate carries a reason")
    (is (= [{:gate "test" :reason "npm test runs only under opts {:tests? true}"}] (:skipped a))
        "the tests are opt-in, and skipping them is SAID")
    (is (= [:parse :helper :run] (distinct (map first calls))) "syntax, then the compiler, then the shell")))

(deftest the-tests-run-only-on-opt-in
  (let [[a calls] (run-with {:opts {:tests? true}})]
    (is (= "npm test" (:gate (last (:runs a)))))
    (is (some #{[:run ["/x/npm" "test"]]} calls)))
  (let [[a _] (run-with {:opts {:tests? true :skip-tests? true}})]
    (is (not-any? #(= "npm test" (:gate %)) (:runs a)) ":skip-tests? wins, as the TCK passes it"))
  (let [[a _] (run-with {:opts {:tests? true}
                         :tools {:tsconfig? true :package-json? false :deno "/x/deno" :npm "/x/npm"}})]
    (is (= "no package.json under root" (:reason (first (filter #(= "test" (:gate %)) (:skipped a))))))))

(deftest a-syntax-error-stops-the-run-and-names-the-file
  (let [[a calls] (run-with {:diagnostics [{:line 3 :col 7 :message "';' expected."}]})]
    (is (ls/valid-check-answer? a))
    (is (false? (:ok a)))
    (is (= "syntax" (:failed a)))
    (is (= 1 (count (:runs a))) "nothing after the refusing gate ran")
    (is (str/includes? (:output (first (:runs a))) "src/math.ts:3:7 ';' expected."))
    (is (not-any? #(= :helper (first %)) calls) "the compiler was never asked")
    (is (= #{"typecheck" "format" "test"} (set (map :gate (:skipped a)))))))

(deftest touched-files-narrow-the-syntax-gate
  (let [[_ calls] (run-with {:files ["src/math.ts" "README.md"]})]
    (is (= [[:parse "src/math.ts"]] (filter #(= :parse (first %)) calls))
        "a non-source file is not parsed, and only the touched source is"))
  (let [[a _] (run-with {:files ["src/gone.ts"]})]
    (is (false? (:ok a)))
    (is (str/includes? (:output (first (:runs a))) "no such file"))))

(deftest a-type-error-is-refused-with-the-compilers-words
  (let [[a _] (run-with {:helper {:config "tsconfig.json" :files 2
                                  :diagnostics [{:code 2322 :file "src/broken.ts" :line 3 :col 14
                                                 :message "Type 'number' is not assignable to type 'string'."}]}})]
    (is (= "tsc --noEmit -p ." (:failed a)))
    (is (str/includes? (:output (last (:runs a))) "src/broken.ts:3:14 TS2322"))))

(deftest no-tsconfig-skips-the-type-gate-and-says-why
  (let [[a _] (run-with {:helper {:skipped true :reason "no tsconfig.json under /r"}})]
    (is (true? (:ok a)))
    (is (not-any? #(str/starts-with? (:gate %) "tsc") (:runs a)))
    (is (some #(and (= "typecheck" (:gate %)) (str/includes? (:reason %) "tsconfig")) (:skipped a)))))

(deftest a-helper-that-cannot-run-refuses-rather-than-passes
  (let [[a _] (run-with {:helper {:error :node/no-toolchain :reason "node is not runnable"}})]
    (is (false? (:ok a)))
    (is (str/includes? (:output (last (:runs a))) "node is not runnable"))))

(deftest the-projects-own-formatter-wins-and-absent-is-never-a-pass
  (is (= ["/p/prettier" "--check" "."] (:argv (check/formatter-plan {:prettier "/p/prettier" :biome "/p/biome" :deno "/d" :deno-config? true}))))
  (is (= ["/p/biome" "format" "."] (:argv (check/formatter-plan {:biome "/p/biome" :deno "/d" :deno-config? true}))))
  (is (= ["/d" "fmt" "--check"] (:argv (check/formatter-plan {:deno "/d" :deno-config? true}))))
  (is (str/starts-with? (:reason (check/formatter-plan {})) "absent"))
  (let [p (check/formatter-plan {:deno "/d"})]
    (is (= "format" (:skip p))
        "deno on PATH does not make deno's style the project's: no deno.json, no deno gate")
    (is (str/includes? (:reason p) "deno.json")))
  (let [[a _] (run-with {:tools {:tsconfig? true :package-json? false}})]
    (is (true? (:ok a)) "the gates that RAN passed")
    (is (not-any? #(= "format" (:gate %)) (:runs a)) "an absent formatter is not a run")
    (is (str/includes? (:reason (first (filter #(= "format" (:gate %)) (:skipped a)))) "NOT checked")))
  (let [[a _] (run-with {:tools {:tsconfig? true :package-json? false :deno "/x/deno"}})]
    (is (true? (:ok a)))
    (is (not-any? #(= "deno fmt --check" (:gate %)) (:runs a))
        "a non-deno root is not refused for deno's style"))
  (let [[a _] (run-with {:exits {"fmt" 1}})]
    (is (= "deno fmt --check" (:failed a)))
    (is (str/includes? (:output (last (:runs a))) "fmt said no") "the formatter's own words are quoted")))

(deftest a-root-that-is-not-a-directory-is-refused-as-data
  (let [a (check/check-module (.getAbsolutePath (io/file "deps.edn")) [] {})]
    (is (= :invalid-root (:reason a)))
    (is (nil? (:runs a)))))

(deftest module-files-skip-node-modules-and-dot-dirs
  (is (= ["src/math.ts"] (check/module-files clean-root)))
  (is (= ["src/broken.ts" "src/math.ts"] (check/module-files typeerr-root))))

(deftest the-tck-check-law-holds-under-stubs
  (doseq [tier [d/javascript d/typescript]]
    (binding [jsast/*host* (stub-host (atom []) [])
              check/*helper* (fn [_ _] {:config "tsconfig.json" :files 1 :diagnostics []})
              check/*tools* (fn [_] {:tsconfig? true :deno "/x/deno"})
              check/*runner* (fn [_ _] {:exit 0 :out "" :err ""})]
      (let [r (tck/conform tier {:root clean-root})
            row (first (filter #(= :check/conforms-to-check-answer (:law %)) (:runs r)))]
        (is (:ok row) (str (:language tier) " " (pr-str row)))))))

;; =============================================================================
;; Measured
;; =============================================================================

(defn- toolchain? [] (parse/available?))

(deftest ^:toolchain the-clean-module-passes-for-real
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; not measured")
    (let [a (check/check-module clean-root [] {:skip-tests? true})]
      (is (ls/valid-check-answer? a) (pr-str a))
      (is (true? (:ok a)) (pr-str a))
      (is (= ["syntax" "tsc --noEmit -p ."] (take 2 (map :gate (:runs a)))))
      (if (check/formatter-plan (check/probe-tools clean-root))
        (is (or (some #(= "deno fmt --check" (:gate %)) (:runs a))
                (some #(= "format" (:gate %)) (:skipped a)))
            "the formatter either ran or is named as absent")))))

(deftest ^:toolchain the-type-error-variant-is-refused-by-the-pinned-compiler
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; not measured")
    (let [a (check/check-module typeerr-root [] {:skip-tests? true})]
      (is (false? (:ok a)))
      (is (= "tsc --noEmit -p ." (:failed a)))
      (is (str/includes? (:output (last (:runs a))) "src/broken.ts:3:14 TS2322")
          (pr-str a)))))

(deftest ^:toolchain the-tck-check-law-holds-for-real
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; not measured")
    (doseq [tier [d/javascript d/typescript]]
      (let [r (tck/conform tier {:root clean-root})
            row (first (filter #(= :check/conforms-to-check-answer (:law %)) (:runs r)))]
        (is (:ok row) (str (:language tier) " " (pr-str row)))))))
