(ns hive-shape-js.index-refs-test
  "The module index and refs: pure promotion over a recorded helper answer
   (a stub host, injected through `jsast/*host*`), then the real compiler
   over test/golden/tsmod and test/golden/jsmod, and the tck module laws
   :index/* and :refs/* for both languages."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.descriptor :as descriptor]
            [hive-shape-js.index :as index]
            [hive-shape-js.parse :as parse]
            [hive-shape-js.port :as port]
            [hive-shape-js.refs :as refs]
            [hive-shape.lang.schema :as ls]
            [hive-shape.lang.tck :as tck]))

(def tsmod "test/golden/tsmod")
(def jsmod "test/golden/jsmod")

(def ts-ref-id "src.shapes.shape/Base")
(def js-ref-id "lib.counter/Counter")

;; =============================================================================
;; A stub host: answers recorded values, records what it was asked
;; =============================================================================

(defrecord StubHost [index-answer refs-answer calls]
  port/IAstSource
  (available? [_] true)
  (ast-of [_ _] {:error :stub/no-parse :reason "stub"})
  (ast-of [_ _ _] {:error :stub/no-parse :reason "stub"})
  (index-of [_ root] (swap! calls conj [:index root]) index-answer)
  (refs-of [_ root file name pos] (swap! calls conj [:refs root file name pos]) refs-answer))

(defn- stub
  ([ia] (stub ia nil))
  ([ia ra] (->StubHost ia ra (atom []))))

(def ^:private stub-root
  "A real directory whose files the stub answer describes."
  jsmod)

(defn- counter-src [] (slurp (io/file jsmod "lib/counter.js")))

(defn- counter-row
  "The helper's row for lib/counter.js, recorded off the real compiler."
  []
  (let [src (counter-src)
        start-of (fn [s] (str/index-of src s))]
    {:file "lib/counter.js"
     :language "js"
     :declarations
     [{:kind "ClassDeclaration" :name "Counter"
       :start (- (start-of "export class Counter") (count "/** Counts up. \"Counter\" in a string is not a site. */\n"))
       :end (+ (start-of "\n\nexport class LoudCounter") 0)
       :start-line 1 :end-line 10
       :name-pos {:line 2 :col 14 :start (+ (start-of "export class Counter") 13)
                  :end (+ (start-of "export class Counter") 20)}
       :exported true
       :members [{:kind "Constructor" :name ""
                  :start (start-of "constructor(") :end (+ (start-of "this.n = start;\n  }") 19)
                  :start-line 3 :end-line 5 :name-pos nil :exported false}]}]
     :imports []
     :heritage []}))

(deftest probe-answers-without-indexing
  (let [h (stub {:files []})]
    (is (= {:available? true} (index/index-module stub-root {:probe? true :host h})))
    (is (empty? @(:calls h)) "a probe never walks the module")))

(deftest an-invalid-root-is-refused-by-name
  (is (= :index/invalid-root (:error (index/index-module "/no/such/dir" {:host (stub {})}))))
  (is (= :refs/invalid-root (:error (refs/refs "/no/such/dir" "a/b" {:host (stub {})}))))
  (is (= :refs/unreadable-id (:error (refs/refs stub-root "no-slash" {:host (stub {})})))))

(deftest the-host-refusal-is-the-answer
  (let [h (stub {:error :jsast/helper-refused :reason "boom"})]
    (binding [jsast/*host* h]
      (is (= :jsast/helper-refused (:error (index/index-module stub-root {})))
          "the entry reads *host* at call time"))))

(deftest build-promotes-a-recorded-answer
  (let [a (index/build stub-root {:files [(counter-row)] :errors []} {})
        ids (set (map :id (:nodes a)))]
    (is (ls/valid-index-answer? a) (pr-str (ls/explain-index-answer a)))
    (is (= :javascript (:language a)))
    (is (= "jsmod" (:module a)) "the package.json name")
    (is (contains? ids "lib.counter/*module*"))
    (is (contains? ids "lib.counter/Counter"))
    (is (contains? ids "lib.counter/Counter.constructor"))
    (is (= {:from "lib.counter/Counter" :to "lib.counter/Counter.constructor"
            :rel :defines-method :line 3 :confidence 1.0}
           (first (filter #(= :defines-method (:rel %)) (:edges a)))))
    (is (= "lib.counter/Counter"
           (:parent (first (filter #(= "lib.counter/Counter.constructor" (:id %)) (:nodes a))))))))

(deftest each-tier-indexes-in-its-own-language
  (testing "a root the inference reads as TypeScript still answers :javascript through the :javascript tier"
    (let [answer {:files [(counter-row)] :errors [] :tsconfig true}
          h (stub answer)]
      (is (= :typescript (:language (index/index-module stub-root {:host h})))
          "the shared entry infers from the root")
      (is (= :javascript (:language (index/index-javascript stub-root {:host h}))))
      (is (= :typescript (:language (index/index-typescript stub-root {:host h}))))
      (is (= :typescript (:language (index/index-javascript stub-root {:host h :lang :ts})))
          "an explicit :lang still wins")))
  (testing "each descriptor names its own index entry"
    (is (= 'hive-shape-js.index/index-javascript (:index descriptor/javascript)))
    (is (= 'hive-shape-js.index/index-typescript (:index descriptor/typescript)))))

(deftest import-and-inherit-edges-are-pure
  (is (= [{:from "app/*module*" :to "lib.index/*module*" :rel :imports :confidence 1.0 :line 1}
          {:from "app/*module*" :to "react" :rel :imports :confidence 0.5 :line 2}]
         (index/import-edges {:file "app.mjs"
                              :imports [{:specifier "./lib/index.js" :resolved "lib/index.js" :line 1}
                                        {:specifier "react" :resolved nil :line 2}]})))
  (let [by-start {["a.ts" 10] "a/B" ["a.ts" 0] "a/A"}]
    (is (= [{:from "a/B" :to "a/A" :rel :inherits :confidence 1.0 :line 3}
            {:from "a/B" :to "Error" :rel :inherits :confidence 0.5 :line 3}]
           (index/inherit-edges by-start
                                {:file "a.ts"
                                 :heritage [{:owner 10 :name "A" :line 3 :target {:file "a.ts" :start 0}}
                                            {:owner 10 :name "Error" :line 3 :target nil}]})))))

(deftest refs-promotes-the-language-service-answer
  (let [row (counter-row)
        answer {:sites [{:file "lib/counter.js" :line 2 :col 14 :end-col 21 :text "Counter" :kind "def"}
                        {:file "app.mjs" :line 1 :col 10 :end-col 17 :text "Counter" :kind "def"}
                        {:file "app.mjs" :line 5 :col 17 :end-col 24 :text "Counter" :kind "use"}
                        {:file "x.js" :line 1 :col 10 :end-col 11 :text "C" :kind "use"}]
                :errors []}
        h (stub {:files [row] :errors []} answer)
        a (refs/refs stub-root js-ref-id {:host h})]
    (is (ls/valid-refs-answer? a) (pr-str (ls/explain-refs-answer a)))
    (is (= 1 (count (filter #(= :def (:kind %)) (:sites a)))) "the import binding is a use")
    (is (= {:file "lib/counter.js" :line 2 :col 14 :end-col 21 :kind :def :text "Counter" :confidence 1.0}
           (refs/def-site-of a)))
    (is (= 3 (count (:sites a))) "an aliased binding whose text is not the name is not a site")
    (is (= ["lib/counter.js" "Counter" {:line 2 :col 14}]
           (subvec (vec (last @(:calls h))) 2)))))

;; =============================================================================
;; The real compiler over the golden modules
;; =============================================================================

(defn- edges-of [a rel] (set (map (juxt :from :to) (filter #(= rel (:rel %)) (:edges a)))))

(deftest ^:toolchain tsmod-indexes-with-resolved-imports-and-heritage
  (if-not (parse/available?)
    (is true "SKIPPED: node or the staged typescript is absent")
    (let [a (index/index-module tsmod {})]
      (is (ls/valid-index-answer? a) (pr-str (ls/explain-index-answer a)))
      (is (= :typescript (:language a)))
      (is (= {:nodes 23 :files 5 :edges 13 :errors 0} (:stats a)))
      (testing "imports resolve through tsconfig paths, index files and relative paths"
        (is (= #{["src.main/*module*" "src.shapes.index/*module*"]
                 ["src.shapes.circle/*module*" "src.shapes.shape/*module*"]
                 ["src.shapes.circle/*module*" "src.util.math/*module*"]
                 ["src.shapes.index/*module*" "src.shapes.shape/*module*"]
                 ["src.shapes.index/*module*" "src.shapes.circle/*module*"]}
               (edges-of a :imports))))
      (testing "extends and implements resolve through the checker"
        (is (= #{["src.shapes.circle/Circle" "src.shapes.shape/Base"]
                 ["src.shapes.shape/Base" "src.shapes.shape/Shape"]}
               (edges-of a :inherits))))
      (is (contains? (edges-of a :defines-method)
                     ["src.shapes.shape/Base" "src.shapes.shape/Base.describe"]))
      (is (not-any? #(re-find #"^'" (:name %)) (:nodes a))
          "import and export statements are edges, not nodes"))))

(deftest ^:toolchain jsmod-indexes-esm-and-commonjs
  (if-not (parse/available?)
    (is true "SKIPPED: node or the staged typescript is absent")
    (let [a (index/index-module jsmod {})
          ids (set (map :id (:nodes a)))]
      (is (ls/valid-index-answer? a) (pr-str (ls/explain-index-answer a)))
      (is (= :javascript (:language a)))
      (is (contains? ids "lib.legacy/legacyAdd") "the CommonJS file is indexed")
      (is (= #{["app/*module*" "lib.index/*module*"]
               ["app/*module*" "lib.legacy/*module*"]
               ["lib.index/*module*" "lib.counter/*module*"]}
             (edges-of a :imports)))
      (is (= #{["lib.counter/LoudCounter" "lib.counter/Counter"]} (edges-of a :inherits))))))

(defn- slice-of [root {:keys [file line col end-col]}]
  (let [l (nth (str/split-lines (slurp (io/file root file))) (dec line))]
    (subs l (dec col) (dec end-col))))

(deftest ^:toolchain refs-through-the-language-service
  (if-not (parse/available?)
    (is true "SKIPPED: node or the staged typescript is absent")
    (doseq [[root id nm n-sites] [[tsmod ts-ref-id "Base" 9]
                                  [jsmod js-ref-id "Counter" 6]
                                  [tsmod "src.util.math/scale" "scale" 3]]]
      (testing id
        (let [a (refs/refs root id {})]
          (is (ls/valid-refs-answer? a) (pr-str (ls/explain-refs-answer a)))
          (is (= nm (:name a)))
          (is (= n-sites (count (:sites a))))
          (is (= 1 (count (filter #(= :def (:kind %)) (:sites a)))))
          (is (every? #(= nm (slice-of root %)) (:sites a)) "[col,end-col) is the name")
          (is (every? (comp number? :confidence) (:sites a)))
          (is (not-any? #(and (= "src/shapes/shape.ts" (:file %)) (#{11 14} (:line %))) (:sites a))
              "a name in a string or a comment is never a site"))))))

(deftest ^:toolchain refs-refuses-an-id-it-did-not-mint
  (if-not (parse/available?)
    (is true "SKIPPED: node or the staged typescript is absent")
    (is (= :refs/unknown-id (:error (refs/refs tsmod "src.nope/Nothing" {}))))))

(deftest ^:toolchain the-tck-module-laws-hold-for-both-languages
  (if-not (parse/available?)
    (is true "SKIPPED: node or the staged typescript is absent")
    (doseq [[tier root rid] [[descriptor/typescript tsmod ts-ref-id]
                             [descriptor/javascript jsmod js-ref-id]]]
      (let [r (tck/conform tier {:root root :ref-id rid})
            ours? #(contains? #{"index" "refs"} (namespace (:law %)))
            runs (filter ours? (:runs r))
            skips (filter ours? (:skips r))]
        (testing (:language tier)
          (is (= 9 (count runs)) "every :index/* and :refs/* law ran")
          (is (empty? skips) (pr-str skips))
          (is (every? :ok runs) (pr-str (remove :ok runs))))))))
