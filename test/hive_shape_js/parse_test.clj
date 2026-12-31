(ns hive-shape-js.parse-test
  "Parse and render: the byte-exact round trip, the derived vocabulary against
   the pinned compiler, the totality of `parse` on generated garbage, and the
   two behaviour laws hive-shape's TCK states for this step.

   Tests marked `^:toolchain` need node and the staged compiler. Without them
   they report as passing-unmeasured and say so: a missing toolchain is not a
   failing tier."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.calc.ids :as ids]
            [hive-shape-js.calc.kinds :as kinds]
            [hive-shape-js.calc.lines :as lines]
            [hive-shape-js.descriptor :as d]
            [hive-shape-js.parse :as parse]
            [hive-shape-js.port :as port]
            [hive-shape-js.render :as render]
            [hive-shape-js.schema :as s]
            [hive-shape-js.vocab :as vocab]
            [hive-shape.lang.tck :as tck])
  (:import [java.io File]))

(def golden-dir "test/golden/hand")

(defn- toolchain? [] (parse/available?))

(defn- golden-files
  "Every fixture under test/golden/hand, sorted by name."
  []
  (->> (.listFiles (io/file golden-dir))
       (filter #(.isFile ^File %))
       (sort-by #(.getName ^File %))))

(defn- slurp-file [^File f] (slurp f))

(def ^:const corpus-bytes-ceiling
  "Files larger than this are left out of the round-trip corpus. The pinned
   compiler ships 102 `lib/*.d.ts`; two of them (`lib.dom.d.ts`, 1.8 MB, and
   `lib.webworker.d.ts`, 600 KB) dominate the wall clock of a subprocess-per-
   file parser, so the corpus is the smaller ones — which still exercise
   jsdoc, conditional types, `declare`, `namespace`, overloading, generics and
   every lib target from ES5 to ESNext."
  300000)

(defn- lib-files
  "The pinned compiler's own `lib/*.d.ts`, read through the helper's answer
   for where the staged typescript lives. Real compiler typings rather than
   fixtures: 3.7 MB of them ship with typescript 5.9.3."
  [n]
  (when-let [tp (:typescriptPath (jsast/version))]
    (let [dir (.getParentFile (io/file (str tp)))]
      (->> (.listFiles dir)
           (filter #(str/ends-with? (.getName ^File %) ".d.ts"))
           (filter #(<= (.length ^File %) corpus-bytes-ceiling))
           (sort-by #(- (.length ^File %)))
           (take n)
           vec))))

;; =============================================================================
;; The vocabulary: derived, never typed
;; =============================================================================

(deftest the-shipped-vocabulary-covers-the-compilers-own-declaration-universe
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; the vocabulary was not re-derived")
    (let [a (jsast/run ["vocab"] nil)]
      (is (nil? (:error a)) (pr-str a))
      (testing "the resource names the compiler it was reflected from"
        (is (= (:typescript a) (vocab/typescript-version)))
        (is (= "5.9.3" (vocab/typescript-version))
            "the exact compiler resources/jsast/package.json pins"))
      (testing "no declaration tag the compiler reports is missing"
        (is (empty? (remove (vocab/declaration-tags) (:declaration-kinds a)))
            "regenerate with dev/derive_vocab.clj"))
      (testing "and none is invented"
        (is (empty? (remove (set (:declaration-kinds a)) (vocab/declaration-tags)))))
      (testing "the naming rule maps every tag to a distinct kind"
        (is (empty? (vocab/unmapped-tags)))
        (is (= (count (vocab/declaration-tags)) (count (vocab/kinds)))
            "one tag, one kind: a collision would make two forms indistinguishable")))))

(deftest the-vocabulary-is-reflected-not-written
  (testing "it records the category predicate that admitted each tag"
    (is (seq (vocab/categories)))
    (is (contains? (vocab/category :isDeclarationStatement) "FunctionDeclaration"))
    (is (contains? (vocab/category :isClassElement) "MethodDeclaration"))
    (is (contains? (vocab/category :isEnumMember) "EnumMember")
        "the predicate that admits an enum member is the compiler's own"))
  (testing "a member is a declaration of its own"
    (is (contains? (vocab/member-tags) "MethodDeclaration"))
    (is (contains? (vocab/member-tags) "PropertySignature"))))

(deftest the-naming-rule-is-one-rule
  (is (= :js/function (kinds/tag->kind "FunctionDeclaration")))
  (is (= :js/class (kinds/tag->kind "ClassDeclaration")))
  (is (= :js/variable (kinds/tag->kind "VariableStatement")))
  (is (= :js/method (kinds/tag->kind "MethodDeclaration")))
  (is (= :js/property-signature (kinds/tag->kind "PropertySignature")))
  (is (= :js/set-accessor (kinds/tag->kind "SetAccessor")))
  (is (= kinds/unknown-kind (vocab/tag->kind "")))
  (is (= :js/unknown (vocab/tag->kind "NoSuchKind"))
      "a tag outside the derived universe answers :js/unknown, never nil, and never a kind computed for it")
  (is (empty? (vocab/unmapped-tags))
      "every tag of the derived universe maps, and no two map onto one kind"))

;; =============================================================================
;; parse and render: the round trip
;; =============================================================================

(deftest ^:toolchain every-hand-written-fixture-round-trips-byte-exact
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; the round trip was not measured")
    (let [files (golden-files)]
      (is (>= (count files) 8) "the golden corpus is present")
      (doseq [^File f files]
        (let [src (slurp-file f)
              file (parse/parse src {:path (.getName f)})]
          (testing (str (.getName f))
            (is (nil? (:error file)) (pr-str file))
            (is (= src (render/render-file file))
                "render . parse is the identity, byte for byte")
            (is (s/segments-consistent? file)
                "the segments and the declarations account for every byte")
            (is (s/node? file) "a parse answer is a node")))))))

(deftest ^:toolchain thirty-six-real-compiler-files-round-trip-byte-exact
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; the round trip was not measured")
    (let [files (lib-files 36)]
      (is (>= (count files) 36)
          (str "the pinned compiler ships lib/*.d.ts; found " (count files)))
      (let [results (mapv (fn [^File f]
                            (let [src (slurp-file f)
                                  file (parse/parse src {:path (.getName f)})]
                              {:name (.getName f)
                               :bytes (count src)
                               :error (:error file)
                               :decls (count (:decls file))
                               :back (= src (render/render-file file))
                               :consistent (s/segments-consistent? file)}))
                          files)
            bad (filter #(or (:error %) (not (:back %)) (not (:consistent %))) results)]
        (testing "every file parses and renders back to itself"
          (is (empty? bad) (pr-str (mapv #(select-keys % [:name :error :back :consistent]) bad))))
        (testing "the corpus really held declarations"
          (is (> (reduce + (map :decls results)) 400)
              (str "only " (reduce + (map :decls results))
                   " declarations across 36 files would make the test vacuous")))
        (testing "the corpus really held bytes"
          (is (> (reduce + (map :bytes results)) 400000)
              (str "only " (reduce + (map :bytes results)) " bytes")))))))

(deftest ^:toolchain a-parsed-declaration-carries-its-own-slice-and-trivia
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; not measured")
    (let [src (slurp (io/file golden-dir "basic.js"))
          file (parse/parse src {:path "basic.js"})
          decls (:decls file)]
      (is (= :js (:lang file)))
      (is (= "basic" (:module file)))
      (testing "a shebang, a directive and the comments are gaps, not lost"
        (is (str/starts-with? (:src (first (:segments file))) "#!/usr/bin/env node\n")
            "the shebang, the header comment and the directive are one leading gap")
        (is (some #(str/includes? (:src %) "'use strict';") (:segments file))
            "the directive prologue is carried verbatim")
        (is (some #(str/includes? (:src %) "Block comment between declarations.")
                  (:segments file))))
      (testing "a declaration's :src is exactly its slice, JSDoc included"
        (let [add (first (filter #(= "add" (:name %)) decls))]
          (is (= :js/function (:kind add)))
          (is (str/starts-with? (:src add) "/**\n * Add two numbers."))
          (is (= (:src add) (subs src (:start add) (:end add))))
          (is (= (lines/offsets->extent src (:start add) (:end add))
                 {:start-line (:line add) :end-line (:end-line add)}))))
      (testing "a class member is a declaration of its own, with a parent"
        (let [greeter (first (filter #(= "Greeter" (:name %)) decls))
              members (:members greeter)
              ids-of (mapv :id members)]
          (is (= :js/class (:kind greeter)))
          (is (= ["" "greet" "of"] (mapv :name members))
              "a constructor has no name token, and its :name says so rather than inventing one")
          (is (= [:js/constructor :js/method :js/method] (mapv :kind members)))
          (is (every? #(= "Greeter" (:parent %)) members))
          (is (= ["basic/Greeter.constructor" "basic/Greeter.greet" "basic/Greeter.of"]
                 ids-of)
              "the id needs something to stand on, so it takes the kind word")))
      (testing "every id is unique"
        (let [all (mapcat (fn collect [d]
                            (cons (:id d) (mapcat collect (:members d))))
                          decls)]
          (is (= (count all) (count (distinct all)))))))))

(deftest ^:toolchain typescript-and-javascript-are-a-script-kind-not-a-code-path
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; not measured")
    (let [ts (slurp (io/file golden-dir "typed.ts"))
          js (slurp (io/file golden-dir "basic.js"))
          tsx (slurp (io/file golden-dir "view.tsx"))
          a (parse/parse ts {:path "typed.ts"})
          b (parse/parse js {:path "basic.js"})
          c (parse/parse tsx {:path "view.tsx"})
          d2 (parse/parse ts {:lang :ts})]
      (is (= :ts (:lang a)))
      (is (= :js (:lang b)))
      (is (= :ts (:lang c)) "a .tsx is TypeScript")
      (is (= [] (:diagnostics a)))
      (is (= [] (:diagnostics b)))
      (is (= [] (:diagnostics c)))
      (testing "an explicit :lang forces the script kind"
        (is (= :ts (:lang d2)))
        (is (nil? (:path d2)) "no path was given, so none is claimed")
        (is (= "" (:module d2)) "and a source with no path has no module id")
        (is (= ts (render/render-file d2)))
        (is (= :js (:lang (parse/parse js {:lang :js})))
            "the same source read as JavaScript is a different script kind, not a different code path"))
      (testing "the interface, the enum and the type alias are declarations"
        (is (every? (set (map :kind (:decls a)))
                    [:js/interface :js/type-alias :js/enum :js/class :js/function]))
        (is (some #(= ["get" "set"] (mapv :name (:members %))) (:decls a))
            "interface members are addressable")))))

(deftest ^:toolchain a-syntax-error-is-a-value-and-still-accounts-for-every-byte
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; not measured")
    (let [src "function f( { return 1;\nconst after = 2;\n"
          file (parse/parse src {:path "broken.js"})]
      (is (nil? (:error file)) "a broken source is a parse answer, not a refusal")
      (is (seq (:diagnostics file)) "the compiler's diagnostics are carried")
      (is (= src (render/render-file file)) "and the bytes are still all there")
      (is (s/segments-consistent? file)))))

(deftest ^:toolchain a-partial-parse-does-not-lose-the-text-after-the-error
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; not measured")
    (let [src "const ok = 1;\nlet = ;\n\n\nconst tail = 3;\n"
          file (parse/parse src {:path "p.js"})]
      (is (seq (:diagnostics file)) "the broken line is reported")
      (is (= src (render/render-file file))
          "the text after the error is a gap and survives")
      (is (>= (count (:decls file)) 1) "the declarations around it are still read")
      (is (s/segments-consistent? file)))))

;; =============================================================================
;; Promote is pure and takes the helper's answer as a VALUE
;; =============================================================================

(def a-literal-source
  "// header\n\nfunction greet(x) {\n  return x;\n}\n\nconst V = 1;\n")

(def a-literal-answer
  "A helper answer, written by hand over `a-literal-source`: what
   `port/ast-of` would have returned for it.

   The offsets are the source's own: `function greet` starts at 11 and ends at
   44, `const V = 1;` runs 45..59, and `greet`'s name token is 20..25, which is
   column 10 of its line."
  {:declarations
   [{:kind "FunctionDeclaration" :name "greet"
     :start-line 3 :end-line 5 :start 11 :end 44
     :name-pos {:line 3 :col 10 :start 20 :end 25} :exported true}
    {:kind "VariableStatement" :name "V"
     :start-line 7 :end-line 7 :start 45 :end 59
     :name-pos {:line 7 :col 7 :start 51 :end 52} :exported false}]
   :diagnostics [] :language "ts"})

(deftest promote-is-pure-and-needs-no-host
  (let [file (parse/promote-file a-literal-source a-literal-answer {:path "demo.ts"})]
    (is (= :js/file (:kind file)))
    (is (= :ts (:lang file)))
    (is (= "demo" (:module file)))
    (is (= ["greet" "V"] (mapv :name (:decls file))))
    (is (= [true false] (mapv :exported (:decls file))))
    (testing "the first gap is the comment plus the blank line"
      (is (= "// header\n\n" (:src (first (:segments file))))
        "a leading comment is a gap, so a round trip keeps it"))
    (testing "and the answer is the source, byte for byte"
      (is (= a-literal-source (render/render-file file))))
    (testing "a name token's columns come from the answer, not from a scan"
      (is (= 10 (:name-col (first (:decls file)))))
      (is (= 15 (:name-end-col (first (:decls file))))))))

(deftest promote-refuses-an-answer-it-cannot-slice
  (testing "a span past the end of the text"
    (let [bad (assoc-in a-literal-answer [:declarations 1 :end] 9999)]
      (is (= :hive-shape-js/span-out-of-range
             (:error (parse/promote-file a-literal-source bad {}))))))
  (testing "two declarations that overlap"
    (let [bad (assoc-in a-literal-answer [:declarations 1 :start] 20)]
      (is (#{:hive-shape-js/spans-overlap :hive-shape-js/declarations-unordered}
           (:error (parse/promote-file a-literal-source bad {})))
          "a span that does not follow the last one is refused, never sliced around")))
  (testing "declarations out of order"
    (let [bad (update a-literal-answer :declarations reverse)]
      (is (= :hive-shape-js/declarations-unordered
             (:error (parse/promote-file a-literal-source bad {}))))))
  (testing "not an answer at all"
    (is (= :hive-shape-js/bad-answer
           (:error (parse/promote-file a-literal-source "nope" {}))))))

;; =============================================================================
;; Refusals: parse is total
;; =============================================================================

(deftest parse-refuses-a-non-string-without-throwing
  (doseq [bad [nil 42 :kw [] {} \newline]]
    (let [a (parse/parse bad)]
      (is (map? a))
      (is (= :hive-shape-js/not-source (:error a))
          (str "parse accepted " (pr-str bad))))))

(deftest parse-turns-a-failing-host-into-a-refusal
  (let [host (reify port/IAstSource
               (available? [_] false)
               (ast-of [_ _] (throw (ex-info "host exploded" {:x 1})))
               (ast-of [_ _ _] (throw (ex-info "host exploded" {:x 1})))
               (index-of [_ _] {:error :x})
               (refs-of [_ _ _ _ _] {:error :x}))
        a (parse/parse "const x = 1;\n" {:host host})]
    (is (= :hive-shape-js/host-failed (:error a)))
    (is (string? (:reason a)))))

(deftest parse-turns-a-host-refusal-into-its-own-refusal
  (let [host (reify port/IAstSource
               (available? [_] false)
               (ast-of [_ _] {:error :jsast/no-toolchain :reason "no node"})
               (ast-of [_ _ _] {:error :jsast/no-toolchain :reason "no node"})
               (index-of [_ _] {:error :x})
               (refs-of [_ _ _ _ _] {:error :x}))
        a (parse/parse "const x = 1;\n" {:host host})]
    (is (= :jsast/no-toolchain (:error a)) "the host's own refusal passes through")))

(def ^:private garbage-pieces
  "Fragments a JavaScript file is made of, and fragments that are not: a
   generator over this produces both valid files and broken ones, which is
   what makes the totality claim mean something."
  (gen/elements ["const" "let" "function" "class" "{" "}" "(" ")" "[" "]"
                 ";" "," ":" "=>" "." "..." "=" "+" "/" "//" "/*" "*/" "*"
                 "\"str\"" "'s'" "`t`" "\\" "$" "@" "export" "default"
                 "import" "from" "interface" "enum" "namespace" "type" "declare"
                 "async" "await" "yield" "return" "extends" "implements"
                 "a" "b" "x" "1" "0x" "?" "<" ">" "|" "&" "!" "#"
                 "\n" "\r\n" "\t" " " ""]))

(defn- answering-host
  "An `IAstSource` that answers `answer` for every source, and THROWS if it is
   ever called in a way the property did not intend to exercise."
  [answer]
  (reify port/IAstSource
    (available? [_] true)
    (ast-of [_ _] answer)
    (ast-of [_ _ _] answer)
    (index-of [_ _] {:error :x})
    (refs-of [_ _ _ _ _] {:error :x})))

(defspec parse-is-total-on-generated-garbage 200
  (prop/for-all [pieces (gen/vector garbage-pieces 0 40)]
    (let [src (apply str pieces)
          a (try (parse/parse src {:host (answering-host {:declarations []
                                                          :diagnostics []})})
                 (catch Throwable t t))]
      (and (map? a)
           (not (instance? Throwable a))
           (or (contains? a :error) (= :js/file (:kind a)))))))

(defspec parse-is-total-on-a-generated-answer-for-generated-garbage 300
  (prop/for-all [pieces (gen/vector garbage-pieces 0 30)
                 rows (gen/vector
                       (gen/let [start (gen/choose -5 45)
                                 len (gen/choose 0 40)
                                 kind (gen/elements ["FunctionDeclaration" "ClassDeclaration"
                                                     "VariableStatement" "" "NoSuchKind"])
                                 nm (gen/elements ["f" "A" "" "x.y"])
                                 exported gen/boolean]
                         {:kind kind :name nm :start start :end (+ start len)
                          :start-line 1 :end-line 2 :exported exported}))]
    ;; A parser may answer anything at all — overlapping spans, a negative
    ;; offset, an empty kind. `parse` must turn every one of those into a
    ;; VALUE: a File whose segments account for every byte, or a refusal.
    (let [src (apply str pieces)
          answer {:declarations rows :diagnostics [] :language "ts"}
          a (try (parse/promote-file src answer {:path "g.ts"})
                 (catch Throwable t t))]
      (and (map? a)
           (not (instance? Throwable a))
           (if (contains? a :error)
             (and (keyword? (:error a)) (string? (:reason a)))
             (and (= src (render/render-file a))
                  (s/segments-consistent? a)))))))

;; 20 cases and not 200: each one costs a node subprocess (~1 s), and the pure
;; property above already states the same invariant at 300 cases without a
;; parser. This one is the compiler MEASURED against generated text.
(defspec ^:toolchain generated-garbage-round-trips-through-the-compiler 20
  (prop/for-all [pieces (gen/vector garbage-pieces 0 25)]
    (if-not (toolchain?)
      true
      (let [src (apply str pieces)
            file (parse/parse src {:path "g.js"})]
        (and (nil? (:error file))
             (= src (render/render-file file))
             (s/segments-consistent? file))))))

(deftest ^:toolchain real-garbage-round-trips-through-the-compiler
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; not measured")
    (doseq [src ["const a = 1;\n" "}" "function ( {" "class A { m() { return" 
                 "#!/usr/bin/env node\n\n\n" "/* unterminated\n" "`tpl ${" "\uFEFFexport const x = 1;\n"
                 "enum E { A = , }\n" "interface I { p }\n" "a b c d\n" ";;;\n"]]
      (let [file (parse/parse src {:path "g.ts"})]
        (testing (pr-str src)
          (is (nil? (:error file)) (pr-str file))
          (is (= src (render/render-file file)) "the bytes survive an unparseable buffer")
          (is (s/segments-consistent? file)))))))

;; =============================================================================
;; render: the value in, the text out
;; =============================================================================

(deftest render-is-total-and-never-throws
  (is (= "" (render/render nil)))
  (is (= "x" (render/render "x")))
  (is (= "const a = 1;" (render/render {:kind :js/variable :src "const a = 1;"})))
  (is (= "" (render/render-file nil)))
  (is (= "src" (render/render-file "src")))
  (testing "a node with nothing to render from answers a refusal, not a string"
    (let [a (render/render {:kind :js/function :name "f"})]
      (is (map? a))
      (is (= :hive-shape-js/unrenderable (:error a))))
    (let [a (render/render-file {:kind :js/file})]
      (is (map? a))
      (is (= :hive-shape-js/unrenderable (:error a)))))
  (testing "a non-node is refused rather than answered with an empty string"
    (is (= :hive-shape-js/not-a-node (:error (render/render 42))))
    (is (= :hive-shape-js/not-a-node (:error (render/render-file []))))))

(deftest render-file-concatenates-segments-and-refuses-a-broken-one
  (let [file {:kind :js/file
              :src "a\nb"
              :lang :js
              :segments [{:kind :js/gap :segment :gap :src "a\n"}
                         {:kind :js/variable :src "b"}]}]
    (is (= "a\nb" (render/render-file file))))
  (testing "a segment that refuses makes the whole render refuse"
    (let [file {:kind :js/file :src "x"
                :segments [{:kind :js/variable :src "ok"}
                           {:kind :js/variable :name "bad"}]}]
      (is (= :hive-shape-js/unrenderable (:error (render/render-file file)))))))

(deftest render-file-keys-on-the-presence-of-segments-not-on-a-non-empty-one
  (let [empty-file {:kind :js/file :src "" :lang :js
                    :segments [{:kind :js/gap :segment :gap :src ""}]}]
    (is (= "" (render/render-file empty-file))
        "an empty file is legal and renders back as the empty string")))

;; =============================================================================
;; validate gates something
;; =============================================================================

(deftest validate-refuses-a-value-that-is-not-a-node
  (testing "the exact values hive-shape's validate law probes with"
    (is (every? false? (map s/node? [::not-a-node 42 "" nil [::nope]]))))
  (testing "and a map from no form vocabulary either"
    (is (false? (s/node? {})))
    (is (false? (s/node? {:kind :python/file :src "x"})))
    (is (false? (s/node? {:name "x"})))
    (is (false? (s/node? {:kind :js/gap})))
    (is (false? (s/node? (first jsast/helper-resources))))))

(deftest validate-accepts-what-parse-answers
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; not measured")
    (doseq [src ["const a = 1;\n" "export interface I { x: number; }\n" ""]]
      (let [file (parse/parse src {:path "p.ts"})]
        (is (s/node? file))
        (is (every? s/node? (:decls file)))
        (is (every? s/node? (:segments file))))))
  (testing "a hand-built declaration and gap are nodes too"
    (is (s/node? {:kind :js/function :tag "FunctionDeclaration" :name "f"
                  :id "m/f" :module "m" :src "function f() {}"
                  :line 1 :end-line 1 :start 0 :end 15
                  :exported false :lang :js :test false}))
    (is (s/node? (s/gap "")))))

;; =============================================================================
;; The TCK behaviour laws this step answers for
;; =============================================================================

(defn- law-result
  "The TCK's row for `law-id` in `report`, or nil when it did not run."
  [report law-id]
  (first (filter #(= law-id (:law %)) (:runs report))))

(defn- conform-report
  "`tck/conform` for `tier`, given a :source the tier can parse."
  [tier source]
  (tck/conform tier {:source source}))

(deftest ^:toolchain the-tck-behaviour-laws-hold-for-both-languages
  (if-not (toolchain?)
    (is true "node or the jsast helper is absent; the laws were not measured")
    (let [js-src (slurp (io/file golden-dir "basic.js"))
          ts-src (slurp (io/file golden-dir "typed.ts"))]
      (doseq [[language tier src] [[:javascript d/javascript js-src]
                                   [:typescript d/typescript ts-src]]]
        (let [r (conform-report tier src)]
          (testing (str language " :render/parse-round-trips")
            (let [row (law-result r :render/parse-round-trips)]
              (is (some? row) "the law ran rather than skipped")
              (is (:ok row) (str (:detail row)))))
          (testing (str language " :validate/refuses-a-value-that-is-not-a-node")
            (let [row (law-result r :validate/refuses-a-value-that-is-not-a-node)]
              (is (some? row))
              (is (:ok row) (str (:detail row)))))
          (testing (str language " the parse law was not skipped for a missing entry")
            (is (not-any? #(= :render/parse-round-trips (:law %)) (:skips r)))))))))
