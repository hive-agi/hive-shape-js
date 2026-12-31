(ns hive-shape-js.addon-test
  "The IAddon mounts BOTH tiers into hive-shape's registry and takes back
   only what it put there; the descriptors conform to hive-shape's LangTier
   and answer the TCK's descriptor rung; the analyzer helper parses a
   TypeScript and a JavaScript probe.

   Tests marked `^:toolchain` need node. Without it they report as
   passing-unmeasured and say so: a missing toolchain is not a failing tier."
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as proto]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.boundary.node :as node]
            [hive-shape-js.descriptor :as d]
            [hive-shape-js.js-init :as init]
            [hive-shape-js.parse :as parse]
            [hive-shape-js.port :as port]
            [hive-shape.lang.registry :as tiers]
            [hive-shape.lang.tck :as tck]))

(def ^:private langs [:javascript :typescript])

(defn- snapshot
  "What the registry holds for this library's two languages, so a test can
   put it back and leave the registry exactly as it found it."
  []
  (into {} (map (juxt identity tiers/tier)) langs))

(defmacro ^:private with-clean-registry
  "Run `body` with this library's two languages unregistered, restore what
   was there before on the way out."
  [& body]
  `(let [before# (snapshot)]
     (try
       (doseq [l# ~langs] (tiers/unregister! l#))
       ~@body
       (finally
         (doseq [l# ~langs] (tiers/unregister! l#))
         (doseq [[l# t#] before#] (when t# (tiers/register! t# {:replace? true})))))))

;; =============================================================================
;; The descriptors
;; =============================================================================

(deftest both-descriptors-conform-to-hive-shapes-schema
  (doseq [[language tier] d/descriptors]
    (testing (str language)
      (is (d/valid-descriptor? tier) (pr-str (hive-shape.lang.schema/explain-tier tier)))
      (is (= language (:language tier)))
      (is (= 17 (count (d/entry-symbols tier)))
          "every entry point hive-shape publishes is named, the two evidence entries included")
      (is (nil? (:formatter tier))
          "JavaScript has no canonical formatter: the oracle is the parser"))))

(deftest each-tier-claims-its-own-extensions
  (is (= #{"js" "mjs" "cjs" "jsx"} (:extensions d/javascript)))
  (is (= #{"ts" "mts" "cts" "tsx"} (:extensions d/typescript)))
  (is (empty? (set/intersection (:extensions d/javascript)
                                 (:extensions d/typescript)))
      "no extension may be contested by the two tiers of one library")
  (is (= "//" (get-in d/javascript [:comment :line])))
  (is (= ["/*" "*/"] (get-in d/javascript [:comment :block]))))

(deftest both-tiers-share-one-set-of-entry-namespaces
  (is (= (set (map namespace (d/entry-symbols d/javascript)))
         (set (map namespace (d/entry-symbols d/typescript))))
      "the script kind is data, never a second code path")
  (is (= (dissoc d/javascript :language :extensions :index)
         (dissoc d/typescript :language :extensions :index))
      "every entry but :index is the same symbol in both tiers")
  (is (= ['hive-shape-js.index/index-javascript 'hive-shape-js.index/index-typescript]
         [(:index d/javascript) (:index d/typescript)])
      ":index differs only because its answer states the tier's language"))

(deftest both-descriptors-pass-the-tck-descriptor-rung
  (doseq [[language tier] d/descriptors]
    (let [r (tck/conform tier)]
      (testing (str language)
        (is (zero? (get-in r [:rungs :rung/descriptor :failed]))
            (str/join "\n" (tck/explain r)))
        (is (pos? (get-in r [:rungs :rung/descriptor :ran])))
        (is (= 6 (get-in r [:rungs :rung/descriptor :passed]))
            "all six descriptor laws ran and passed: conformance, foreign language, bare extensions, no vars, every entry resolves, arities match")))))

;; =============================================================================
;; The addon
;; =============================================================================

(deftest the-addon-satisfies-iaddon
  (let [a (init/addon-ctor nil)]
    (is (proto/addon? a))
    (is (= "hive.shape.js" (proto/addon-id a)))
    (is (= :native (proto/addon-type a)))
    (is (= #{:shape/lang-tier :health-reporting} (proto/capabilities a)))
    (is (empty? (proto/tools a)))
    (is (= #{} (proto/excluded-tools a)))
    (is (= {} (proto/schema-extensions a)))
    (is (= {} (proto/hooks a)))))

(deftest the-manifest-names-this-library
  (let [m (edn/read-string (slurp (io/resource "META-INF/hive-addons/hive-shape-js.edn")))
        ns-sym (symbol (:addon/init-ns m))
        ctor (resolve (symbol (str (:addon/init-ns m) "/" (:addon/init-fn m))))]
    (is (= "hive.shape.js" (:addon/id m)))
    (is (= :addon (:addon/kind m)))
    (is (= :native (:addon/type m)))
    (is (= "hive-shape-js.js-init" (str ns-sym)))
    (is (= "addon-ctor" (:addon/init-fn m)))
    (is (= #{"hive.shape"} (:addon/dependencies m)))
    (is (= #{:shape/lang-tiers} (:addon/requires-capabilities m)))
    (is (= #{:shape/lang-tier :health-reporting} (:addon/capabilities m)))
    (is (= :experimental (:addon/maturity m)))
    (is (= :foss (:addon/trust-class m)))
    (is (fn? @ctor) "the manifest's init-fn resolves to a constructor")))

(deftest initialize-registers-both-tiers-and-shutdown-retracts-them
  (with-clean-registry
    (let [a (init/addon-ctor nil)]
      (is (= :down (:status (proto/health a))) "down before initialize")
      (is (:success? (proto/initialize! a {})))
      (is (= d/javascript (tiers/tier :javascript)))
      (is (= d/typescript (tiers/tier :typescript)))
      (is (:already-initialized? (proto/initialize! a {})) "idempotent")
      (proto/shutdown! a)
      (is (nil? (tiers/tier :javascript)))
      (is (nil? (tiers/tier :typescript)))
      (is (:success? (proto/initialize! a {})) "re-initializable after a shutdown")
      (proto/shutdown! a))))

(deftest initialize-then-shutdown-leaves-the-registry-as-before
  (let [before (tiers/tiers)]
    (with-clean-registry
      (let [a (init/addon-ctor nil)]
        (proto/initialize! a {})
        (proto/shutdown! a)
        (is (= before (tiers/tiers))
            "the registry is byte-for-byte what it was before the addon was mounted")))))

(deftest shutdown-leaves-a-tier-somebody-else-installed
  (with-clean-registry
    (let [a (init/addon-ctor nil)
          other (assoc d/javascript :extensions #{"js" "jsx" "es6"})]
      (proto/initialize! a {})
      (tiers/register! other {:replace? true})
      (proto/shutdown! a)
      (is (= other (tiers/tier :javascript)) "not ours to remove")
      (is (nil? (tiers/tier :typescript))
          "the tier that WAS ours is still retracted"))))

(deftest health-names-the-helper-probe
  (with-clean-registry
    (let [a (init/addon-ctor nil)]
      (proto/initialize! a {})
      (let [h (proto/health a)]
        (is (#{:ok :degraded} (:status h)))
        (is (= langs (:languages (:details h))))
        (is (boolean? (:available? (:details h)))
            "the health report says whether the analyzer helper answered")
        (when-not (:available? (:details h))
          (is (string? (:reason (:details h)))
              "an unavailable helper names why, rather than reporting nothing")))
      (proto/shutdown! a))))

;; =============================================================================
;; The port and the boundary
;; =============================================================================

(deftest the-default-host-is-an-iast-source
  (is (satisfies? port/IAstSource jsast/host))
  (is (satisfies? port/IAstSource jsast/*host*)))

(deftest a-recording-stub-host-stands-in-through-the-dynamic-var
  (let [calls (atom [])
        stub (reify port/IAstSource
               (available? [_] true)
               (ast-of [_ source] (swap! calls conj [:ast-of source])
                 {:declarations [] :diagnostics [] :language "ts"})
               (ast-of [_ source opts] (swap! calls conj [:ast-of-opts source opts])
                 {:declarations [] :diagnostics [] :language "ts"})
               (index-of [_ root] (swap! calls conj [:index root]) {:files [] :errors []})
               (refs-of [_ root file name pos] (swap! calls conj [:refs root file name pos])
                 {:name name :sites [] :errors []}))]
    (binding [jsast/*host* stub]
      (is (port/available? jsast/*host*))
      (is (= {:declarations [] :diagnostics [] :language "ts"}
             (jsast/parse-of "const x = 1;\n")))
      (is (= [[:ast-of "const x = 1;\n"]] @calls)))))

(deftest cache-key-depends-on-the-helper-bytes-and-the-node-banner
  (let [t ["a" "b" "c"]]
    (is (= (jsast/cache-key t "v22.22.1") (jsast/cache-key (vec t) "v22.22.1"))
        "pure in its arguments")
    (is (not= (jsast/cache-key t "v22.22.1") (jsast/cache-key t "v23.0.0"))
        "a moved node stages a fresh tree")
    (is (not= (jsast/cache-key t "v22.22.1") (jsast/cache-key ["a" "b" "d"] "v22.22.1"))
        "a changed helper stages a fresh tree")
    (is (re-matches #"[0-9a-f]{24}" (jsast/cache-key t "v22.22.1"))
        "twelve BYTES of the SHA-256, which is twenty-four hex characters")))

(deftest the-helper-resources-are-on-the-classpath
  (is (= 3 (count jsast/helper-resources)))
  (let [texts (jsast/helper-texts)]
    (is (some? texts) "every helper resource ships in the jar")
    (let [[pkg lock mjs] texts
          pinned (get-in (json/read-str pkg :key-fn keyword) [:dependencies :typescript])]
      (is (= "5.9.3" pinned)
          "package.json pins an exact typescript 5.x version, not a range")
      (is (not-any? #(str/includes? pinned %) ["^" "~" "*" ">" "<" "x" "||"])
          (str "an exact pin carries no range operator: " (pr-str pinned)))
      (is (str/includes? lock (str "\"version\": \"" pinned "\""))
          "the committed lockfile pins the same compiler")
      (is (str/includes? lock "node_modules/typescript")
          "the lockfile resolves the compiler the helper requires")
      (is (str/includes? lock "integrity")
          "the lockfile carries an integrity hash, so an offline install is verifiable")
      (is (str/includes? mjs "createRequire")
          "the helper loads the compiler from the staged node_modules"))))

;; =============================================================================
;; The analyzer, measured
;; =============================================================================

(deftest ^:toolchain node-is-found-or-the-probe-says-why
  (if-not (node/available?)
    (do (is (string? (:reason (node/unrunnable))))
        (is (some? (:error (node/unrunnable)))))
    (do (is (string? (node/banner)))
        (is (string? (node/command))))))

(deftest ^:toolchain the-helper-reports-the-pinned-compiler-version
  (if-not (parse/available?)
    (is true "node or the jsast helper is absent; not measured")
    (let [v (jsast/version)]
      (is (nil? (:error v)) (pr-str v))
      (is (= "5.9.3" (:typescript v)) "the exact version package.json pins"))))

(deftest ^:toolchain the-helper-parses-a-typescript-probe
  (if-not (parse/available?)
    (is true "node or the jsast helper is absent; not measured")
    (let [src (str "export interface Store {\n  save(id: string): void;\n}\n\n"
                   "export function add(a: number, b: number): number {\n"
                   "  return a + b;\n}\n")
          ast (port/ast-of jsast/host src {:lang :ts})]
      (is (nil? (:error ast)) (pr-str ast))
      (is (empty? (:diagnostics ast)) (pr-str (:diagnostics ast)))
      (is (= "ts" (:language ast)))
      (let [by-name (into {} (map (juxt :name identity)) (:declarations ast))]
        (is (= ["Store" "add"] (mapv :name (:declarations ast))))
        (is (= "InterfaceDeclaration" (:kind (by-name "Store"))))
        (is (= 1 (:start-line (by-name "Store"))))
        (is (= 3 (:end-line (by-name "Store"))))
        (is (true? (:exported (by-name "Store"))))
        (is (= ["save"] (mapv :name (:members (by-name "Store")))))
        (is (= "FunctionDeclaration" (:kind (by-name "add"))))
        (is (= 5 (:start-line (by-name "add"))))
        (is (= 7 (:end-line (by-name "add"))))
        (is (= 17 (get-in (by-name "add") [:name-pos :col]))
            "name-pos is the compiler's own 1-based column of the name")))))

(deftest ^:toolchain the-helper-parses-a-javascript-probe
  (if-not (parse/available?)
    (is true "node or the jsast helper is absent; not measured")
    (let [src (str "const VERSION = 1;\n\n"
                   "function greet(name) {\n  return 'hi ' + name;\n}\n\n"
                   "class Greeter {\n  hello() { return greet('x'); }\n}\n")
          ast (port/ast-of jsast/host src {:lang :js})]
      (is (nil? (:error ast)) (pr-str ast))
      (is (empty? (:diagnostics ast)))
      (is (= "js" (:language ast)))
      (let [by-name (into {} (map (juxt :name identity)) (:declarations ast))]
        (is (= ["VERSION" "greet" "Greeter"] (mapv :name (:declarations ast)))
            "a top-level const is a declaration whose name is its binding")
        (is (= "VariableStatement" (:kind (by-name "VERSION"))))
        (is (= 1 (:start-line (by-name "VERSION"))))
        (is (= "FunctionDeclaration" (:kind (by-name "greet"))))
        (is (= 3 (:start-line (by-name "greet"))))
        (is (= 5 (:end-line (by-name "greet"))))
        (is (false? (:exported (by-name "greet"))) "a bare function is not exported")
        (is (= "ClassDeclaration" (:kind (by-name "Greeter"))))
        (is (= ["hello"] (mapv :name (:members (by-name "Greeter")))))))))

(deftest ^:toolchain the-helper-reports-a-syntax-error-as-a-value
  (if-not (parse/available?)
    (is true "node or the jsast helper is absent; not measured")
    (let [ast (port/ast-of jsast/host "function f( { return 1;\n" {:lang :js})]
      (is (nil? (:error ast)) "a broken source is a parse answer, not a refusal")
      (is (seq (:diagnostics ast)) "the compiler's diagnostics are carried")
      (is (every? #(and (string? (:message %)) (pos-int? (:line %)) (pos-int? (:col %)))
                  (:diagnostics ast))))))

(deftest ^:toolchain the-helper-refuses-an-unknown-verb-as-a-value
  (if-not (node/available?)
    (is true "node absent; not measured")
    (let [a (jsast/run ["nonsense"] nil)]
      (is (map? a))
      (is (some? (:error a)) "an unknown verb answers an :error map rather than throwing"))))
