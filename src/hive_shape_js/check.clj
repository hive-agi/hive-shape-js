;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.check
  "The module gate, in cost order, answering hive-shape's CheckAnswer.

     syntax     every touched file (every source file when none is named)
                through the analyzer host: zero syntactic diagnostics.
     typecheck  `tsc --noEmit -p root` through the PINNED compiler the
                helper already stages, when root has a tsconfig.json. Without
                one there is no project to check and checkJs is off for plain
                JS, so the gate is SKIPPED and says so.
     format     the project's own prettier or biome from
                root/node_modules/.bin, else `deno fmt --check` when deno can
                be found, else SKIPPED as absent. Never a pass when absent.
     test       `npm test`, only under `opts {:tests? true}` and only when
                root has a package.json.

   Running STOPS at the first refusal: a later gate says nothing useful about
   a tree an earlier one refused, and the answer names the gate that did.

   `:runs` holds only the gates that RAN, each with its `:ok`, a `:reason`
   and what it printed. A gate that did not run is in `:skipped` with the
   reason it did not, so a reader can tell a check that passed from one that
   never happened. `:ok` is true iff every gate that ran passed.

   Every effect goes through a seam read at CALL time, so a test binds a stub
   rather than redefining anything:
     `jsast/*host*`  the IAstSource the syntax gate parses with
     `*helper*`      (fn [args input]) -> the helper's payload; runs `check`
     `*runner*`      (fn [argv dir]) -> {:exit :out :err}; every shell gate
     `*tools*`       (fn [root]) -> which tools this root can use"
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.boundary.node :as node]
            [hive-shape-js.port :as port]
            [hive-shape.lang.toolchain :as toolchain]
            [malli.core :as m])
  (:import [java.io File]
           [java.util.concurrent TimeUnit]))

;; =============================================================================
;; Seams
;; =============================================================================

(def ^:const gate-timeout-ms
  "How long one shell gate may run before it is stopped and refused."
  300000)

(def ^:const output-cap
  "How much of a gate's output is carried: the TAIL, where a tool puts its
   verdict."
  4000)

(defn- tail [s]
  (let [s (str/trim (str s))]
    (if (> (count s) output-cap) (subs s (- (count s) output-cap)) s)))

(defn run-process
  "The default runner: `argv` in `dir`, output captured through a temp file
   so a chatty tool cannot deadlock a pipe, stopped after
   `gate-timeout-ms`. Never throws: a tool that cannot start answers exit -1
   with the reason."
  [argv dir]
  (let [out (File/createTempFile "hive-shape-js-gate" ".log")]
    (try
      (let [p (-> (ProcessBuilder. ^java.util.List (mapv str argv))
                  (.directory (io/file (str dir)))
                  (.redirectErrorStream true)
                  (.redirectOutput out)
                  (.start))]
        (if (.waitFor p gate-timeout-ms TimeUnit/MILLISECONDS)
          {:exit (.exitValue p) :out (slurp out) :err ""}
          (do (.destroyForcibly p)
              {:exit -1 :out (slurp out)
               :err (str (first argv) " did not finish in " gate-timeout-ms " ms and was stopped")})))
      (catch java.io.IOException e
        {:exit -1 :out "" :err (str (first argv) " could not be started: " (ex-message e))})
      (finally (.delete out)))))

(def ^:dynamic *runner*
  "(fn [argv dir]) -> {:exit :out :err}. Every shell gate runs through it."
  run-process)

(def ^:dynamic *helper*
  "(fn [args input]) -> the jsast helper's payload or an `{:error ...}` map."
  jsast/run)

(defn- local-bin
  "root/node_modules/.bin/<tool> when it is an executable file, else nil."
  [root tool]
  (let [f (io/file (str root) "node_modules" ".bin" tool)]
    (when (and (.isFile f) (.canExecute f)) (.getAbsolutePath f))))

(defn- deno
  "deno as hive-shape's toolchain ladder resolves it, when it is runnable."
  []
  (let [r (toolchain/resolve-binary :deno {:env "HIVE_SHAPE_DENO" :default "deno"})]
    (when (:executable? r) (:binary r))))

(toolchain/register-deriver!
 :deno
 (fn [] (toolchain/first-executable
         [(str (System/getProperty "user.home") "/.deno/bin/deno")
          "/home/linuxbrew/.linuxbrew/bin/deno" "/opt/homebrew/bin/deno"
          "/usr/local/bin/deno" "/usr/bin/deno"])))

(defn probe-tools
  "What `root` can be gated with, read from disk: the project's own
   prettier and biome, deno, npm, and whether a tsconfig.json, a
   package.json and a deno.json(c) exist."
  [root]
  {:tsconfig?     (.isFile (io/file (str root) "tsconfig.json"))
   :package-json? (.isFile (io/file (str root) "package.json"))
   :deno-config?  (boolean (some #(.isFile (io/file (str root) %)) ["deno.json" "deno.jsonc"]))
   :prettier      (local-bin root "prettier")
   :biome         (local-bin root "biome")
   :deno          (deno)
   :npm           (node/npm)})

(def ^:dynamic *tools*
  "(fn [root]) -> the `probe-tools` map."
  probe-tools)

;; =============================================================================
;; Pure: which files, which stages
;; =============================================================================

(def source-extensions #{"js" "mjs" "cjs" "jsx" "ts" "mts" "cts" "tsx"})

(def skip-dirs #{"node_modules" "dist" "build" "coverage"})

(defn- extension [path]
  (let [n (str path) i (.lastIndexOf n ".")]
    (when (pos? i) (str/lower-case (subs n (inc i))))))

(defn source? [path] (contains? source-extensions (extension path)))

(defn module-files
  "Every js/ts source under `root`, relative and sorted, skipping
   node_modules, build output and dot directories."
  [root]
  (let [base (.toPath (io/file (str root)))]
    (letfn [(walk [^File d]
              (mapcat (fn [^File f]
                        (cond
                          (.isDirectory f) (when-not (or (skip-dirs (.getName f))
                                                         (str/starts-with? (.getName f) "."))
                                             (walk f))
                          (source? (.getName f)) [(str (.relativize base (.toPath f)))]
                          :else nil))
                      (sort-by #(.getName ^File %) (.listFiles d))))]
      (vec (sort (walk (io/file (str root))))))))

(defn formatter-plan
  "The format gate this root gets, or a skip naming why. Pure over `tools`.

   The project's OWN formatter wins, because its configuration is the one the
   code is held to. deno fmt gates only a root that declares itself a deno
   project (deno.json or deno.jsonc): on any other root deno's style is not
   the project's, and a prettier-formatted tree whose node_modules is not
   installed would be refused for a style nobody chose. Nothing is a SKIP,
   never a pass."
  [{:keys [prettier biome deno deno-config?]}]
  (cond
    prettier {:gate "prettier --check ." :argv [prettier "--check" "."]
              :reason "the project's own prettier, from node_modules/.bin"}
    biome    {:gate "biome format ." :argv [biome "format" "."]
              :reason "the project's own biome, from node_modules/.bin"}
    (and deno deno-config?)
    {:gate "deno fmt --check" :argv [deno "fmt" "--check"]
     :reason "a deno project (deno.json): deno fmt is its own formatter"}
    deno     {:skip "format"
              :reason "absent: no prettier or biome in node_modules/.bin, and deno fmt is not this project's formatter (no deno.json); formatting was NOT checked"}
    :else    {:skip "format"
              :reason "absent: no prettier or biome in node_modules/.bin and no deno; formatting was NOT checked"}))

(defn test-plan
  "The test gate, or a skip naming why. Pure."
  [{:keys [package-json? npm]} opts]
  (cond
    (:skip-tests? opts) {:skip "test" :reason "opts :skip-tests?"}
    (not (:tests? opts)) {:skip "test" :reason "npm test runs only under opts {:tests? true}"}
    (not package-json?) {:skip "test" :reason "no package.json under root"}
    :else {:gate "npm test" :argv [npm "test"] :reason "opts {:tests? true}"}))

;; =============================================================================
;; The gates
;; =============================================================================

(defn- shell-gate
  "Run one planned shell gate, as a CheckAnswer run."
  [root {:keys [gate argv reason]}]
  (let [{:keys [exit out err]} (*runner* argv root)]
    (cond-> {:gate gate :ok (= 0 exit) :reason reason}
      (not= 0 exit) (assoc :output (tail (str err (when (seq err) "\n") out))))))

(defn- syntax-gate
  "Every file in `rels` through the analyzer host. A file the host could not
   read, or one with a syntactic diagnostic, refuses the gate by name."
  [root rels]
  (let [host jsast/*host*
        problems (into []
                       (mapcat
                        (fn [rel]
                          (let [f (io/file (str root) rel)]
                            (if-not (.isFile f)
                              [(str rel ": no such file under root")]
                              (let [a (port/ast-of host (slurp f) {:path rel})]
                                (cond
                                  (:error a) [(str rel ": " (:error a) " " (:reason a))]
                                  :else (for [d (:diagnostics a)]
                                          (str rel ":" (:line d) ":" (:col d) " " (:message d)))))))))
                       rels)]
    (cond-> {:gate "syntax" :ok (empty? problems)
             :reason (str (count rels) " file(s) through the TypeScript parser")}
      (seq problems) (assoc :output (tail (str/join "\n" problems))))))

(defn- typecheck-gate
  "`tsc --noEmit -p root` through the pinned compiler, or a skip."
  [root]
  (let [a (*helper* ["check" (str root)] nil)]
    (cond
      (:error a) {:gate "tsc --noEmit -p ." :ok false
                  :reason "the pinned compiler could not run"
                  :output (tail (str (:error a) " " (:reason a)))}
      (:skipped a) {:skip "typecheck" :reason (:reason a)}
      :else (let [ds (:diagnostics a)]
              (cond-> {:gate "tsc --noEmit -p ." :ok (empty? ds)
                       :reason (str "the pinned compiler over " (:files a) " file(s) of "
                                    (:config a))}
                (seq ds) (assoc :output
                                (tail (str/join "\n"
                                                (for [{:keys [file line col code message]} ds]
                                                  (str (or file "<config>")
                                                       (when line (str ":" line ":" col))
                                                       " TS" code " " message))))))))))

(defn check-module
  "Run the gates over the module at `root` after `files` changed, in cost
   order, and name the gate that refused. Answers hive-shape's CheckAnswer
   plus `:skipped`, or `{:error :reason :invalid-root}` for a root that is not
   a directory.

   `files` narrows the SYNTAX gate to the touched files (relative to root);
   empty means every source file. The type, format and test gates are
   whole-module, because narrowing them would report a narrower check than
   the one that ran."
  [root files opts]
  (let [dir (str root)]
    (if-not (.isDirectory (io/file dir))
      {:error (str dir " is not a directory") :reason :invalid-root}
      (let [tools (*tools* dir)
            rels (let [named (filterv source? (map str files))]
                   (if (seq named) named (module-files dir)))
            stages [#(syntax-gate dir rels)
                    #(typecheck-gate dir)
                    #(let [p (formatter-plan tools)] (if (:skip p) p (shell-gate dir p)))
                    #(let [p (test-plan tools opts)] (if (:skip p) p (shell-gate dir p)))]
            stage-names ["syntax" "typecheck" "format" "test"]]
        (loop [i 0 runs [] skipped []]
          (if (= i (count stages))
            {:ok (every? :ok runs) :runs runs :skipped skipped}
            (let [r ((nth stages i))]
              (cond
                (:skip r) (recur (inc i) runs (conj skipped {:gate (:skip r) :reason (:reason r)}))
                (:ok r) (recur (inc i) (conj runs r) skipped)
                :else {:ok false :runs (conj runs r) :failed (:gate r)
                       :skipped (into skipped
                                      (map (fn [n] {:gate n :reason (str "not run: " (:gate r) " refused first")}))
                                      (subvec stage-names (inc i)))}))))))))

(m/=> module-files [:=> [:cat :any] [:vector :string]])
(m/=> formatter-plan [:=> [:cat :map] :map])
(m/=> test-plan [:=> [:cat :map [:maybe :map]] :map])
(m/=> check-module [:=> [:cat :any [:maybe [:sequential :any]] [:maybe :map]] :map])
