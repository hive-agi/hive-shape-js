;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns carto-probe
  "Does hive-carto actually gain a JavaScript and TypeScript write path when
   this addon mounts?

   A DEV probe, not a test: it needs hive-carto on the classpath, and this
   library must never depend on hive-carto (the dependency runs the other
   way). Run it in a throwaway JVM with an -Sdeps override, never written
   into a file:

     clojure -Sdeps '{:paths [\"dev\"] :deps {io.github.hive-agi/hive-carto {:local/root \"/abs/hive-carto\"}
                                            io.github.hive-agi/hive-shape {:local/root \"/abs/hive-shape\"}}}' \\
             -M -m carto-probe

   It opens no port. Every edit lands in a COPY of test/golden/tsmod in a
   temp directory; the golden tree is never written.

   What it answers is the one claim that cannot be checked from inside this
   repo: that carto's tier chain, which asks hive-shape's registry FIRST,
   picks this library's descriptors up once the addon initializes, and that
   carto's own read-form, write-form and insert-form handlers drive a .ts
   file through them without a single edit to hive-carto."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-addon.protocol :as proto]
            [hive-carto.cartography.handlers.foreign-ops :as fops]
            [hive-carto.cartography.lang.ports :as ports]
            [hive-carto.cartography.lang.tier :as tier]
            [hive-shape-js.js-init :as js-init]))

(defn- copy-tree!
  "Copy directory `from` under a fresh temp dir; answers the copy's path."
  [from]
  (let [dst (.toFile (java.nio.file.Files/createTempDirectory
                      "hive-shape-js-probe" (make-array java.nio.file.attribute.FileAttribute 0)))
        src (io/file from)
        base (.toPath src)]
    (doseq [f (file-seq src) :when (.isFile ^java.io.File f)]
      (let [rel (str (.relativize base (.toPath ^java.io.File f)))
            out (io/file dst rel)]
        (io/make-parents out)
        (io/copy f out)))
    (.getAbsolutePath dst)))

(defn- payload
  "The map a carto handler answered, decoded from its MCP text envelope."
  [result]
  (if-let [text (:text result)]
    (json/read-str text :key-fn keyword)
    {:raw result}))

(defn- show [label m ks]
  (println (str "  " label ":") (pr-str (select-keys m ks))))

(defn run
  []
  (let [root (copy-tree! "test/golden/tsmod")
        math (str root "/src/util/math.ts")
        shape (str root "/src/shapes/shape.ts")]
    (println "probe module copy:" root)
    (println)
    (println "=== BEFORE the addon initializes ===")
    (println "  carto sees a tier for main.ts:" (some? (tier/tier-for-path math)))

    (let [addon (js-init/addon-ctor {})
          init (proto/initialize! addon {})]
      (println "=== AFTER (initialize! (js-init/addon-ctor {})) ===")
      (println "  initialize!:" (pr-str (select-keys init [:success? :errors])))
      (println "  health:     " (pr-str (proto/health addon)))

      (let [t (tier/tier-for-path math)]
        (println "  tier resolved for .ts:" (some? t) (ports/language t))
        (println "  tier resolved for .mjs:" (some-> (tier/tier-for-path "/tmp/x.mjs") ports/language))
        (println "  a .clj is untouched:  " (nil? (tier/tier-for-path "/tmp/x.clj")))
        (println)

        ;; The handlers resolve a bare name through the tier's own parse of
        ;; :file; *locate* is bound to nil so no carto index is consulted, and
        ;; :reindex? false keeps the polyglot leg (hive-mcp's) out of a
        ;; throwaway JVM.
        (binding [fops/*locate* (constantly nil)]
          (println "=== carto read-form / write-form / insert-form on a .ts file ===")
          (let [r (payload (fops/read-form {:qn "scale" :file math :scope root}))]
            (show "read-form scale" r [:mode :language :line :end-line :extent-source])
            (println "  content:\n" (:content r)))

          (let [r (payload (fops/write-form
                            {:qn "scale" :file math :scope root :reindex? false :check? false
                             :new-body (str "/** Multiply `x` by `k`, rounded. */\n"
                                            "export default function scale(x: number, k: number): number {\n"
                                            "  return Math.round(x * k);\n}")}))]
            (show "write-form scale" r [:ok :mode :language :replaced-lines :verified? :error]))
          (println "  file now holds Math.round:" (str/includes? (slurp math) "Math.round(x * k)"))

          (let [r (payload (fops/insert-form
                            {:after "scale" :file math :scope root :reindex? false :check? false
                             :new-body "export function twice(x: number): number {\n  return scale(x, 2);\n}"}))]
            (show "insert-form after scale" r [:ok :mode :language :verified? :error]))
          (println "  file now declares twice:" (str/includes? (slurp math) "export function twice"))

          ;; STATED LIMIT, carto side: a positional address is proven by
          ;; parsing the extent's text ALONE (foreign-form/declaration-start),
          ;; and a class member's text is not a statement on its own, so a
          ;; member is refused here. hive-shape-js itself edits members (the
          ;; edit tests and the tck run them); carto's bare-name route only
          ;; sees the top-level declarations `:parse` answers.
          (let [r (payload (fops/write-form
                            {:target-line 13 :file shape :scope root :reindex? false :check? false
                             :new-body "describe(): string {\n  return this.name;\n}"}))]
            (show "STATED LIMIT write-form Base.describe (a member, by :target-line 13)" r [:ok :language :replaced-lines :verified? :error]))
          (println "  member re-indented into the class body:"
                   (str/includes? (slurp shape) "\n  describe(): string {\n    return this.name;\n  }\n}"))

          (let [r (payload (fops/write-form
                            {:qn "scale" :file math :scope root :reindex? false :check? false
                             :new-body "export default function scale(x: number {"}))]
            (show "write-form with broken TS is refused" r [:ok :error :reason]))
          (println)
          (println "  final math.ts:\n" (slurp math)))

        (println "=== index and refs through carto's ports ===")
        (let [a (ports/index-module t root {})]
          (println "  index -> language:" (:language a) "stats:" (pr-str (:stats a)))
          (println "  index sees twice:" (boolean (some #(= "src.util.math/twice" (:id %)) (:nodes a)))))
        (let [a (ports/refs-of t root "src.shapes.shape/Base" {})]
          (println "  refs Base -> sites:" (count (:sites a))
                   "defs:" (count (filter #(= :def (:kind %)) (:sites a)))))
        (let [a (ports/refs-of t root "src.util.math/scale" {})]
          (println "  refs scale -> sites:" (count (:sites a))
                   (pr-str (mapv (juxt :file :line :kind) (:sites a))))))

      (proto/shutdown! addon)
      (println)
      (println "=== AFTER shutdown! ===")
      (println "  carto sees a tier for .ts:" (some? (tier/tier-for-path math))))))

(defn -main [& _]
  (run)
  (shutdown-agents)
  (System/exit 0))
