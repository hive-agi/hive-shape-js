;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.boundary.jsast
  "The TypeScript-compiler host: an `IAstSource` backed by a node program,
   `resources/jsast/jsast.mjs`.

   The helper ships as SOURCE plus its `package.json` and `package-lock.json`,
   never as a binary and never as a `node_modules` tree: the compiler is
   pinned by the lockfile and installed by npm. The first call stages the
   three files into `~/.cache/hive-shape-js/<key>`, runs `npm ci --offline`
   and falls back to `npm ci`, and every later call runs
   `node jsast.mjs <verb>`. The key covers the helper's own bytes and the node
   banner, so a changed helper or a moved node stages into a FRESH directory
   rather than being served the previous install.

   Every entry answers a VALUE: a missing node, a failed install, a helper
   that dies and unreadable output are all `{:error ...}` maps."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-js.boundary.node :as node]
            [hive-shape-js.port :as port]
            [hive-shape.lang.toolchain :as toolchain])
  (:import [java.nio.file Files Path Paths]
           [java.nio.file.attribute FileAttribute]))

(def ^:const helper-root "jsast/")

(def ^:const helper-resources
  ["jsast/package.json" "jsast/package-lock.json" "jsast/jsast.mjs"])

(def ^:const helper-script "jsast.mjs")

(defn- cache-dir ^Path []
  (Paths/get (System/getProperty "user.home")
             (into-array String [".cache" "hive-shape-js"])))

(defn helper-texts
  "The `helper-resources` texts, in order, or nil when any is missing from the
   jar. The values that key the staging cache and are written into it."
  []
  (let [ts (mapv #(some-> (io/resource %) slurp) helper-resources)]
    (when (every? some? ts) ts)))

(defn cache-key
  "The staging directory's name: the helper's own bytes AND the node banner
   that will run it. Pure in its arguments, so the keying is testable without
   a cache on disk."
  [texts node-banner]
  (toolchain/helper-key texts node-banner {:length 12}))

(defn- in-dir
  [^Path dir & args]
  (apply sh/sh (concat args [:dir (str dir)])))

(defn- step-error
  "One failed install step as a refusal value, naming its exit and output."
  [k {:keys [exit out err]}]
  {:error k
   :reason (str "exit " exit ": " (str/trim (str (or err "") " " (or out ""))))})

(defn- install!
  "Resolve the pinned compiler inside `dir`: offline first, then online. The
   offline attempt is the one that matters, because a staged tree is a cache
   hit and must not touch the network."
  [^Path dir]
  (let [npm (node/npm)
        off (try (in-dir dir npm "ci" "--offline" "--no-audit" "--no-fund")
                 (catch java.io.IOException e {:exit 1 :err (ex-message e)}))]
    (if (zero? (:exit off))
      nil
      (let [on (try (in-dir dir npm "ci" "--no-audit" "--no-fund")
                    (catch java.io.IOException e {:exit 1 :err (ex-message e)}))]
        (when-not (zero? (:exit on))
          (step-error :jsast/install-failed on))))))

(defn- stage!
  "Write `texts` into `dir` and install the pinned compiler. Answers the
   helper script's path, or an `{:error ...}` map naming the step that
   refused."
  [^Path dir texts]
  (try
    (Files/createDirectories dir (make-array FileAttribute 0))
    (doseq [[r text] (map vector helper-resources texts)]
      (let [f (.toFile (.resolve dir (subs r (count helper-root))))]
        (io/make-parents f)
        (spit f text)))
    (if-let [e (install! dir)]
      e
      (str (.resolve dir helper-script)))
    (catch java.io.IOException e
      {:error :jsast/stage-failed :reason (ex-message e)})))

(defonce ^:private staged
  (atom {}))

(def ^:private stage-lock (Object.))

(defn- installed?
  "True iff the pinned compiler is on disk inside `dir`. `Path.resolve` is
   NOT variadic, so the components are joined into one string: a reflective
   call with three arguments throws on a cold JVM."
  [^Path dir]
  (Files/isReadable (.resolve dir (str "node_modules/typescript/package.json"))))

(defn script
  "The staged helper's path, installing it when absent, or an `{:error ...}`
   map. A successful stage is remembered per node binary for the life of the
   process; a failure is not, so a transient one recovers on the next call."
  []
  (let [bin (node/command)]
    (or (get @staged bin)
        (locking stage-lock
          (or (get @staged bin)
              (cond
                (not (node/available?)) (node/unrunnable)

                :else
                (if-let [texts (helper-texts)]
                  (let [dir (.resolve (cache-dir) (cache-key texts (node/banner)))
                        script-file (.resolve dir helper-script)
                        r (cond
                            (and (Files/isReadable script-file) (installed? dir))
                            (str script-file)

                            (Files/isReadable script-file)
                            (if-let [e (install! dir)]
                              (if (installed? dir) (str script-file) e)
                              (str script-file))

                            :else (stage! dir texts))]
                    (when (string? r) (swap! staged assoc bin r))
                    r)
                  {:error :jsast/no-helper-source
                   :reason "a helper resource is missing from the jar"})))))))

(defn run
  "Run the helper with `args`, feeding `input` on stdin when given, and read
   its answer: the `:ok` payload, or an `{:error ...}` map. Total."
  [args input]
  (let [s (script)]
    (if (map? s)
      s
      (try
        (let [{:keys [exit out err]} (apply sh/sh
                                            (concat [(node/command) s] args
                                                    (when input [:in (str input)])))]
          (cond
            (str/blank? out)
            {:error :jsast/empty-answer
             :reason (str "exit " exit ": " (str/trim (or err "")))}

            :else
            (try
              (let [a (json/read-str out :key-fn keyword)]
                (if-let [e (:error a)]
                  {:error :jsast/helper-refused :reason e}
                  (:ok a)))
              (catch Exception e
                {:error :jsast/unreadable-answer :reason (ex-message e)}))))
        (catch java.io.IOException e
          {:error :jsast/helper-failed :reason (ex-message e)})))))

(defn version
  "The pinned compiler's version, as the helper reports it, or an
   `{:error ...}` map."
  []
  (run ["version"] nil))

(def ^:const probe-source
  "export function probe(x: number): number { return x; }\n")

(defn- parse-opts
  "The JSON the helper takes as its second argument."
  [opts]
  (json/write-str
   (cond-> {}
     (:lang opts) (assoc :lang (name (:lang opts)))
     (:script-kind opts) (assoc :scriptKind (:script-kind opts))
     (:path opts) (assoc :path (str (:path opts))))))

(defrecord JsAstHost []
  port/IAstSource
  (available? [_]
    (let [a (run ["parse" "{\"lang\":\"ts\"}"] probe-source)]
      (boolean (and (map? a) (not (:error a)) (seq (:declarations a))))))

  (ast-of [_ source]
    (run ["parse" "{\"lang\":\"ts\"}"] source))

  (ast-of [_ source opts]
    (run ["parse" (parse-opts opts)] source))

  (index-of [_ root]
    (run ["index" (str root)] nil))

  (refs-of [_ root file name pos]
    (let [{:keys [line col]} pos]
      (run ["refs" (str root) (str file) (str name)
            (str (or line 1) ":" (or col 1))]
           nil))))

(def host
  "The default host. A value, so a caller can substitute another."
  (->JsAstHost))

(def ^:dynamic *host*
  "The host the entry points read at CALL time, so a test rebinds it rather
   than redefining anything."
  host)

(defn parse-of
  "One source through `h` (default `*host*`), or an `{:error ...}` map."
  ([source] (parse-of *host* source nil))
  ([source opts] (parse-of *host* source opts))
  ([h source opts] (if (seq opts)
                     (port/ast-of h source opts)
                     (port/ast-of h source))))

(defn diagnostics?
  "True when the helper's answer carries a syntactic diagnostic."
  [ast]
  (boolean (seq (:diagnostics ast))))
