;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.boundary.node
  "Where the `node` executable is. The ONLY namespace that knows.

   Resolved through hive-shape's toolchain ladder: a bound `*command*`, then
   config.edn `[:formatters :node :binary]`, then `HIVE_SHAPE_NODE`, then the
   deriver below, then PATH. One executable serves both the jsast helper and
   the project's own `tsc`, because the pinned compiler is the same package."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [hive-shape.lang.toolchain :as toolchain]))

(def ^:const env-var "HIVE_SHAPE_NODE")

(def ^:const tool :node)

(def ^:dynamic *command*
  "An explicit node path, outranking config.edn, the env var and PATH."
  nil)

(defn- candidates
  "Where an install puts `node` when it is not on PATH: a version manager's
   default, a brew cellar, a distribution package."
  []
  (let [home (System/getProperty "user.home")
        bin (fn [k dir] (some-> (System/getenv k) (str dir)))]
    [(bin "NVM_BIN" "/node")
     (bin "VOLTA_HOME" "/bin/node")
     (bin "FNM_DIR" "/aliases/default/bin/node")
     (str home "/.volta/bin/node")
     (str home "/.fnm/aliases/default/bin/node")
     (str home "/.local/share/fnm/aliases/default/bin/node")
     (str home "/.local/bin/node")
     "/opt/homebrew/bin/node"
     "/home/linuxbrew/.linuxbrew/bin/node"
     "/usr/local/bin/node"
     "/usr/bin/node"]))

(defn derive-node
  "Find node without being told. nil when it is genuinely absent."
  []
  (toolchain/first-executable (candidates)))

(toolchain/register-deriver! tool derive-node)

(defn resolution
  "Which rung decided, and what it chose: `{:binary :source :executable?}`."
  []
  (if-let [c (not-empty (str *command*))]
    {:binary c :source :bound :executable? (toolchain/executable? c)}
    (toolchain/resolve-binary tool {:env env-var :default "node"})))

(defn command
  "The node executable to run."
  []
  (:binary (resolution)))

(defn persist!
  "Record a DERIVED node path in config.edn, so the next process is told
   rather than searching."
  []
  (toolchain/persist! tool {:env env-var :default "node"}))

(defn available?
  "True iff node can run right now. Never throws.

   A JVM that cannot spawn processes answers false here rather than throwing,
   because availability is a probe and the caller has a refusal path for it."
  []
  (try (zero? (:exit (sh/sh (command) "--version")))
       (catch java.io.IOException _e false)
       (catch Exception _e false)))

(defn banner
  "node's version banner, or nil. Part of the helper's staging key: a helper
   staged under one node is a different tree from one staged under another."
  []
  (toolchain/version-of (command) "--version"))

(defn unrunnable
  "Why node could not be started, as a value: `{:error :node/no-toolchain
   :reason ... :resolution ...}`."
  []
  (toolchain/unrunnable tool (resolution)))

(defn npm
  "The npm beside node when one is installed there, else the bare command."
  []
  (let [f (io/file (command))
        parent (.getParentFile f)]
    (if-let [sib (when parent (io/file parent "npm"))]
      (if (.isFile sib) (str sib) "npm")
      "npm")))
