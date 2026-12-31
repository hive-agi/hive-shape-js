;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.index
  "A whole JavaScript / TypeScript module's declarations and its graph, as
   hive-shape's IndexAnswer.

   ONE helper process reads every js/ts source under the root (skipping
   node_modules, dist, build, coverage and dot directories) and answers, per
   file, the declarations, the module specifiers it names RESOLVED through
   the compiler's own module resolution (relative paths, index files,
   tsconfig `paths` and `baseUrl` when a tsconfig.json exists), and every
   extends / implements clause resolved through the type checker.

   Ids are the ones `parse` mints for the same file (the helper's rows go
   through `parse/promote-file`), so an id read here addresses the same
   declaration an edit does. Each file also contributes one node for itself,
   id `<module>/*module*` (no JS identifier holds `*`, so it cannot collide
   with a declaration), which is what `:imports` edges run between.

   Edges:
     :imports         file node -> file node it imports (or the bare specifier
                      when it leaves the root: a package, a node builtin)
     :inherits        class / interface -> what it extends or implements
     :defines-method  class / interface / object container -> its method,
                      accessor or constructor

   Import and export DECLARATIONS are not nodes: they are statements about
   other nodes, and they are reported as `:imports` edges instead.

   Answers `IndexAnswer | {:error :reason}` and never throws: a file that
   cannot be read costs its own nodes and is named in `:errors`."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.calc.ids :as ids]
            [hive-shape-js.parse :as parse]
            [hive-shape-js.port :as port]))

(def ^:const file-node-name
  "The name of a file's own node. Not a JS identifier, so never a decl's."
  "*module*")

(def ^:private statement-tags
  "Declarations that are statements ABOUT other modules, reported as edges."
  #{"ImportDeclaration" "ExportDeclaration"})

(def ^:private method-tags
  "Member tags that define a method of their container."
  #{"MethodDeclaration" "MethodSignature" "GetAccessor" "SetAccessor"
    "Constructor"})

(def ^:private ts-extensions #{"ts" "mts" "cts" "tsx"})

(defn test-file?
  "True for a test source: `*.test.*`, `*.spec.*` or anything under a
   `__tests__` / `test` / `tests` directory."
  [rel]
  (let [s (str rel)]
    (boolean (or (re-find #"\.(test|spec)\.[A-Za-z]+$" s)
                 (re-find #"(^|/)(__tests__|tests?)/" s)))))

(defn file-node-id
  "The id of the node that stands for the file at `rel`."
  [rel]
  (ids/mint (ids/module-of-path rel) file-node-name))

(defn language-of
  "The language an answer for this root is in: `:lang` in opts when given,
   else `:typescript` when the root has a tsconfig.json or any ts source,
   else `:javascript`. Both tiers share this entry, so the root decides."
  [opts tsconfig? files]
  (let [l (some-> (:lang opts) name str/lower-case)]
    (cond
      (#{"ts" "typescript"} l) :typescript
      (#{"js" "javascript"} l) :javascript
      tsconfig? :typescript
      (some #(contains? ts-extensions
                        (str/lower-case (or (second (re-find #"\.([^./]+)$" (str %))) "")))
            files) :typescript
      :else :javascript)))

(defn module-name
  "The `name` of the package.json at `root`, or the root directory's name."
  [root]
  (let [f (io/file root "package.json")]
    (or (when (.isFile f)
          (try (let [n (get (json/read-str (slurp f)) "name")]
                 (when (and (string? n) (not (str/blank? n))) n))
               (catch Exception _ nil)))
        (.getName (.getAbsoluteFile (io/file (str root)))))))

;; =============================================================================
;; Promote: the helper's answer as a VALUE -> decls with their file. Pure.
;; =============================================================================

(defn- flatten-decls
  "A file's decls and every member under them, depth first, in source order."
  [decls]
  (mapcat (fn [d] (cons d (flatten-decls (:members d)))) decls))

(defn file-decls
  "One helper file row plus the file's `source` -> every declaration in it,
   members included, carrying `:file` and the id `parse` mints, or an
   `{:error ...}` map. Pure."
  [{:keys [file declarations language]} source]
  (let [f (parse/promote-file source {:declarations declarations :language language}
                              {:path file})]
    (if (:error f)
      f
      (mapv #(assoc % :file file) (flatten-decls (:decls f))))))

(defn- line-count
  [source]
  (max 1 (count (str/split-lines (str source)))))

(defn- file-node
  [rel source]
  {:id (file-node-id rel)
   :label "module"
   :name file-node-name
   :module (ids/module-of-path rel)
   :file rel
   :line 1
   :end-line (line-count source)
   :exported true
   :test (test-file? rel)})

(defn- decl-node
  [by-container d]
  (cond-> {:id (:id d)
           :label (name (:kind d))
           :name (str (:name d))
           :module (:module d)
           :file (:file d)
           :line (:line d)
           :end-line (:end-line d)
           :exported (boolean (:exported d))
           :test (test-file? (:file d))}
    (:parent d) (assoc :parent (get by-container [(:file d) (:parent d)] (:parent d)))))

(defn- container-ids
  "[file dotted-container-path] -> the id of that container, so a member's
   `:parent` names the node it hangs from."
  [decls]
  (into {}
        (for [d decls
              :when (not (str/blank? (:name d)))]
          [[(:file d) (if (:parent d) (str (:parent d) "." (:name d)) (:name d))] (:id d)])))

;; =============================================================================
;; Edges. Pure.
;; =============================================================================

(defn import-edges
  "`:imports` edges of one file row."
  [{:keys [file imports]}]
  (->> imports
       (map (fn [{:keys [specifier resolved line]}]
              (cond-> {:from (file-node-id file)
                       :to (if resolved (file-node-id resolved) (str specifier))
                       :rel :imports
                       :confidence (if resolved 1.0 0.5)}
                (pos-int? line) (assoc :line line))))
       (reduce (fn [[out seen] e]
                 (let [k [(:from e) (:to e)]]
                   (if (seen k) [out seen] [(conj out e) (conj seen k)])))
               [[] #{}])
       first))

(defn inherit-edges
  "`:inherits` edges of one file row, owner and target looked up by
   `[file start]` in `by-start`."
  [by-start {:keys [file heritage]}]
  (keep (fn [{:keys [owner name line target]}]
          (when-let [from (get by-start [file owner])]
            (let [to (when target (get by-start [(:file target) (:start target)]))]
              (cond-> {:from from
                       :to (or to (str name))
                       :rel :inherits
                       :confidence (if to 1.0 0.5)}
                (pos-int? line) (assoc :line line)))))
        heritage))

(defn method-edges
  "`:defines-method` edges: container -> each method-like member."
  [decls]
  (for [d decls
        m (:members d)
        :when (contains? method-tags (:tag m))]
    {:from (:id d) :to (:id m) :rel :defines-method :line (:line m) :confidence 1.0}))

;; =============================================================================
;; The entry point
;; =============================================================================

(defn- read-file
  [root rel]
  (try {:ok (slurp (io/file (str root) rel))}
       (catch Exception e {:error (ex-message e)})))

(defn decls-of
  "The helper's index answer for `root` -> `{:files [{:row :source :decls}]
   :errors [..]}`: each readable file with its declarations, members
   flattened, ids as `parse` mints them. Shared with `refs`."
  [root answer]
  (reduce (fn [acc row]
            (let [{:keys [ok error]} (read-file root (:file row))
                  ds (when ok (file-decls row ok))]
              (cond
                error (update acc :errors conj (str (:file row) ": " error))
                (:error ds) (update acc :errors conj (str (:file row) ": " (:reason ds)))
                :else (update acc :files conj {:row row :source ok :decls ds}))))
          {:files [] :errors (vec (:errors answer))}
          (:files answer)))

(defn build
  "The helper's answer for `root`, as a VALUE -> an IndexAnswer. Pure but for
   reading the indexed files' text, which is what the ids are cut from."
  [root answer opts]
  (let [{:keys [files errors]} (decls-of root answer)
        decls (vec (mapcat :decls files))
        by-container (container-ids decls)
        kept (remove #(contains? statement-tags (:tag %)) decls)
        by-start (into {} (map (fn [d] [[(:file d) (:start d)] (:id d)])) decls)
        nodes (vec (concat (map #(file-node (get-in % [:row :file]) (:source %)) files)
                           (map #(decl-node by-container %) kept)))
        edges (vec (concat (mapcat (comp import-edges :row) files)
                           (mapcat (comp #(inherit-edges by-start %) :row) files)
                           (method-edges decls)))
        rels (map #(get-in % [:row :file]) files)
        tests (count (filter test-file? rels))
        mod (module-name root)]
    {:root (str root)
     :language (language-of opts (:tsconfig answer) rels)
     :module mod
     :packages [(cond-> {:module mod :dir "" :name mod
                         :files (- (count files) tests)
                         :test-files tests}
                  (seq errors) (assoc :errors errors))]
     :nodes nodes
     :edges edges
     :errors errors
     :stats {:nodes (count nodes)
             :files (count files)
             :edges (count edges)
             :errors (count errors)}}))

(defn index-module
  "Index the js/ts module under `root`, answering an IndexAnswer, or
   `{:available? bool}` under `{:probe? true}` without walking the module.

   opts: `:host` (an IAstSource, default `jsast/*host*`), `:lang` (`:js` or
   `:ts` to state the answer's language rather than infer it from the root)."
  [root opts]
  (let [host (or (:host opts) jsast/*host*)]
    (if (:probe? opts)
      {:available? (boolean (try (port/available? host) (catch Throwable _ false)))}
      (let [dir (io/file (str root))]
        (if-not (.isDirectory dir)
          {:error :index/invalid-root
           :reason (str "not a directory: " (pr-str (str root)))}
          (let [a (try (port/index-of host (.getAbsolutePath dir))
                       (catch Throwable t {:error :index/host-failed :reason (ex-message t)}))]
            (cond
              (:error a) a
              (not (map? a)) {:error :index/bad-answer
                              :reason (str "the helper answered " (pr-str (type a)))}
              :else (build (str root) a opts))))))))

(defn index-javascript
  "The `:javascript` tier's `:index` entry: `index-module` answering in
   `:javascript` unless `opts` states `:lang`.

   The tiers share one analyzer, but each answers in its own language: a
   TypeScript project that holds a `jest.config.js` reaches the
   `:javascript` tier through that file, and the root alone cannot say which
   tier asked."
  [root opts]
  (index-module root (merge {:lang :javascript} opts)))

(defn index-typescript
  "The `:typescript` tier's `:index` entry: `index-module` answering in
   `:typescript` unless `opts` states `:lang`."
  [root opts]
  (index-module root (merge {:lang :typescript} opts)))
