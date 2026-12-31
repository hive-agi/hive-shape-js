(ns derive-vocab
  "Regenerate `resources/hive_shape_js/node-kinds.edn` from the pinned
   compiler's own `ts.SyntaxKind` table.

   The helper's `vocab` verb probes the compiler's category predicates
   (`isDeclarationStatement`, `isVariableStatement`, `isClassElement`,
   `isTypeElement`, `isEnumMember`) over every `ts.SyntaxKind` name, and this
   namespace names each admitted tag with the tier's naming rule and writes
   the result.

       (require 'derive-vocab :reload)
       (derive-vocab/derive!)

   Cold JVM, from the repo root, with the :dev alias on the classpath:

       hive-clj -M:dev -e \"(require 'derive-vocab) (prn (derive-vocab/derive!))\"

   `:dev` is in deps.edn so this namespace is on the classpath for that call
   and for no ordinary one."
  (:require [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [hive-shape-js.boundary.jsast :as jsast]
            [hive-shape-js.calc.kinds :as kinds]))

(def target
  "The resource the tier reads its universe from."
  (io/file "resources" "hive_shape_js" "node-kinds.edn"))

(defn- by-tag
  "The compiler's answer as `{tag kind}`, sorted by tag so the file is stable
   across regenerations."
  [tags]
  (into (sorted-map) (map (fn [t] [t (kinds/tag->kind t)])) tags))

(defn derive!
  "Regenerate the resource. Answers a summary, or the helper's error.

   The summary names the compiler, how many kinds were probed, how many are
   declarations, and any tag the naming rule mapped two tags onto one kind
   (`:collisions`, empty is the invariant)."
  []
  (let [a (jsast/run ["vocab"] nil)]
    (if (:error a)
      a
      (let [tags (vec (sort (map str (:declaration-kinds a))))
            kinds-map (by-tag tags)
            collisions (->> kinds-map
                            (group-by val)
                            (filter #(> (count (val %)) 1))
                            (into (sorted-map)
                                  (map (fn [[k pairs]] [k (vec (map key pairs))]))))
            out {:typescript (:typescript a)
                 :probed-kinds (:probed-kinds a)
                 :categories (:categories a)
                 :declaration-kinds tags
                 :kinds kinds-map
                 :collisions collisions}]
        (io/make-parents target)
        (spit target (with-out-str (pp/pprint out)))
        {:typescript (:typescript out)
         :probed-kinds (:probed-kinds out)
         :declarations (count tags)
         :collisions collisions
         :path (str target)}))))
