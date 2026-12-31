;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.calc.ids
  "Declaration ids: minting, reading, and the uniqueness guarantee. Pure.

       <module>/<name>              src.app/add
       <module>/<Container>.<name>  src.store/Store.save
       <id>~2                       a later holder of a taken id

   `<module>` is the file's path with its extension dropped and `/` read as
   `.`, so it never contains `/` and the first `/` of an id always ends it.
   A JS identifier cannot contain `.`, so the last `.` of the name part
   separates a member from its container — which is also how a nested
   namespace member (`N.C.m`) keeps its path.

   Mirrors `hive-shape-dart.calc.ids`, so a consumer reading a foreign id
   reads this tier's the same way."
  (:require [clojure.string :as str]))

(def ^:const module-sep "/")
(def ^:const member-sep ".")
(def ^:const dup-sep "~")

(defn mint
  "`module`, an optional `container` and `name` -> the id."
  ([module name] (mint module nil name))
  ([module container name]
   (str module module-sep
        (when-not (str/blank? container) (str container member-sep))
        name)))

(defn parse
  "An id -> `{:module :container :name}`, or nil when it is not one. A `~n`
   ordinal is positional bookkeeping and parses away."
  [id]
  (let [s (str id)
        i (str/index-of s module-sep)]
    (when i
      (let [tail (subs s (inc i))
            tail (if-let [j (str/index-of tail dup-sep)] (subs tail 0 j) tail)
            k (str/last-index-of tail member-sep)]
        (when-not (str/blank? tail)
          {:module (subs s 0 i)
           :container (when k (subs tail 0 k))
           :name (if k (subs tail (inc k)) tail)})))))

(defn module-of-path
  "A source path -> the module id: `src/app.ts` -> `src.app`, and a Windows
   separator reads the same as a POSIX one."
  [rel-path]
  (-> (str rel-path)
      (str/replace #"^\./" "")
      (str/replace "\\" "/")
      (str/replace #"\.[A-Za-z0-9]+$" "")
      (str/replace "/" ".")))

(defn uniquify
  "Give every declaration in `decls` an id nothing else in `decls` holds.

   The FIRST holder keeps its id; later holders take `~2`, `~3` in source
   order. Postcondition: `(unique? (uniquify decls))`.

   Duplicates are real: two `export default` bindings, a function and a
   namespace member of the same name, an overload pair."
  [decls]
  (first
   (reduce (fn [[out seen] d]
             (let [id (:id d)
                   n (get seen id 0)]
               [(conj out (assoc d :id (if (zero? n) id (str id dup-sep (inc n)))))
                (assoc seen id (inc n))]))
           [[] {}]
           decls)))

(defn unique?
  "True when no two declarations in `decls` share an id."
  [decls]
  (let [ids (map :id decls)]
    (= (count ids) (count (set ids)))))
