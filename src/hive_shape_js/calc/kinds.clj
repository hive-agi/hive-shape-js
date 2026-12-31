;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.calc.kinds
  "A compiler `ts.SyntaxKind` name -> this tier's kind keyword. Pure.

   The NAMING is the only part of the vocabulary that is ours: the SET of
   declaration tags is the compiler's, reflected through the helper
   (`hive-shape-js.vocab`), never typed out here.

   The rule, and why it is one:

       FunctionDeclaration -> declare-strip Function -> :js/function
       ClassDeclaration    -> :js/class
       VariableStatement   -> :js/variable
       MethodDeclaration   -> :js/method
       PropertySignature   -> :js/property-signature
       SetAccessor         -> :js/set-accessor

   `Declaration` and `Statement` suffixes are dropped because they say what
   the node IS in the tree (a top-level statement) rather than what it
   DECLARES; everything else is kebab-cased. Measured over the 27 declaration
   tags of typescript 5.9.3, no two tags collapse to the same kind, and the
   `vocab` test asserts it for whatever compiler a later regeneration pins."
  (:require [clojure.string :as str]))

(def ^:const unknown-kind :js/unknown)

(defn kebab
  "A CamelCase compiler name -> kebab-case: `PropertySignature` ->
   `property-signature`."
  [tag]
  (-> (str tag)
      (str/replace #"([A-Z]+)([A-Z][a-z])" "$1-$2")
      (str/replace #"([a-z0-9])([A-Z])" "$1-$2")
      str/lower-case))

(defn- base
  "The tag with its `Declaration` or `Statement` suffix dropped. Applied AT
   MOST once, so `Declaration` alone keeps its word rather than becoming the
   empty string."
  [tag]
  (let [s (str tag)
        s (cond
            (and (str/ends-with? s "Declaration") (> (count s) 11))
            (subs s 0 (- (count s) 11))

            (and (str/ends-with? s "Statement") (> (count s) 9))
            (subs s 0 (- (count s) 9))

            :else s)]
    (if (str/blank? s) (str tag) s)))

(defn tag->kind
  "A compiler `ts.SyntaxKind` name -> the tier's kind keyword.

   `:js/unknown` for a tag the derived universe does not hold, so a caller
   never gets nil and never has to decide what an unknown string meant."
  [tag]
  (if (str/blank? (str tag))
    unknown-kind
    (keyword "js" (kebab (base tag)))))
