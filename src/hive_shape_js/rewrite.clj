;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.rewrite
  "The pattern half of a structural rewrite: a snippet whose placeholder
   identifiers become holes. The matching itself is hive-shape's.

   A placeholder is an identifier spelled `__` plus a lowercase name: it is a
   legal JavaScript identifier, so the compiler accepts a snippet carrying it,
   and it binds in every identifier position.

   Built by JS-4: this step names the entry so the descriptor is whole, and
   the placeholder scan is a character walk rather than a pattern so no regex
   is compiled before the verb that needs it exists."
  (:require [clojure.string :as str]
            [hive-shape-js.boundary.jsast :as jsast]))

(defn holes
  "Every placeholder in `snippet`, as keywords, without the leading
   underscores. A placeholder starts with `__` and continues with lowercase
   letters, digits and underscores."
  [snippet]
  (let [s (str snippet)
        n (count s)
        ident? (fn [c] (or (Character/isLetterOrDigit ^char c) (= c \_)))]
    (loop [i 0 acc #{}]
      (if (>= i n)
        acc
        (let [c (.charAt s i)]
          (if (and (= c \_) (< (inc i) n) (= \_ (.charAt s (inc i))))
            (let [j (loop [k (+ i 2)]
                      (if (and (< k n) (ident? (.charAt s k))) (recur (inc k)) k))
                  token (subs s i j)
                  body (subs token 2)]
              (if (and (seq body) (not (Character/isUpperCase ^char (.charAt body 0))))
                (recur j (conj acc (keyword body)))
                (recur (inc i) acc)))
            (recur (inc i) acc)))))))

(def ^:private stmt-head
  #"^(?:return|if|for|while|do|switch|try|throw|var|let|const|break|continue|debugger|label)\b")

(defn- parsed
  "The helper's answer for `snippet`, TypeScript then TSX, or nil when the
   compiler could not be asked."
  [snippet]
  (let [a (jsast/parse-of snippet {:lang :ts})]
    (when-not (:error a)
      (if (empty? (:diagnostics a))
        a
        (let [b (jsast/parse-of snippet {:lang :ts :script-kind "tsx"})]
          (if (and (not (:error b)) (empty? (:diagnostics b))) b a))))))

(defn role-of
  "What `snippet` reads as. A snippet the compiler sees a declaration in
   (function, class, interface, import, a `const` binding) is `:decl`; one
   that opens with a statement keyword or closes with `;` or `}` is `:stmt`;
   anything else is `:expr`. Without the compiler the keyword reading alone
   decides."
  [snippet]
  (let [s (str/trim snippet)
        a (parsed s)
        decl? (some #(and (= 1 (:start-line %))
                          (not= "ExpressionStatement" (:kind %)))
                    (:declarations a))]
    (cond
      (and decl? (not (re-find #"^(?:return|if|for|while|do|switch|try|throw)\b" s))) :decl
      (or (re-find stmt-head s) (str/ends-with? s ";") (str/ends-with? s "}")) :stmt
      :else :expr)))

(defn pattern
  "Read `snippet` as form data with holes, answering a PatternAnswer. Blank
   or non-string input is refused as a VALUE. A snippet the compiler reports
   syntax errors for, even inside parentheses, is refused rather than
   matched as text."
  [snippet _opts]
  (cond
    (not (string? snippet))
    {:error :pattern/not-source
     :reason (str "expected a source string, got " (type snippet))}

    (str/blank? snippet)
    {:error :pattern/blank
     :reason "a blank snippet would match everything, which gates nothing"}

    :else
    (let [a (parsed snippet)
          bad? (and a (seq (:diagnostics a))
                    (let [b (parsed (str "(" snippet ")"))]
                      (or (nil? b) (seq (:diagnostics b)))))]
      (if bad?
        {:error :pattern/unparseable
         :reason (str "the compiler reports syntax errors in the snippet: "
                      (:message (first (:diagnostics a))))
         :diagnostics (:diagnostics a)}
        (let [h (holes snippet)]
          {:node {:kind :js/pattern :src snippet :holes h}
           :role (role-of snippet)
           :holes h})))))
