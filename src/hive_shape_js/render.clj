;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.render
  "node -> JavaScript or TypeScript source text. Pure; no oracle, no file, no
   subprocess.

   ## Two paths, and the rule that picks one

   A node that came from a parse carries `:src`, the exact bytes it was read
   from, and renders AS those bytes. That is what makes the round trip
   byte-exact and what keeps comments, blank lines and the author's own layout
   alive through an edit that did not touch them.

   A FILE renders its SEGMENTS: the declarations and the gaps between them, in
   order. Concatenation, because `parse` accounted for every byte — a parser
   that dropped the gaps would need a layout engine here to put comments back,
   and would put them back wrong. A file whose `:segments` are absent falls
   back to its own `:src`.

   A node with neither is not a node, and this entry says so rather than
   answering an empty string that a splice would happily write."
  (:require [clojure.string :as str]
            [hive-shape-js.schema :as s]
            [malli.core :as m]))

(declare render-file)

(defn- node-ish?
  "A map that can be rendered: a known kind, or an `:src` slice with a name.
   Deliberately more permissive than `schema/node?`, because `render` is also
   what a caller reaches for with a fragment it built itself."
  [x]
  (boolean (and (map? x)
                (or (s/kind? (:kind x))
                    (and (string? (:src x)) (string? (:name x)))))))

(defn render
  "One node -> its source text, or a map carrying `:error`.

   `:src` first, refusal last. A string is returned as it is, so a caller that
   already holds text can pass it through."
  [node]
  (cond
    (nil? node) ""
    (string? node) node
    (and (map? node) (s/file? node) (contains? node :segments))
    (render-file node)
    (and (map? node) (string? (:src node))) (:src node)
    (node-ish? node)
    {:error :hive-shape-js/unrenderable
     :reason (str "a " (pr-str (:kind node)) " node carries neither :src nor "
                  "segments to render from")
     :kind (:kind node)
     :name (:name node)}
    :else
    {:error :hive-shape-js/not-a-node
     :reason (str "render wants a node, got " (pr-str (type node)))} ))

(defn- segment-text
  "One segment's text. A parsed declaration or gap already ends exactly as
   the source did, so nothing is added: the bytes are the answer."
  [seg]
  (cond
    (string? seg) seg
    (and (map? seg) (string? (:src seg))) (:src seg)
    :else (render seg)))

(defn render-file
  "A File -> the whole file's source text.

   Keys on the PRESENCE of `:segments`, not on a non-empty one: an empty
   JavaScript file is legal and common, it parses to a file with one empty
   gap, and it must render back as the empty string rather than as a refusal.

   Any segment that refuses makes the whole render refuse: a file half
   rendered is not the file."
  [file]
  (cond
    (nil? file) ""
    (string? file) file
    (and (map? file) (contains? file :segments))
    (let [parts (map segment-text (:segments file))]
      (if-let [bad (first (remove string? parts))]
        bad
        (str/join "" parts)))
    (and (map? file) (string? (:src file))) (:src file)
    (and (map? file) (s/file? file))
    {:error :hive-shape-js/unrenderable
     :reason "a file with neither :segments nor :src cannot be rendered"
     :module (:module file)}
    :else
    {:error :hive-shape-js/not-a-node
     :reason (str "render-file wants a file, got " (pr-str (type file)))} ))

(m/=> render [:=> [:cat :any] [:or :string :map]])
(m/=> render-file [:=> [:cat :any] [:or :string :map]])
