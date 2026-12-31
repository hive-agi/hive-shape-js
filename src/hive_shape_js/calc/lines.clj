;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-js.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-js.calc.lines
  "Line arithmetic and character-offset slicing over source text. Pure.

   The bottom stratum: no compiler, no node, no file. Everything here would
   read the same for any text, which is the test that it belongs here.

   ## Two coordinate systems, and the conversion between them

   The compiler reports a declaration's span as CHARACTER OFFSETS into the
   source (`getStart`/`getEnd`), and hive-shape addresses lines (1-based,
   inclusive at both ends). Both are carried: offsets are what a byte-exact
   slice needs, lines are what `:extent` is spelled in.

   Offsets are UTF-16 code-unit indices, which is what both the compiler's
   JS string and the JVM's `String` count, so the same integer slices both."
  (:require [clojure.string :as str]))

(defn line-vec
  "`source` as a vector of lines, without terminators. A CRLF file splits on
   the LF, so a line keeps its `\\r`; `:extent` is what a caller addresses,
   not the line's tail."
  [source]
  (vec (str/split-lines source)))

(defn line-count
  "How many lines `source` has. An empty source has none."
  [source]
  (count (line-vec source)))

(defn newline-terminated?
  "True when `source` ends with a newline."
  [source]
  (str/ends-with? source "\n"))

(defn slice
  "`source`'s characters from `start` to `end`, end-exclusive, or nil when the
   span does not lie inside `source`.

   Nil rather than a clamped or padded slice: a span the compiler reported
   that does not fit the text it was reported for means the two disagree
   about what the text is, and the caller must hear that as a refusal."
  [source start end]
  (let [n (count source)]
    (when (and (integer? start) (integer? end)
               (<= 0 start end n))
      (subs source start end))))

(defn line-of
  "The 1-based line an offset falls on, from the line-start table `starts`
   (`hive-shape-js.calc.lines/starts`)."
  [starts offset]
  (let [n (count starts)]
    (loop [lo 0 hi (dec n)]
      (if (>= lo hi)
        (inc lo)
        (let [mid (quot (+ lo hi 1) 2)]
          (if (<= (nth starts mid) offset) (recur mid hi) (recur lo (dec mid))))))))

(defn starts
  "The character offset each line begins at, the first being 0."
  [source]
  (let [n (count source)]
    (loop [i 0 acc (transient [0])]
      (if (>= i n)
        (persistent! acc)
        (recur (inc i)
               (if (= \newline (.charAt ^String source i))
                 (conj! acc (inc i))
                 acc))))))

(defn offsets->extent
  "A `{start end}` character span -> `{:start-line :end-line}`, 1-based and
   inclusive at both ends.

   `end` is EXCLUSIVE, so the last line is the line of `end - 1`: an extent
   computed from `end` itself would claim the next line every time a
   declaration ended with a newline."
  [source start end]
  (let [st (starts source)
        last-off (max start (dec end))]
    {:start-line (line-of st start)
     :end-line (line-of st last-off)}))

(defn in-range?
  "True when 1-based `line` addresses a line of `source`."
  [source line]
  (and (integer? line) (<= 1 line (line-count source))))

(defn extent-slice
  "The text of lines `start`..`end` (1-based, both inclusive) of `source`,
   joined by newlines with no trailing one."
  [source start end]
  (str/join "\n" (subvec (line-vec source) (dec start) end)))
