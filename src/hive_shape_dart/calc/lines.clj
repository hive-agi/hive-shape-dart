;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.calc.lines
  "Line arithmetic over source text. Pure CALCULATIONS: text and numbers in,
   text and numbers out.

   Lines are 1-based and INCLUSIVE at both ends, matching hive-shape's
   `{:start-line n :end-line n}` extent."
  (:require [clojure.string :as str]))

(def ^:const separator-lines
  "Blank lines an inserted declaration is separated by. dart format keeps at
   most one blank line between declarations and never adds one, so one is
   the spacing it leaves alone."
  1)

(defn split-lines*
  "`s` -> its lines, KEEPING a trailing empty line, which
   `clojure.string/split-lines` drops."
  [s]
  (str/split (str s) #"\n" -1))

(defn line-count
  "How many lines `s` has, not counting the empty line after a final newline."
  [s]
  (let [ls (split-lines* s)]
    (if (and (> (count ls) 1) (= "" (peek ls))) (dec (count ls)) (count ls))))

(defn slice
  "Lines `[start, end]` of `s`, 1-based inclusive, joined back.
   Out-of-range coordinates CLAMP; never throws."
  [s start end]
  (let [ls (split-lines* s)
        n (count ls)]
    (if (or (< end 1) (> start n) (> start end))
      ""
      (str/join "\n" (subvec (vec ls) (max 0 (dec start)) (min n end))))))

(defn splice
  "`s` with lines `[start, end]` replaced by `replacement`.

   nil DELETES the range; the empty string replaces it with ONE empty line."
  [s start end replacement]
  (let [ls (vec (split-lines* s))
        n (count ls)
        a (max 0 (dec start))
        b (min n end)
        head (subvec ls 0 (min a n))
        tail (subvec ls (max a b) n)
        mid (when (some? replacement) (split-lines* replacement))]
    (str/join "\n" (concat head mid tail))))

(defn blank-line?
  "True when line `n` of `s` exists and holds only whitespace."
  [s n]
  (let [ls (split-lines* s)]
    (and (pos? n) (<= n (count ls)) (str/blank? (nth ls (dec n))))))

(defn- last-line?
  [s n]
  (>= n (line-count s)))

(defn blank-run-after
  "How many consecutive blank lines follow line `end` in `s`, not counting
   the empty line a final newline leaves."
  [s end]
  (loop [i (inc end), k 0]
    (if (and (not (last-line? s (dec i))) (blank-line? s i)) (recur (inc i) (inc k)) k)))

(defn blank-run-before
  "How many consecutive blank lines precede line `start` in `s`."
  [s start]
  (loop [i (dec start), k 0]
    (if (blank-line? s i) (recur (dec i) (inc k)) k)))

(defn with-separator
  "Widen `[start, end]` over the blank lines that separate this declaration
   from its neighbour: FORWARD over a whole run, else BACKWARD, so a delete
   leaves neither a doubled nor a missing gap."
  [s start end]
  (let [after (blank-run-after s end)]
    (if (pos? after)
      [start (+ end after)]
      (let [before (blank-run-before s start)]
        (if (pos? before) [(- start before) end] [start end])))))

(defn ensure-trailing-newline
  "`s` with exactly one trailing newline."
  [s]
  (str (str/trimr (str s)) "\n"))

(defn indentation
  "The leading whitespace of line `n` of `s`, or the empty string."
  [s n]
  (let [ls (split-lines* s)]
    (if (<= 1 n (count ls))
      (re-find #"^[ \t]*" (nth ls (dec n)))
      "")))
