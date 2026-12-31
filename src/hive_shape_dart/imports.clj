;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.imports
  "The file's `import` directives, addressed by URI (`dart:async`,
   `package:path/path.dart`, `src/store.dart`).

   dart format never reorders directives, so an added import is APPENDED
   after the last existing one, or placed after the `library` directive, or at
   the top of a file that has neither. A removal drops the whole directive,
   `as`/`show`/`hide` clauses and all, even when dart format wrapped it over
   several lines. `:remove` runs before `:add`; neither a missing removal nor
   a duplicate addition is an error."
  (:require [clojure.string :as str]
            [hive-shape.lang.schema :as ls]))

(def import-directive
  "One `import` directive, from its keyword to its semicolon, with the URI
   captured and the line break after it included."
  #"(?m)^import\s+['\"]([^'\"]+)['\"][^;]*;[ \t]*(?:\r?\n)?")

(defn imported
  "Every URI `source` imports, in source order."
  [source]
  (mapv second (re-seq import-directive (str source))))

(defn- drop-uris
  [source uris]
  (let [gone (set (map str/trim uris))]
    (if (empty? gone)
      source
      (str/replace (str source) import-directive
                   (fn [[whole uri]] (if (contains? gone uri) "" whole))))))

(defn- insertion-point
  "The index at which a new import directive goes, and whether it opens a new
   block that needs a blank line after it."
  [source]
  (let [m (re-matcher import-directive source)
        last-end (loop [end nil] (if (.find m) (recur (.end m)) end))]
    (if last-end
      [last-end false]
      (if-let [lib (re-find #"(?m)^library\b[^;]*;[ \t]*\r?\n" source)]
        (let [i (+ (str/index-of source lib) (count lib))]
          [i :after-library])
        [0 :top]))))

(defn- add-uris
  [source uris]
  (let [have (set (imported source))
        wanted (remove have (distinct (map str/trim uris)))]
    (if (empty? wanted)
      source
      (let [s (str source)
            [i mode] (insertion-point s)
            block (apply str (map #(str "import '" % "';\n") wanted))
            text (case mode
                   false block
                   :after-library (str "\n" block)
                   :top (str block "\n"))]
        (str (subs s 0 i) text (subs s i))))))

(defn edit-imports
  "Apply `ops` to `source`'s import directives. Answers `{:ok source}`, or a
   refusal naming why `ops` is not an ImportOps."
  [source ops]
  (if-not (ls/valid-import-ops? ops)
    {:error :imports/not-import-ops
     :reason (str "not an ImportOps: " (pr-str ops))}
    {:ok (-> (str source)
             (drop-uris (:remove ops))
             (add-uris (:add ops)))}))
