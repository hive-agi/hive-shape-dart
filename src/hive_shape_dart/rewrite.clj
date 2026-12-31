;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.rewrite
  "The pattern half of a structural rewrite: a Dart snippet whose placeholder
   identifiers become holes. The matching itself is hive-shape's.

   A placeholder is any identifier matching `__[a-z][a-zA-Z0-9_]*`. It is a
   legal Dart identifier, so dart format and the analyzer accept a snippet
   carrying it, and it binds in every identifier position. `:role` is DERIVED
   from the snippet, never taken from the caller."
  (:require [clojure.string :as str]))

(def placeholder
  #"__[a-z][a-zA-Z0-9_]*")

(defn holes
  "Every placeholder in `snippet`, as keywords, without the underscores."
  [snippet]
  (into #{} (map #(keyword (subs % 2))) (re-seq placeholder snippet)))

(def ^:private decl-head
  #"^(?:@\w+\s+)*(?:abstract\s+|base\s+|final\s+|sealed\s+|interface\s+|mixin\s+|external\s+|static\s+)*(?:class|mixin|enum|extension|typedef|import|export|part|library)\b")

(def ^:private fn-decl
  #"^[A-Za-z_][\w<>?,\s\[\]]*\s+[A-Za-z_]\w*\s*(?:<[^>]*>)?\s*\([^)]*\)\s*(?:async\s*)?(?:\{|=>)")

(def ^:private stmt-head
  #"^(?:return|if|for|while|do|switch|try|throw|var|final|const|late|break|continue|assert|yield)\b")

(defn- role-of
  [snippet]
  (let [s (str/trim snippet)]
    (cond
      (or (re-find decl-head s) (re-find fn-decl s)) :decl
      (or (re-find stmt-head s) (str/ends-with? s ";") (str/ends-with? s "}")) :stmt
      :else :expr)))

(defn pattern
  "Read `snippet` as form data with holes, answering a PatternAnswer.
   Blank or non-string input is refused as a VALUE."
  [snippet _opts]
  (cond
    (not (string? snippet))
    {:error :pattern/not-source
     :reason (str "expected a source string, got " (type snippet))}

    (str/blank? snippet)
    {:error :pattern/blank
     :reason "a blank snippet would match everything, which gates nothing"}

    :else
    (let [h (holes snippet)]
      {:node {:kind :dart/pattern :src snippet :holes h}
       :role (role-of snippet)
       :holes h})))
