;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.render
  "node -> Dart source text. Pure; no oracle, no file, no subprocess.

   dart format aligns no run, so this is an ordinary builder with no column
   bookkeeping. `render-kind` is a defmulti because the kind set is open at
   the edges."
  (:require [clojure.string :as str]
            [hive-shape-dart.calc.lines :as lines]))

(defmulti render-kind
  "Render one node, dispatching on `:kind`. The extension point; the default
   emits the node's own `:src`."
  :kind)

(defmethod render-kind :default [node] (or (:src node) ""))

(defn render
  "One node -> its source text. Total: an unrenderable node answers \"\"."
  [node]
  (cond
    (nil? node) ""
    (string? node) node
    (map? node) (render-kind node)
    :else ""))

(defn join-decls
  "Top-level declarations joined with one blank line between each."
  [decls]
  (str/join (apply str (repeat (inc lines/separator-lines) "\n"))
            (map render decls)))

(defn render-file
  "A file node -> its source text.

   Prefers the file's own `:src`: reassembling a parsed file from its
   declarations would DROP its directives, comments and blank lines. Falls back
   to the top-level declarations only when there is no `:src`."
  [file]
  (cond
    (nil? file) ""
    (string? file) file
    (some? (:src file)) (:src file)
    (seq (:decls file)) (lines/ensure-trailing-newline
                         (join-decls (remove :parent (:decls file))))
    :else ""))
