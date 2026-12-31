;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.calc.ast
  "Pure walkers over one compilation unit as the analyzer helper answers it.

   A unit is `{:lines n :directives [...] :declarations [...] :identifiers
   [...]}`. Coordinates are 1-based, and every `...EndCol` is EXCLUSIVE. A
   declaration's `:line` is its first line INCLUDING its doc comment and
   annotations, because the analyzer's offset for an annotated node starts
   there; the name token is `:nameLine`/`:nameCol`."
  (:require [clojure.string :as str]))

(def import-tags
  "Directive tags that name another library the file depends on."
  #{"ImportDirective" "ExportDirective"})

(defn private?
  "True for a Dart library-private name."
  [nm]
  (str/starts-with? (str nm) "_"))

(defn- decl-row
  [d parent]
  (cond-> {:tag (or (:tag d) "unknown")
           :name (str (:name d))
           :line (:line d)
           :end-line (:endLine d)
           :exported (and (not (private? (:name d)))
                          (not (private? parent)))
           :test false}
    (not (str/blank? parent)) (assoc :parent parent)
    (:nameLine d) (assoc :name-line (:nameLine d)
                         :name-col (:nameCol d)
                         :name-end-col (:nameEndCol d))
    (:fn d) (assoc :fn (:fn d))
    (seq (:supers d)) (assoc :supers (vec (:supers d)))))

(defn declarations
  "Every declaration of `unit`, top-level ones followed by their members, in
   source order. A member carries `:parent`, its container's name."
  [unit]
  (into []
        (mapcat (fn [d]
                  (cons (decl-row d nil)
                        (map #(decl-row % (:name d)) (:members d)))))
        (:declarations unit)))

(defn top-level
  "Only the top-level declarations of `unit`."
  [unit]
  (filterv (complement :parent) (declarations unit)))

(defn directives
  "Every directive of `unit`, as `{:tag :uri :prefix :line :end-line :src}`."
  [unit]
  (mapv (fn [d] {:tag (:tag d) :uri (:uri d) :prefix (:prefix d)
                 :line (:line d) :end-line (:endLine d) :src (:src d)})
        (:directives unit)))

(defn imports
  "Every library URI `unit` imports or exports, in source order."
  [unit]
  (into [] (comp (filter #(import-tags (:tag %))) (keep :uri)) (:directives unit)))

(defn identifiers
  "Every name USE in `unit`: `{:name :line :col :end-col :target}`, `:target`
   the qualifier the source wrote (`store` in `store.save`), or nil."
  [unit]
  (mapv (fn [i] {:name (:name i) :line (:line i) :col (:col i)
                 :end-col (:endCol i) :target (:target i)})
        (:identifiers unit)))

(defn uses-of
  "Every use in `unit` whose name is `nm`."
  [unit nm]
  (filterv #(= nm (:name %)) (identifiers unit)))

(defn innermost
  "The declaration among `decls` with the smallest span that covers `line`, or
   nil."
  [decls line]
  (->> decls
       (filter #(and (<= (:line %) line) (<= line (:end-line %))))
       (sort-by #(- (:end-line %) (:line %)))
       first))
