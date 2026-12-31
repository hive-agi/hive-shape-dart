;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.refs
  "Every site of one indexed declaration, as hive-shape's RefsAnswer.

   Sites are `[col, end-col)` on a 1-based line. Exactly one is `:def`, taken
   from the declaration's NAME token rather than its first line, which may be
   a doc comment or an annotation.

   AST-BASED, NOT LEXICAL: a use is an identifier or a type name in the
   analyzer's tree, so a name inside a string or a comment is never a site.
   It is NOT RESOLVED: no types are computed, so every use of the bare name
   is reported and `:confidence` says how likely it is to reach this
   declaration. A top-level declaration is likely reached from its own file
   and from files that import it; a member is reached through a receiver
   whose type is unknown here."
  (:require [clojure.string :as str]
            [hive-shape-dart.boundary.dartast :as dartast]
            [hive-shape-dart.calc.ast :as ast]
            [hive-shape-dart.calc.edges :as edges]
            [hive-shape-dart.calc.ids :as ids]
            [hive-shape-dart.index :as index]
            [hive-shape-dart.port :as port]))

(def ^:const likely 0.9)
(def ^:const member-use 0.5)
(def ^:const unlikely 0.3)

(defn- def-site
  [rel module {:keys [container name]} unit]
  (when-let [d (->> (ast/declarations unit)
                    (filter #(and (= name (:name %))
                                  (= (not-empty container) (:parent %))))
                    first)]
    (when (:name-line d)
      {:file rel :line (:name-line d) :col (:name-col d) :end-col (:name-end-col d)
       :kind :def :text name :confidence 1.0})))

(defn- sees?
  "True when the file at `rel` is `def-file` or imports it."
  [package rel unit def-file]
  (or (= rel def-file)
      (some #(= def-file (edges/resolve-uri package rel %)) (ast/imports unit))))

(defn refs
  "Every site of `id` under `root`, addressed by the id `index-module` minted."
  [root id opts]
  (let [host (or (:host opts) dartast/host)
        {:keys [module container name] :as parsed} (ids/parse id)]
    (if-not (and parsed (not (str/blank? name)))
      {:error :refs/unreadable-id
       :reason (str "not an id this tier mints: " (pr-str id))}
      (let [a (port/index-of host (str root))]
        (if (:error a)
          a
          (let [pkg (index/package-name root)
                files (remove :error (:files a))
                def-file (:file (first (filter #(= module (ids/module-of-path (:file %))) files)))
                d (some (fn [{:keys [file ok]}]
                          (when (= file def-file) (def-site file module parsed ok)))
                        files)
                uses (for [{:keys [file ok]} files
                           u (ast/uses-of ok name)]
                       {:file file :line (:line u) :col (:col u) :end-col (:end-col u)
                        :kind :use :text name :target (:target u)
                        :confidence (cond
                                      (not (str/blank? container)) member-use
                                      (sees? pkg file ok def-file) likely
                                      :else unlikely)})]
            {:root (str root)
             :id (str id)
             :name name
             :sites (vec (concat (when d [d]) uses))
             :errors (mapv #(str (:file %) ": " (:error %)) (filter :error (:files a)))}))))))

(defn def-site-of
  "The one `:def` site among an answer's sites, or nil."
  [answer]
  (first (filter (comp #{:def} :kind) (:sites answer))))
