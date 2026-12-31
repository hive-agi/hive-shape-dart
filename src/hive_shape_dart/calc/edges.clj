;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.calc.edges
  "A package's IndexEdges, from what each file states and what the index
   reported. Pure: every file arrives as data.

   Four relations, each only where the syntax decides it:

     :imports         library -> library, for a relative URI or a
                      `package:<self>/` URI that resolves to an indexed file.
                      `dart:` and other packages are not guessed at.
     :defines-method  container -> its methods and constructors.
     :inherits        a type -> the type it extends, implements, mixes in or
                      is on, when exactly ONE top-level type of that name is
                      visible from the file.
     :calls           a declaration -> a top-level function it calls by bare
                      or import-prefixed name, when exactly ONE top-level
                      function of that name is visible from the file.

   `visible` is the file's own library plus the libraries it imports. There
   is no type resolution here, so a receiver call `x.save()` is never an
   edge, and a name shadowed by a local still reads as a call: the latter is
   why `:calls` carries a confidence below one."
  (:require [clojure.string :as str]
            [hive-shape-dart.calc.ids :as ids])
  (:import [java.nio.file Paths]))

(def ^:const call-confidence 0.8)
(def ^:const inherit-confidence 0.9)

(def type-tags
  #{"ClassDeclaration" "MixinDeclaration" "EnumDeclaration"
    "ExtensionTypeDeclaration" "ClassTypeAlias" "GenericTypeAlias"
    "FunctionTypeAlias"})

(def method-tags
  #{"MethodDeclaration" "ConstructorDeclaration"})

(defn resolve-uri
  "`uri`, as written in the file at `file` (root-relative), -> the
   root-relative path it names, or nil when it is not a file of this package."
  [package file uri]
  (let [u (str uri)
        self (str "package:" package "/")]
    (cond
      (str/blank? u) nil
      (and package (str/starts-with? u self)) (str "lib/" (subs u (count self)))
      (re-find #"^[a-z]+:" u) nil
      :else
      (let [dir (or (some-> (re-find #"^(.*)/[^/]*$" (str file)) second) "")
            p (str (.normalize (Paths/get dir (into-array String [u]))))]
        (when-not (or (str/blank? p) (str/starts-with? p "..") (str/starts-with? p "/"))
          p)))))

(defn- library-imports
  "file -> [{:file target :prefix p :line l}] for every import/export that
   resolves inside the package."
  [package files]
  (into {}
        (map (fn [{:keys [file directives]}]
               [file (vec (for [{:keys [tag uri prefix line]} directives
                                :when (#{"ImportDirective" "ExportDirective"} tag)
                                :let [t (resolve-uri package file uri)]
                                :when t]
                            {:file t :prefix prefix :line line :tag tag}))]))
        files))

(defn- top-by-file
  "file -> {name [node ...]} over the top-level nodes of that file."
  [nodes]
  (reduce (fn [m n]
            (if (or (:parent n) (= ids/library-name (:name n)))
              m
              (update-in m [(:file n) (:name n)] (fnil conj []) n)))
          {}
          nodes))

(defn- visible
  "Every top-level node named `nm` that `file` can see, restricted by
   `prefix` when the use was written through an import prefix."
  [by-file imports-of file nm prefix]
  (let [imps (get imports-of file)
        sources (if prefix
                  (map :file (filter #(= prefix (:prefix %)) imps))
                  (cons file (map :file (remove :prefix imps))))]
    (into [] (comp (distinct) (mapcat #(get-in by-file [% nm]))) sources)))

(defn- unique-hit
  [xs]
  (when (= 1 (count xs)) (first xs)))

(defn edges
  "Every IndexEdge for `files` against `nodes`.

   `files` is `[{:file rel :module m :directives [...] :identifiers [...]}]`
   and `nodes` the answer's nodes, each carrying `:file`, `:tag`, `:name`,
   `:line`, `:end-line`, and `:parent-id`/`:supers` where they apply.

   A use is resolved to its target BEFORE its caller is looked for: most
   identifiers name no top-level function, and the target test is a map
   lookup where the caller search walks the file's declarations."
  [{:keys [package files nodes]}]
  (let [module-of (into {} (map (juxt :file :module)) files)
        imports-of (library-imports package files)
        by-file (top-by-file nodes)
        decls-by-file (group-by :file (remove #(= ids/library-name (:name %)) nodes))
        fn-names (into #{}
                       (comp (filter #(= "FunctionDeclaration" (:tag %)))
                             (remove :parent)
                             (map :name))
                       nodes)
        imports (for [{:keys [file]} files
                      {t :file line :line} (get imports-of file)
                      :when (module-of t)]
                  {:from (ids/library-id (module-of file))
                   :to (ids/library-id (module-of t))
                   :rel :imports
                   :line line})
        methods (for [n nodes
                      :when (and (:parent-id n) (method-tags (:tag n)))]
                  {:from (:parent-id n) :to (:id n) :rel :defines-method :line (:line n)})
        inherits (for [n nodes
                       :when (and (not (:parent n)) (type-tags (:tag n)))
                       s (:supers n)
                       :let [[pfx nm] (if-let [[_ p x] (re-matches #"(\w+)\.(\w+)" (str s))] [p x] [nil s])
                             hit (unique-hit (filter #(type-tags (:tag %))
                                                     (visible by-file imports-of (:file n) nm pfx)))]
                       :when (and hit (not= (:id hit) (:id n)))]
                   {:from (:id n) :to (:id hit) :rel :inherits :line (:line n)
                    :confidence inherit-confidence})
        calls (for [{:keys [file identifiers]} files
                    u identifiers
                    :when (contains? fn-names (:name u))
                    :let [hit (unique-hit (filter #(= "FunctionDeclaration" (:tag %))
                                                  (visible by-file imports-of file (:name u)
                                                           (:target u))))]
                    :when hit
                    :let [caller (->> (get decls-by-file file)
                                      (filter #(and (<= (:line %) (:line u))
                                                    (<= (:line u) (:end-line %))))
                                      (sort-by #(- (:end-line %) (:line %)))
                                      first)]
                    :when (and caller (not= (:id hit) (:id caller)))]
                {:from (:id caller) :to (:id hit) :rel :calls :line (:line u)
                 :confidence call-confidence})]
    (vec (distinct (concat imports methods inherits calls)))))
