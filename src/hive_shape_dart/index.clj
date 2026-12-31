;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.index
  "A whole Dart package's declarations, as hive-shape's IndexAnswer.

   One helper process parses every .dart file under the root. Answers
   `IndexAnswer | {:error :reason}` and never dies: a file that does not
   parse costs its own declarations and is named in `:errors`.

   Each file also contributes one node for its LIBRARY, id
   `<module>/library`, which is what `:imports` edges run between. The other
   relations are listed in `hive-shape-dart.calc.edges`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-dart.boundary.dartast :as dartast]
            [hive-shape-dart.calc.ast :as ast]
            [hive-shape-dart.calc.edges :as edges]
            [hive-shape-dart.calc.ids :as ids]
            [hive-shape-dart.parse :as parse]
            [hive-shape-dart.port :as port]
            [hive-shape-dart.policy.kind :as kind]))

(defn package-name
  "The `name:` of the pubspec.yaml at `root`, or the root directory's name."
  [root]
  (let [f (io/file root "pubspec.yaml")]
    (or (when (.isFile f)
          (some->> (slurp f) (re-find #"(?m)^name:\s*([A-Za-z0-9_]+)") second))
        (.getName (.getAbsoluteFile (io/file root))))))

(defn- library-node
  [rel module unit]
  {:id (ids/library-id module)
   :label (kind/tag->label "CompilationUnit")
   :name ids/library-name
   :module module
   :file rel
   :line 1
   :end-line (max 1 (long (or (:lines unit) 1)))
   :exported true
   :test (parse/test-file? rel)
   :tag "CompilationUnit"})

(defn- decl-node
  [rel module d]
  (cond-> {:id (ids/mint module (:parent d) (:name d))
           :label (kind/tag->label (:tag d))
           :name (:name d)
           :module module
           :file rel
           :line (:line d)
           :end-line (:end-line d)
           :exported (boolean (:exported d))
           :test (parse/test-file? rel)
           :tag (:tag d)}
    (:parent d) (assoc :container (:parent d))
    (:supers d) (assoc :supers (:supers d))
    (:name-line d) (assoc :name-line (:name-line d)
                          :name-col (:name-col d)
                          :name-end-col (:name-end-col d))))

(defn- with-parents
  "Give every member node `:parent`, the id of the top-level node in the same
   file whose span covers it."
  [nodes]
  (let [tops (group-by :file (remove :container nodes))]
    (mapv (fn [n]
            (if-not (:container n)
              n
              (if-let [p (->> (get tops (:file n))
                              (filter #(and (not= ids/library-name (:name %))
                                            (<= (:line %) (:line n))
                                            (<= (:end-line n) (:end-line %))))
                              first)]
                (assoc n :parent (:id p) :parent-id (:id p))
                n)))
          nodes)))

(def ^:private internal-keys
  [:container :supers :parent-id])

(defn index-module
  "Index `root`. With `{:probe? true}` answers `{:available? bool}` without
   indexing anything."
  [root opts]
  (let [host (or (:host opts) dartast/host)]
    (if (:probe? opts)
      {:available? (port/available? host)}
      (let [a (port/index-of host (.getAbsolutePath (io/file (str root))))]
        (if (:error a)
          a
          (let [pkg (package-name root)
                ok (remove :error (:files a))
                bad (filter :error (:files a))
                files (mapv (fn [{:keys [file ok]}]
                              {:file file
                               :module (ids/module-of-path file)
                               :unit ok
                               :directives (ast/directives ok)
                               :identifiers (ast/identifiers ok)})
                            ok)
                nodes (->> files
                           (mapcat (fn [{:keys [file module unit]}]
                                     (cons (library-node file module unit)
                                           (map #(decl-node file module %)
                                                (ast/declarations unit)))))
                           vec
                           ids/uniquify
                           with-parents)
                es (edges/edges {:package pkg :files files :nodes nodes})
                tests (count (filter #(parse/test-file? (:file %)) files))]
            {:root (str root)
             :language :dart
             :module pkg
             :packages [(cond-> {:module pkg :dir "" :name pkg
                                 :import-path (str "package:" pkg)
                                 :files (- (count files) tests)
                                 :test-files tests}
                          (seq bad) (assoc :errors (mapv #(str (:file %) ": " (:error %)) bad)))]
             :nodes (mapv #(apply dissoc % internal-keys) nodes)
             :edges es
             :errors (mapv #(str (:file %) ": " (:error %)) bad)
             :stats {:nodes (count nodes)
                     :files (count files)
                     :edges (count es)
                     :errors (count bad)}}))))))
