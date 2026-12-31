(ns derive-vocab
  "Regenerate `resources/hive_shape_dart/node-tags.edn` from package:analyzer's
   own AST interfaces.

   The helper's `vocab` mode reads `lib/src/dart/ast/ast.dart` of the analyzer
   version `resources/dartast/pubspec.lock` pins, and answers every class with
   its direct supertypes. This namespace closes that graph under the two
   declaration roots and writes the result.

       (require 'derive-vocab :reload)
       (derive-vocab/derive!)"
  (:require [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [clojure.set :as set]
            [hive-shape-dart.boundary.dartast :as dartast]
            [clojure.string :as str]))

(def roots
  {:unit-members "CompilationUnitMember"
   :class-members "ClassMember"})

(defn pinned-analyzer
  "The analyzer version the helper's pubspec.lock pins."
  []
  (some->> (io/resource "dartast/pubspec.lock") slurp
           (re-find #"(?m)^  analyzer:\n(?:    .*\n)*?    version: \"([^\"]+)\"")
           second))

(defn ast-file
  "The analyzer's AST interface file in the pub cache."
  [version]
  (let [cache (or (System/getenv "PUB_CACHE")
                  (str (System/getProperty "user.home") "/.pub-cache"))]
    (io/file cache "hosted" "pub.dev" (str "analyzer-" version)
             "lib" "src" "dart" "ast" "ast.dart")))

(defn descendants-of
  "Every class in `classes` ({name [super ...]}) that reaches `root` through
   its supertypes, `root` excluded."
  [classes root]
  (loop [found #{} frontier #{root}]
    (let [next (into #{}
                     (comp (filter (fn [[_ sups]] (some frontier sups)))
                           (map key)
                           (remove found))
                     classes)]
      (if (empty? next)
        found
        (recur (into found next) next)))))

(defn leaves
  "The members of `tags` no other member of `tags` names as a supertype."
  [classes tags]
  (let [refined (into #{} (mapcat #(get classes %)) tags)]
    (set/difference tags refined)))

(defn derive!
  "Regenerate the resource. Answers a summary, or the helper's error.

   `*Impl` classes are dropped: they are the analyzer's implementations of
   the interfaces, and the helper strips the suffix from every runtime tag."
  []
  (let [v (pinned-analyzer)
        f (ast-file v)
        a (dartast/vocab-of (.getAbsolutePath f))]
    (if (:error a)
      a
      (let [classes (into {}
                          (comp (map (fn [[k sups]] [(name k) (vec sups)]))
                                (remove (fn [[k _]] (str/ends-with? k "Impl"))))
                          (:classes a))
            unit (descendants-of classes (:unit-members roots))
            member (descendants-of classes (:class-members roots))
            out {:source (str "package:analyzer " v " lib/src/dart/ast/ast.dart")
                 :package (str "analyzer " v)
                 :classes (count classes)
                 :unit-members (into (sorted-set) unit)
                 :class-members (into (sorted-set) member)
                 :leaf-tags (into (sorted-set) (leaves classes (set/union unit member)))}
            target (io/file "resources" "hive_shape_dart" "node-tags.edn")]
        (io/make-parents target)
        (spit target (with-out-str (pp/pprint out)))
        (select-keys out [:package :classes :leaf-tags])))))
