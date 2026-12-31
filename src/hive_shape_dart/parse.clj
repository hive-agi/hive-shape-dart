;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.parse
  "Dart source text -> node. The inverse of `hive-shape-dart.render`.

   Answers where dart can build and run the analyzer helper. A runtime
   condition, not a capability claim: the descriptor names this entry
   unconditionally and `available?` is the probe."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-dart.boundary.dartast :as dartast]
            [hive-shape-dart.calc.ast :as ast]
            [hive-shape-dart.calc.ids :as ids]
            [hive-shape-dart.calc.lines :as lines]
            [hive-shape-dart.policy.kind :as kind]
            [hive-shape-dart.port :as port]))

(defn available?
  "True iff a Dart AST can be read right now. Never throws."
  ([] (available? dartast/host))
  ([host] (port/available? host)))

(defn package-root
  "The nearest directory at or above `path`'s own that holds a pubspec.yaml,
   or nil."
  [path]
  (loop [d (some-> (io/file (str path)) .getAbsoluteFile .getParentFile)]
    (when d
      (if (.isFile (io/file d "pubspec.yaml")) d (recur (.getParentFile d))))))

(defn module-of-file
  "The module id of the Dart file at `path`: its path under the package root,
   or its bare name when it belongs to no package."
  [path]
  (let [f (.getAbsoluteFile (io/file (str path)))]
    (ids/module-of-path
     (if-let [root (package-root f)]
       (str (.relativize (.toPath root) (.toPath f)))
       (.getName f)))))

(defn test-file?
  "True for a file under `test/` or named `*_test.dart`."
  [rel]
  (let [s (str rel)]
    (boolean (or (str/starts-with? s "test/") (str/ends-with? s "_test.dart")))))

(defn promote-decl
  "One helper declaration row -> a node. `:src` is the declaration's exact
   bytes, so the node renders back to what it came from."
  [source module d]
  (cond-> {:id (ids/mint module (:parent d) (:name d))
           :kind (kind/tag->kind (:tag d))
           :tag (str (:tag d))
           :name (str (:name d))
           :module (str module)
           :src (lines/slice source (:line d) (:end-line d))
           :line (:line d)
           :end-line (:end-line d)
           :exported (boolean (:exported d))
           :test false}
    (:parent d) (assoc :parent (:parent d))
    (:name-line d) (assoc :name-line (:name-line d)
                          :name-col (:name-col d)
                          :name-end-col (:name-end-col d))
    (:fn d) (assoc :fn (:fn d))))

(defn parse
  "Dart source -> the file node, or a map carrying `:error`.

   `opts` may carry `:host`, and `:path`, the file the source belongs to, from
   which the module id is derived; without one the module is empty. A parse
   failure is a VALUE: bad input is the normal case for a parser."
  ([source] (parse source nil))
  ([source opts]
   (let [host (or (:host opts) dartast/host)
         a (port/ast-of host source)]
     (if (:error a)
       a
       (let [module (if-let [p (:path opts)] (module-of-file p) "")]
         {:kind :dart/file
          :src source
          :module module
          :imports (ast/imports a)
          :tree a
          :decls (ids/uniquify
                  (mapv #(promote-decl source module %) (ast/declarations a)))})))))
