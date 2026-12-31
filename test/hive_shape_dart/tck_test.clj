(ns hive-shape-dart.tck-test
  "Conformance against hive-shape's TCK, the oracle law, and the index and
   refs answers measured on the golden package.

   Tests marked `^:toolchain` need dart. Without it they report as
   passing-unmeasured and say so: a missing SDK is not a failing tier."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-dart.boundary.dart :as dart]
            [hive-shape-dart.boundary.dartast :as dartast]
            [hive-shape-dart.boundary.dartformat :as dartformat]
            [hive-shape-dart.calc.ids :as ids]
            [hive-shape-dart.descriptor :as d]
            [hive-shape-dart.edit :as edit]
            [hive-shape-dart.imports :as imports]
            [hive-shape-dart.index :as index]
            [hive-shape-dart.parse :as parse]
            [hive-shape-dart.policy.oracle :as oracle]
            [hive-shape-dart.port]
            [hive-shape-dart.refs :as refs]
            [hive-shape-dart.render :as render]
            [hive-shape.lang.tck :as tck]))

(def golden-root "test/golden/dartmod")

(def clean-source
  "dart-format-clean. `greet`, LAST so the line-addressed laws keep their
   lines, is the declaration the evidence laws refuse: `String` maps but an
   interpolated string has no kernel head."
  (str "import 'dart:math';\n"
       "\n"
       "/// Adds.\n"
       "int add(int a, int b) => a + b;\n"
       "\n"
       "int sub(int a, int b) {\n"
       "  return a - b;\n"
       "}\n"
       "\n"
       "String greet(String name) => 'hi $name';\n"))

(defn ast? [] (parse/available?))
(defn fmt? [] (dartformat/available?))

(defn- unmeasured
  "What a `^:toolchain` test reports when it could not run. It passes and says
   `why`, unless HIVE_SHAPE_DART_REQUIRE_TOOLCHAIN is set, as CI sets it: there
   a test that measured nothing is a failure, and it names what refused."
  [why]
  (if (System/getenv "HIVE_SHAPE_DART_REQUIRE_TOOLCHAIN")
    (is false (str why "; dart: " (pr-str (dart/resolution))
                   ", helper: " (pr-str (dartast/executable))))
    (is true why)))

(def fixture
  (let [decls (when (ast?) (:decls (parse/parse clean-source)))
        decl (fn [n] (first (filter #(= n (:name %)) decls)))]
    (merge {:source clean-source
            :decl-line 3
            :new-text "int mul(int a, int b) => a * b;"
            :absent-import "package:definitely_not/there.dart"
            :root golden-root
            :ref-id "lib.src.util/normalize"}
           (when-let [x (decl "add")] {:provable-decl x})
           (when-let [x (decl "greet")] {:unprovable-decl x}))))

;; =============================================================================
;; The descriptor
;; =============================================================================

(deftest the-descriptor-conforms-to-hive-shapes-schema
  (is (d/valid-descriptor? d/descriptor))
  (is (= 17 (count (d/entry-symbols d/descriptor)))
      "every entry point hive-shape publishes is named, the two evidence entries included"))

(deftest the-descriptor-claims-dart-and-both-comment-forms
  (is (= #{"dart"} (:extensions d/descriptor)))
  (is (= "//" (get-in d/descriptor [:comment :line])))
  (is (= ["/*" "*/"] (get-in d/descriptor [:comment :block]))))

(deftest the-descriptor-rung-conforms-without-a-toolchain
  (let [r (tck/conform d/descriptor)]
    (is (= 6 (get-in r [:rungs :rung/descriptor :passed]))
        (str (vec (tck/explain r))))))

;; =============================================================================
;; Conformance
;; =============================================================================

(deftest ^:toolchain the-tier-conforms-at-all-three-rungs
  (if-not (and (ast?) (fmt?))
    (unmeasured "toolchain absent; conformance was not measured")
    (let [r (tck/conform d/descriptor fixture)]
      (is (empty? (:skips r))
          (str "a skipped law is not a passed law: " (mapv :law (:skips r))))
      (is (= 35 (count (:runs r))) "every published law ran, the six evidence laws included")
      (is (:ok r) (str/join "\n" (tck/explain r)))
      (doseq [[rung t] (:rungs r)]
        (is (zero? (:failed t)) (str rung " had failures"))
        (is (zero? (:skipped t)) (str rung " had skips"))
        (is (pos? (:ran t)) (str rung " ran nothing"))))))

;; =============================================================================
;; The oracle
;; =============================================================================

(deftest the-formatter-is-never-consulted-for-a-render
  (is (= "int f() => 1;" (render/render {:kind :dart/fn :src "int f() => 1;"})))
  (is (= clean-source (render/render-file {:kind :dart/file :src clean-source}))))

(deftest verify-answers-the-source-when-the-oracle-changes-nothing
  (binding [edit/*formatter* (dartformat/identity-oracle)]
    (is (= clean-source (edit/verify clean-source)))))

(deftest an-edit-refuses-when-the-input-was-already-dirty
  (binding [edit/*ast-source* (reify hive-shape-dart.port/IAstSource
                                (available? [_] true)
                                (ast-of [_ _]
                                  {:declarations [{:tag "FunctionDeclaration" :name "add"
                                                   :line 3 :endLine 4}]})
                                (index-of [_ _] {:files []}))
            edit/*formatter* (reify hive-shape-dart.port/IFormatter
                               (formatter-available? [_] true)
                               (format-source [_ s _] {:source (str s "\n")}))]
    (is (= :input-not-formatted (:error (edit/delete-decl clean-source 3))))))

(deftest an-edit-without-a-toolchain-is-refused-never-passed-unchecked
  (let [no-dart "/nonexistent/dart"
        edits {"replace" #(edit/replace-decl clean-source 3 "int add(int a, int b) => b + a;")
               "delete" #(edit/delete-decl clean-source 3)
               "insert" #(edit/insert-decl-after clean-source 3 "int mul(int a, int b) => a * b;")}
        parsed (reify hive-shape-dart.port/IAstSource
                 (available? [_] true)
                 (ast-of [_ _]
                   {:declarations [{:tag "FunctionDeclaration" :name "add"
                                    :line 3 :endLine 4}]})
                 (index-of [_ _] {:files []}))]
    (doseq [[label f] edits]
      (testing label
        (binding [dart/*command* no-dart]
          (is (= :dart/no-toolchain (:error (f))) "neither the parser nor the formatter"))
        (binding [dart/*command* no-dart
                  edit/*ast-source* parsed]
          (is (= :dart/no-toolchain (:error (f))) "a parser, but no formatter to check the edit"))))))

(deftest ^:toolchain the-render-law-holds
  (if-not (fmt?)
    (unmeasured "dart format absent; the law was not measured")
    (is (:ok (oracle/law-holds? dartformat/oracle "int f( ){return 1;}\n")))))

(deftest ^:toolchain stdin-formatting-reads-no-project-configuration
  (if-not (fmt?)
    (unmeasured "dart format absent; not measured")
    (let [a (dartformat/format-source clean-source)
          b (dartformat/format-source clean-source)]
      (is (= (:source a) (:source b)))
      (is (= clean-source (:source a)) "a clean source is its own formatting"))))

(deftest ^:toolchain a-path-makes-the-projects-page-width-govern
  (if-not (fmt?)
    (unmeasured "dart format absent; not measured")
    (let [dir (doto (java.io.File/createTempFile "dartfmt" "") .delete .mkdirs)
          _ (spit (java.io.File. dir "analysis_options.yaml") "formatter:\n  page_width: 40\n")
          _ (spit (java.io.File. dir "pubspec.yaml") "name: probe\nenvironment:\n  sdk: ^3.0.0\n")
          src "int add(int alpha, int beta, int gamma) => alpha + beta;\n"
          plain (dartformat/format-source src)
          told (dartformat/format-source src {:path (str dir "/lib/a.dart")})]
      (is (= src (:source plain)) "without a path the default width fits it on one line")
      (is (not= src (:source told)) "with the path, the project's 40 columns wrap it"))))

(deftest ^:toolchain edits-land-and-still-verify
  (if-not (and (ast?) (fmt?))
    (unmeasured "toolchain absent; not measured")
    (let [rep (edit/replace-decl clean-source 3 "int add(int a, int b) => b + a;")
          del (edit/delete-decl clean-source 6)
          ins (edit/insert-decl-after clean-source 3 "int mul(int a, int b) => a * b;")]
      (is (str/includes? (:source rep) "b + a"))
      (is (not (str/includes? (:source del) "a - b")))
      (is (str/includes? (:source ins) "a * b"))
      (doseq [[label a] [["replace" rep] ["delete" del] ["insert" ins]]]
        (is (nil? (:error a)) (str label " produced source the oracle refuses: " (pr-str a)))))))

(deftest ^:toolchain a-member-is-addressable-and-an-insert-takes-its-indentation
  (if-not (and (ast?) (fmt?))
    (unmeasured "toolchain absent; not measured")
    (let [src "class A {\n  int x = 1;\n\n  int y() => x;\n}\n"]
      (is (= {:start-line 4 :end-line 4} (edit/decl-extent src 4))
          "a method is its own declaration, not the whole class")
      (is (= {:start-line 1 :end-line 5} (edit/decl-extent src 1)))
      (let [a (edit/insert-decl-after src 4 "int z() => x + 1;")]
        (is (nil? (:error a)) (pr-str a))
        (is (str/includes? (:source a) "\n  int z() => x + 1;\n")
            "flush-left text is indented to the anchor member")))))

(deftest ^:toolchain the-extent-covers-the-doc-comment
  (if-not (ast?)
    (unmeasured "helper unavailable; not measured")
    (do (is (= {:start-line 3 :end-line 4} (edit/decl-extent clean-source 3)))
        (is (= {:start-line 3 :end-line 4} (edit/decl-extent clean-source 4))
            "the name's own line resolves to the whole declaration")
        (is (= :extent/out-of-range (:error (edit/decl-extent clean-source 99)))))))

;; =============================================================================
;; The golden package
;; =============================================================================

(defn- golden [] (index/index-module golden-root nil))

(deftest ^:toolchain every-indexed-id-is-unique-and-members-have-parents
  (if-not (ast?)
    (unmeasured "helper unavailable; not measured")
    (let [i (golden)
          by-id (into {} (map (juxt :id identity)) (:nodes i))]
      (is (pos? (count (:nodes i))) "a vacuous index would make this meaningless")
      (is (ids/unique? (:nodes i)))
      (is (= "lib.src.memory_store/MemoryStore"
             (:parent (by-id "lib.src.memory_store/MemoryStore.save")))))))

(deftest ^:toolchain index-labels-are-kinds-not-names
  (if-not (ast?)
    (unmeasured "helper unavailable; not measured")
    (let [by-id (into {} (map (juxt :id identity)) (:nodes (golden)))]
      (is (= "Class" (:label (by-id "lib.src.memory_store/MemoryStore"))))
      (is (= "Method" (:label (by-id "lib.src.memory_store/MemoryStore.save"))))
      (is (= "Function" (:label (by-id "lib.src.util/normalize"))))
      (is (= "Module" (:label (by-id "lib.src.util/library")))))))

(deftest ^:toolchain a-member-name-in-two-classes-gets-two-ids
  (if-not (ast?)
    (unmeasured "helper unavailable; not measured")
    (let [saves (->> (:nodes (golden)) (filter #(= "save" (:name %))) (map :id) set)]
      (is (= #{"lib.src.store/Store.save" "lib.src.memory_store/MemoryStore.save"} saves)))))

(deftest ^:toolchain the-edges-say-what-the-syntax-states
  (if-not (ast?)
    (unmeasured "helper unavailable; not measured")
    (let [es (set (map #(select-keys % [:from :to :rel]) (:edges (golden))))]
      (is (contains? es {:from "lib.src.memory_store/library" :to "lib.src.util/library" :rel :imports}))
      (is (contains? es {:from "bin.main/library" :to "lib.dartmod/library" :rel :imports})
          "a package:<self>/ URI resolves under lib/")
      (is (contains? es {:from "lib.src.memory_store/MemoryStore" :to "lib.src.store/Store" :rel :inherits}))
      (is (contains? es {:from "lib.src.memory_store/MemoryStore.save" :to "lib.src.util/normalize" :rel :calls}))
      (is (contains? es {:from "lib.src.memory_store/MemoryStore" :to "lib.src.memory_store/MemoryStore.save" :rel :defines-method}))
      (is (not-any? #(and (= :calls (:rel %)) (str/ends-with? (:to %) "/save")) es)
          "a receiver call `s.save()` is never an edge: no types are resolved"))))

(deftest ^:toolchain refs-finds-one-definition-and-no-string-or-comment
  (if-not (ast?)
    (unmeasured "helper unavailable; not measured")
    (let [a (refs/refs golden-root "lib.src.util/normalize" nil)
          defs (filter (comp #{:def} :kind) (:sites a))]
      (is (= 1 (count defs)))
      (is (= "lib/src/util.dart" (:file (first defs))))
      (is (= 2 (count (remove (comp #{:def} :kind) (:sites a))))
          "two calls in memory_store; the string and the doc comments are not sites")
      (is (every? #(= refs/likely (:confidence %)) (remove (comp #{:def} :kind) (:sites a)))
          "memory_store imports util, so each use is likely"))))

;; =============================================================================
;; Imports
;; =============================================================================

(deftest an-empty-import-edit-is-the-identity
  (is (= clean-source (:ok (imports/edit-imports clean-source {})))))

(deftest import-ops-are-refused-by-hive-shapes-schema
  (is (= :imports/not-import-ops (:error (imports/edit-imports "" {:nonsense true})))))

(deftest an-added-import-follows-the-last-one
  (let [a (:ok (imports/edit-imports clean-source {:add ["dart:async"]}))]
    (is (str/starts-with? a "import 'dart:math';\nimport 'dart:async';\n\n"))))

(deftest removing-drops-a-wrapped-directive-whole
  (let [src "import 'a.dart'\n    show x, y;\nimport 'b.dart';\n\nint f() => 1;\n"]
    (is (= "import 'b.dart';\n\nint f() => 1;\n"
           (:ok (imports/edit-imports src {:remove ["a.dart"]}))))))

(deftest an-import-into-a-file-with-none-goes-first
  (is (= "import 'dart:io';\n\nint f() => 1;\n"
         (:ok (imports/edit-imports "int f() => 1;\n" {:add ["dart:io"]})))))
