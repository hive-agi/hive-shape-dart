(ns hive-shape-dart.calc-test
  "The pure calculations, over hand-built data in the helper's own shape, so
   nothing here needs dart. Golden cases plus properties over the id and line
   algebra."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-dart.calc.edges :as edges]
            [hive-shape-dart.calc.evidence :as ev]
            [hive-shape-dart.calc.ids :as ids]
            [hive-shape-dart.calc.lines :as lines]
            [hive-shape-dart.rewrite :as rewrite]))

;; =============================================================================
;; Ids
;; =============================================================================

(def gen-ident
  (gen/fmap (fn [[c cs]] (apply str c cs))
            (gen/tuple (gen/elements (seq "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_"))
                       (gen/vector (gen/elements (seq "abcdefghijklmnopqrstuvwxyz0123456789_")) 0 8))))

(def gen-module
  (gen/fmap #(str/join "." %) (gen/vector gen-ident 1 4)))

(defspec an-id-reads-back-as-what-minted-it 200
  (prop/for-all [m gen-module c (gen/one-of [(gen/return nil) gen-ident]) n gen-ident]
    (= {:module m :container c :name n} (ids/parse (ids/mint m c n)))))

(defspec uniquify-leaves-no-shared-id 200
  (prop/for-all [ids* (gen/vector (gen/elements ["a/x" "a/y" "b/x"]) 0 12)]
    (ids/unique? (ids/uniquify (mapv (fn [i] {:id i}) ids*)))))

(deftest module-of-path-drops-the-extension-and-dots-the-path
  (is (= "lib.src.store" (ids/module-of-path "lib/src/store.dart")))
  (is (= "lib.src.store.g" (ids/module-of-path "lib/src/store.g.dart")))
  (is (= "lib.src.store/library" (ids/library-id "lib.src.store"))))

(deftest a-duplicate-ordinal-parses-away
  (is (= {:module "m" :container "C" :name "f"} (ids/parse "m/C.f~2")))
  (is (nil? (ids/parse "no-separator"))))

;; =============================================================================
;; Lines
;; =============================================================================

(defspec splice-with-its-own-slice-is-identity 200
  (prop/for-all [ls (gen/vector (gen/elements ["" "a" "  b" "c;"]) 1 10)
                 i gen/nat j gen/nat]
    (let [s (str (str/join "\n" ls) "\n")
          n (lines/line-count s)
          a (inc (mod i n))
          b (+ a (mod j (inc (- n a))))]
      (= s (lines/splice s a b (lines/slice s a b))))))

(deftest line-count-ignores-the-final-newline
  (is (= 2 (lines/line-count "a\nb\n")))
  (is (= 2 (lines/line-count "a\nb"))))

(deftest with-separator-widens-over-one-side-only
  (let [s "a\n\nb\n\nc\n"]
    (is (= [3 4] (lines/with-separator s 3 3)) "forward first")
    (is (= [4 5] (lines/with-separator s 5 5)) "backward when nothing follows")))

;; =============================================================================
;; Evidence
;; =============================================================================

(defn- t [name & args] {:tag "NamedType" :name name :args (vec args) :nullable false :spelling name})
(defn- p [name type] {:name name :type type :kind "positional"})
(defn- id [n] {:t "id" :name n})
(defn- bin [op l r] {:t "binary" :op op :l l :r r})

(deftest type-schema-over-hand-built-types
  (is (= [:int []] (ev/type-schema (t "int"))))
  (is (= [[:vector :string] []] (ev/type-schema (t "List" (t "String")))))
  (is (= [[:map-of :string :int] []] (ev/type-schema (t "Map" (t "String") (t "int")))))
  (is (= [[:maybe :int] []] (ev/type-schema (assoc (t "int") :nullable true :spelling "int?"))))
  (is (= [:any ["num"]] (ev/type-schema (t "num"))) "num is int | double and is NAMED, not widened")
  (is (= [:any ["(inferred)"]] (ev/type-schema nil))))

(deftest contract-and-lowering-of-add
  (let [f {:returnType (t "int") :params [(p "a" (t "int")) (p "b" (t "int"))]
           :body (bin "+" (id "a") (id "b"))}]
    (is (= {:schema [:=> [:cat :int :int] :int] :unmapped [] :arity 2} (ev/contract-of f)))
    (is (= {:name 'add :params '[a b] :body '(+ a b)} (ev/lowering-of "add" f)))))

(deftest the-fragment-and-its-named-refusals
  (let [lower (fn [body] (ev/lowering-of "f" {:params [(p "n" (t "int"))] :body body}))]
    (is (= '(quot n 2) (:body (lower (bin "~/" (id "n") {:t "int" :v 2})))))
    (is (= '(if (< n 2) n (f (- n 1)))
           (:body (lower {:t "cond" :c (bin "<" (id "n") {:t "int" :v 2}) :a (id "n")
                          :b {:t "call" :fn "f" :args [(bin "-" (id "n") {:t "int" :v 1})]}}))))
    (is (= "helper" (:construct (lower {:t "call" :fn "helper" :args []}))))
    (is (= "StringInterpolation" (:construct (lower {:t "unsupported" :what "StringInterpolation"}))))
    (is (= "prefix -" (:construct (lower {:t "prefix" :op "-" :e (id "n")}))))
    (is (= :unsupported-construct
           (:error (ev/lowering-of "f" {:params [{:name "n" :kind "named"}] :body (id "n")}))))))

(deftest a-named-parameter-is-reported-in-unmapped
  (is (= ["named parameter n"]
         (:unmapped (ev/contract-of {:returnType (t "int")
                                     :params [{:name "n" :type (t "int") :kind "named"}]})))))

;; =============================================================================
;; Edges
;; =============================================================================

(deftest a-uri-resolves-only-inside-the-package
  (is (= "lib/src/util.dart" (edges/resolve-uri "pkg" "lib/src/a.dart" "util.dart")))
  (is (= "lib/x.dart" (edges/resolve-uri "pkg" "bin/main.dart" "package:pkg/x.dart")))
  (is (nil? (edges/resolve-uri "pkg" "lib/a.dart" "package:other/x.dart")))
  (is (nil? (edges/resolve-uri "pkg" "lib/a.dart" "dart:async")))
  (is (nil? (edges/resolve-uri "pkg" "lib/a.dart" "../../outside.dart"))))

(deftest a-call-edge-needs-exactly-one-visible-function
  (let [node (fn [file id nm tag line end] {:id id :name nm :file file :tag tag :line line :end-line end})
        nodes [(node "lib/a.dart" "lib.a/caller" "caller" "FunctionDeclaration" 1 3)
               (node "lib/b.dart" "lib.b/helper" "helper" "FunctionDeclaration" 1 1)
               (node "lib/c.dart" "lib.c/helper" "helper" "FunctionDeclaration" 1 1)]
        file (fn [imports] {:file "lib/a.dart" :module "lib.a"
                            :directives (mapv (fn [u] {:tag "ImportDirective" :uri u :line 1}) imports)
                            :identifiers [{:name "helper" :line 2 :col 3 :end-col 9}]})
        calls (fn [imports] (filter #(= :calls (:rel %))
                                    (edges/edges {:package "pkg" :files [(file imports)] :nodes nodes})))]
    (is (= ["lib.b/helper"] (map :to (calls ["b.dart"]))))
    (is (empty? (calls ["b.dart" "c.dart"])) "two visible candidates: no guess")
    (is (empty? (calls [])) "nothing visible: no guess")))

;; =============================================================================
;; Pattern
;; =============================================================================

(deftest a-pattern-reads-its-holes-and-its-role
  (is (= #{:x :y} (:holes (rewrite/pattern "__x + __y" nil))))
  (is (= :expr (:role (rewrite/pattern "__x + 1" nil))))
  (is (= :stmt (:role (rewrite/pattern "return __x;" nil))))
  (is (= :decl (:role (rewrite/pattern "int __f(int a) => a;" nil))))
  (is (= :decl (:role (rewrite/pattern "class __C {}" nil))))
  (is (= :pattern/blank (:error (rewrite/pattern "  " nil)))))
