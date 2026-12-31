(ns hive-shape-dart.addon-test
  "The IAddon mounts the tier into hive-shape's registry and takes back only
   what it put there; the derived vocabulary is fully mapped."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as proto]
            [hive-shape-dart.dart-init :as init]
            [hive-shape-dart.descriptor :as d]
            [hive-shape-dart.policy.kind :as kind]
            [hive-shape-dart.vocab :as vocab]
            [hive-shape.lang.registry :as tiers]))

(deftest mount-registers-and-unmount-retracts
  (let [before (tiers/tier :dart)
        a (init/addon-ctor nil)]
    (try
      (when before (tiers/unregister! :dart))
      (is (:success? (proto/initialize! a {})))
      (is (= d/descriptor (tiers/tier :dart)))
      (is (= :ok (:status (proto/health a))))
      (is (:already-initialized? (proto/initialize! a {})) "idempotent")
      (proto/shutdown! a)
      (is (nil? (tiers/tier :dart)))
      (finally
        (when before (tiers/register! before))))))

(deftest shutdown-leaves-a-tier-somebody-else-installed
  (let [before (tiers/tier :dart)
        a (init/addon-ctor nil)
        other (assoc d/descriptor :extensions #{"dart" "dartx"})]
    (try
      (when before (tiers/unregister! :dart))
      (proto/initialize! a {})
      (tiers/register! other {:replace? true})
      (proto/shutdown! a)
      (is (= other (tiers/tier :dart)) "not ours to remove")
      (finally
        (tiers/unregister! :dart)
        (when before (tiers/register! before))))))

(deftest the-derived-vocabulary-is-present-and-fully-mapped
  (is (seq vocab/declaration-tags) "an absent resource would make the gate below vacuous")
  (is (contains? vocab/unit-members "ClassDeclaration"))
  (is (contains? vocab/class-members "MethodDeclaration"))
  (is (empty? kind/unmapped)
      (str "the analyzer defines declaration kinds this tier cannot name: " kind/unmapped)))

(def kind-words
  "The KIND words a consumer reads an IndexNode `:label` as. carto's polyglot
   row spec maps exactly these and drops a row whose label is anything else,
   so a label that is a declaration's NAME empties the whole index."
  #{"Class" "Type" "Struct" "Interface" "Function" "Method" "Variable"
    "Constant" "Module"})

(deftest every-declaration-tag-labels-as-a-kind-word
  (doseq [t (conj vocab/declaration-tags "CompilationUnit")]
    (is (contains? kind-words (kind/tag->label t)) t)))
