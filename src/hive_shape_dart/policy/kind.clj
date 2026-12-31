;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.policy.kind
  "analyzer tag -> the tier's kind. A POLICY: pure, but it encodes a choice.

   Kinds are the tier's vocabulary, tags are the analyzer's; this is the one
   place the two meet. `unmapped` is the gate against the derived universe:
   empty means every concrete declaration interface the analyzer defines has
   a kind here. An unknown tag answers `:dart/unknown`, never nil."
  (:require [hive-shape-dart.vocab :as vocab]))

(def ^:private by-tag
  {"ClassDeclaration" :dart/class
   "MixinDeclaration" :dart/mixin
   "EnumDeclaration" :dart/enum
   "ExtensionDeclaration" :dart/extension
   "ExtensionTypeDeclaration" :dart/extension-type
   "FunctionDeclaration" :dart/fn
   "TopLevelVariableDeclaration" :dart/var
   "GenericTypeAlias" :dart/typedef
   "FunctionTypeAlias" :dart/typedef
   "ClassTypeAlias" :dart/class-alias
   "MethodDeclaration" :dart/method
   "FieldDeclaration" :dart/field
   "ConstructorDeclaration" :dart/constructor
   "PrimaryConstructorBody" :dart/primary-constructor-body})

(defn tag->kind
  "An analyzer interface name -> the tier's kind, or `:dart/unknown`."
  [tag]
  (get by-tag (str tag) :dart/unknown))

(def kinds
  "Every kind this policy can produce, excluding `:dart/unknown`."
  (set (vals by-tag)))

(def unmapped
  "Concrete declaration tags the analyzer defines that this policy does not
   map."
  (into (sorted-set)
        (remove #(not= :dart/unknown (tag->kind %)))
        vocab/declaration-tags))

(def member-kinds
  "Kinds that live inside a class-like body rather than at file scope."
  #{:dart/method :dart/field :dart/constructor :dart/primary-constructor-body})

(def ^:private label-by-tag
  {"ClassDeclaration" "Class"
   "ClassTypeAlias" "Class"
   "MixinDeclaration" "Class"
   "EnumDeclaration" "Type"
   "ExtensionDeclaration" "Type"
   "ExtensionTypeDeclaration" "Type"
   "GenericTypeAlias" "Type"
   "FunctionTypeAlias" "Type"
   "FunctionDeclaration" "Function"
   "TopLevelVariableDeclaration" "Variable"
   "FieldDeclaration" "Variable"
   "MethodDeclaration" "Method"
   "ConstructorDeclaration" "Method"
   "PrimaryConstructorBody" "Method"
   "CompilationUnit" "Module"})

(defn tag->label
  "An analyzer tag -> the IndexNode `:label`, the KIND word a consumer maps
   onto its own vocabulary (Class, Type, Function, Variable, Method, Module).
   An unknown tag answers \"Variable\" rather than nil, because a node with no
   label is dropped by the consumer instead of being reported."
  [tag]
  (get label-by-tag (str tag) "Variable"))
