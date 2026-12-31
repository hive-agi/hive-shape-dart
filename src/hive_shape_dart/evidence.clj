;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.evidence
  "The tier's `:evidence` entry: what a declaration's TYPES and BODY are.

   `contract` answers the signature as ONE malli function schema, `lower`
   answers the body in the kernel surface. The tier states facts;
   `hive-shape.lang.evidence` judges provability and lifts.

   A declaration this tier's `:parse` produced carries `:fn`, the helper's
   signature and body data, so nothing is re-parsed. A declaration without it
   is re-read from its `:src`; a member is wrapped in a class body first,
   because a method is not a compilation unit."
  (:require [hive-shape-dart.boundary.dartast :as dartast]
            [hive-shape-dart.calc.ast :as ast]
            [hive-shape-dart.calc.evidence :as calc]
            [hive-shape-dart.port :as port]))

(def ^:private function-tags
  #{"FunctionDeclaration" "MethodDeclaration"})

(defn- fn-data
  "The helper's `:fn` map for `decl`, or nil."
  [decl opts]
  (or (:fn decl)
      (when-let [src (:src decl)]
        (let [host (or (:host opts) dartast/host)
              member? (some? (:parent decl))
              unit (port/ast-of host (if member? (str "class Evidence {\n" src "\n}\n") src))]
          (when-not (:error unit)
            (->> (ast/declarations unit)
                 (filter #(= (:name decl) (:name %)))
                 (keep :fn)
                 first))))))

(defn contract
  "`decl`'s signature as ONE malli function schema, or nil when it is not a
   function. `:unmapped` names every Dart spelling that became `:any`."
  ([decl] (contract decl nil))
  ([decl opts]
   (when (contains? function-tags (:tag decl))
     (if-let [f (fn-data decl opts)]
       (calc/contract-of f)
       {:error :no-ast}))))

(defn lower
  "`decl`'s body in the kernel surface, or `{:error ...}`."
  ([decl] (lower decl nil))
  ([decl opts]
   (if-let [f (fn-data decl opts)]
     (calc/lowering-of (:name decl) f)
     {:error :no-ast})))
