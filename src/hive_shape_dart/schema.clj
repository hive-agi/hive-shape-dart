;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.schema
  "The tier's DOMAIN: its value objects, as malli schemas.

   `:kind` is CLOSED (this tier's vocabulary) and `:tag` is OPEN (the
   analyzer's, which grows when it does). Every Decl carries `:src`, its own
   exact bytes, doc comment and annotations included."
  (:require [hive-shape-dart.policy.kind :as kind]
            [malli.core :as m]))

(def Kind
  (into [:enum :dart/unknown] (sort kind/kinds)))

(def Tag
  "An analyzer AST interface name. Open, because the analyzer grows."
  [:string {:min 1}])

(def Extent
  "A declaration's span, 1-based and inclusive at both ends."
  [:map {:closed true}
   [:start-line pos-int?]
   [:end-line pos-int?]])

(def Decl
  [:map
   [:id :string]
   [:kind Kind]
   [:tag Tag]
   [:name :string]
   [:module :string]
   [:src :string]
   [:line pos-int?]
   [:end-line pos-int?]
   [:exported :boolean]
   [:test :boolean]
   [:parent {:optional true} :string]
   [:name-line {:optional true} pos-int?]
   [:name-col {:optional true} pos-int?]
   [:name-end-col {:optional true} pos-int?]
   [:fn {:optional true} :map]])

(def Node
  "What `:validate` admits: a Decl, or a whole file."
  [:or
   Decl
   [:map
    [:kind [:= :dart/file]]
    [:src :string]
    [:module {:optional true} [:maybe :string]]
    [:decls {:optional true} [:sequential Decl]]]])

(def Site
  "One occurrence of a name, as `refs` answers it. `:target` is the qualifier
   the source wrote (`store` in `store.save`), evidence rather than
   resolution."
  [:map
   [:file :string]
   [:line pos-int?]
   [:col pos-int?]
   [:end-col pos-int?]
   [:kind [:enum :def :use]]
   [:text {:optional true} :string]
   [:target {:optional true} [:maybe :string]]
   [:confidence {:optional true} number?]])

(defn node?
  "True iff `x` is a Node. The descriptor's `:validate` entry. Never throws."
  [x]
  (try (m/validate Node x) (catch Exception _ false)))

(defn decl? [x] (try (m/validate Decl x) (catch Exception _ false)))
(defn extent? [x] (try (m/validate Extent x) (catch Exception _ false)))
(defn site? [x] (try (m/validate Site x) (catch Exception _ false)))
