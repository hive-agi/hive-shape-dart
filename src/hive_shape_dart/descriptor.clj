;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.descriptor
  "What hive-shape-dart can do for Dart, published as a VALUE.

   Requires no other namespace of this library, registers nothing, calls
   nothing at load. Entry points are SYMBOLS, not vars: a var would load the
   namespace it points at."
  (:require [hive-shape.lang.schema :as ls]))

(def descriptor
  "hive-shape-dart's tier, as data.

   `:formatter` names dart format as an ORACLE. Over stdin it is a function
   of the source alone; told a file's path it reads that project's page width
   and language version, which `:verify` does when hive-shape passes `:path`.

   `:extent` is read from package:analyzer's AST, so it is exact and covers a
   declaration's doc comment and annotations. Class members are addressable
   declarations of their own.

   `:index` reports `:imports` between libraries, `:defines-method`,
   `:inherits` and `:calls` to top-level functions, each only where exactly
   one visible declaration answers the name. No types are resolved, so a
   receiver call is never an edge.

   `:refs` answers identifier and type-name nodes, so a name in a string or a
   comment is never a site, and states a `:confidence` per site."
  {:language   :dart
   :extensions #{"dart"}
   :comment    {:line "//" :block ["/*" "*/"]}
   :render     {:file 'hive-shape-dart.render/render-file
                :node 'hive-shape-dart.render/render}
   :extent     'hive-shape-dart.edit/decl-extent
   :edit       {:replace-decl      'hive-shape-dart.edit/replace-decl
                :replace-decl-with 'hive-shape-dart.edit/replace-decl-with
                :insert-decl-after 'hive-shape-dart.edit/insert-decl-after
                :delete-decl       'hive-shape-dart.edit/delete-decl}
   :verify     'hive-shape-dart.edit/verify
   :validate   'hive-shape-dart.schema/node?
   :formatter  {:command "dart format" :role :oracle}
   :parse      'hive-shape-dart.parse/parse
   :index      'hive-shape-dart.index/index-module
   :refs       'hive-shape-dart.refs/refs
   :check      'hive-shape-dart.edit/check-module
   :pattern    'hive-shape-dart.rewrite/pattern
   :imports    'hive-shape-dart.imports/edit-imports
   :evidence   {:contract 'hive-shape-dart.evidence/contract
                :lower    'hive-shape-dart.evidence/lower}})

(defn valid-descriptor?
  "True iff `d` conforms to hive-shape's LangTier."
  [d]
  (ls/valid-tier? d))

(defn entry-symbols
  "Every symbol `d` names, in one flat vector. Pure."
  [d]
  (ls/entry-symbols d))
