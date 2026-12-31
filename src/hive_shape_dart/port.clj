;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.port
  "The tier's ports. Protocols only, no requires, so load order cannot break.

   TWO. `dart format` over stdin is a function of the source alone; told a
   path with `--stdin-name` it also reads that project's
   `analysis_options.yaml` and language version. Dart resolves those facts
   itself from the path, so the path rides in `opts` and no third port holds
   project facts on this side.")

(defprotocol IAstSource
  "Dart SOURCE TEXT -> the package:analyzer tree as data."
  (available? [host]
    "True iff this host can answer right now. Never throws.")
  (ast-of [host source]
    "Dart source -> one compilation unit as data, or a map carrying `:error`.
     A parse failure is a value, not an exception.")
  (index-of [host root]
    "Every .dart file under `root` -> `{:files [{:file rel :ok unit} | {:file
     rel :error msg}]}`, or a map carrying `:error`. One process for the whole
     root, so indexing a package does not pay a start-up per file."))

(defprotocol IFormatter
  "The formatter, as an ORACLE. Cleanliness is DERIVED from `format-source`,
   never asked separately, so the two cannot disagree."
  (formatter-available? [fmt]
    "True iff the formatter can run right now. Never throws.")
  (format-source [fmt source opts]
    "Dart source -> `{:source formatted}`, or `{:error ...}`. `opts` may carry
     `:path`, the file the source belongs to, so the formatter can read that
     project's page width and language version."))
