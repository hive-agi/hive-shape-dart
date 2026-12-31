;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.boundary.dart
  "Where the `dart` executable is. The ONLY namespace that knows.

   Resolved through hive-shape's toolchain ladder: a bound `*command*`, then
   config.edn `[:formatters :dart :binary]`, then `HIVE_SHAPE_DART`, then the
   deriver below, then PATH. One executable serves both the analyzer helper
   and the formatter, because `dart format` ships inside the SDK."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [hive-shape.lang.toolchain :as toolchain]))

(def ^:const env-var "HIVE_SHAPE_DART")

(def ^:const tool :dart)

(def ^:dynamic *command*
  "An explicit dart path, outranking config.edn, the env var and PATH."
  nil)

(defn- sdk-candidates
  "Where an SDK install puts `dart` when it is not on PATH: a Flutter
   checkout, a standalone SDK, a Debian package, an fvm default."
  []
  (let [home (System/getProperty "user.home")
        env #(some-> (System/getenv %) (str "/bin/dart"))]
    [(env "DART_SDK")
     (env "FLUTTER_ROOT")
     (str home "/flutter/bin/dart")
     (str home "/development/flutter/bin/dart")
     (str home "/fvm/default/bin/dart")
     (str home "/snap/flutter/common/flutter/bin/dart")
     "/usr/lib/dart/bin/dart"
     "/opt/flutter/bin/dart"]))

(defn derive-dart
  "Find dart without being told. nil when it is genuinely absent."
  []
  (toolchain/first-executable (sdk-candidates)))

(toolchain/register-deriver! tool derive-dart)

(defn resolution
  "Which rung decided, and what it chose: `{:binary :source :executable?}`."
  []
  (if-let [c (not-empty (str *command*))]
    {:binary c :source :bound :executable? (toolchain/executable? c)}
    (toolchain/resolve-binary tool {:env env-var :default "dart"})))

(defn command
  "The dart executable to run."
  []
  (:binary (resolution)))

(defn persist!
  "Record a DERIVED dart path in config.edn, so the next process is told
   rather than searching."
  []
  (toolchain/persist! tool {:env env-var :default "dart"}))

(defn available?
  "True iff dart can run right now. Never throws."
  []
  (try (zero? (:exit (sh/sh (command) "--version")))
       (catch java.io.IOException _ false)))

(defn banner
  "dart's version banner, or nil. Part of the helper's cache key: a helper
   compiled by one SDK is a different binary from one compiled by another."
  []
  (toolchain/version-of (command) "--version"))

(defn unrunnable
  "Why dart could not be started, as a value."
  []
  (toolchain/unrunnable tool (resolution)))

(defn scratch-dir
  "A directory with no Dart project above it, for running dart where no
   `analysis_options.yaml` may be picked up."
  ^java.io.File []
  (io/file (System/getProperty "java.io.tmpdir")))
