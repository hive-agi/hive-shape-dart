;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.boundary.dartformat
  "`IFormatter` over the real `dart format`. The ONLY namespace that spells
   the subcommand.

   The source goes in on stdin. With no path, dart format reads no project
   configuration and formats at its defaults, so the answer is a function of
   the source alone. With `:path` it is run with `--stdin-name`, which makes
   it read that file's `analysis_options.yaml` (page width) and its package's
   language version, the same way it would format the file in place."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-dart.boundary.dart :as dart]
            [hive-shape-dart.port :as port]))

(def ^:const tool :dart-format)

(defn available?
  "True iff dart format can run right now. Never throws."
  []
  (try (zero? (:exit (sh/sh (dart/command) "format" "--help")))
       (catch java.io.IOException _ false)))

(defn- run-dir
  "Where to run dart format: the file's own directory when it exists, else a
   scratch directory that no project configuration governs."
  [path]
  (or (when path
        (let [d (.getParentFile (.getAbsoluteFile (io/file (str path))))]
          (when (and d (.isDirectory d)) d)))
      (dart/scratch-dir)))

(defn format-source
  "`source` -> `{:source formatted}`, or `{:error ...}`.

   `:dart-format/refused` means dart format could not parse the source, which
   is distinct from dart being absent."
  ([source] (format-source source nil))
  ([source opts]
   (let [path (:path opts)
         args (cond-> [(dart/command) "format"]
                path (conj "--stdin-name" (.getAbsolutePath (io/file (str path)))))]
     (try
       (let [{:keys [exit out err]} (apply sh/sh (concat args [:in (str source)
                                                              :dir (str (run-dir path))]))]
         (if (zero? exit)
           {:source out}
           {:error :dart-format/refused
            :reason (str/trim (or (not-empty err) (str "dart format exited " exit)))}))
       (catch java.io.IOException _
         (dart/unrunnable))))))

(defrecord DartFormatOracle []
  port/IFormatter
  (formatter-available? [_] (available?))
  (format-source [_ source opts] (format-source source opts)))

(def oracle
  "The default oracle. A value, so a caller can substitute another."
  (->DartFormatOracle))

(defn identity-oracle
  "An `IFormatter` that answers its input unchanged.

   For tests of everything ABOVE the oracle: with it every well-formed edit
   is clean by construction, so a failure is the tier's and not dart
   format's."
  []
  (reify port/IFormatter
    (formatter-available? [_] true)
    (format-source [_ source _opts] {:source source})))
