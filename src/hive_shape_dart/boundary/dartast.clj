;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.boundary.dartast
  "The package:analyzer host: an `IAstSource` backed by a Dart program,
   `resources/dartast/bin/dartast.dart`, compiled on first use.

   The program ships as SOURCE plus its `pubspec.lock`, never as a binary: an
   AOT executable is specific to one OS and architecture. The first call
   stages it into `~/.cache/hive-shape-dart/<key>`, runs `dart pub get`
   (offline first) and `dart compile exe`, and every later call runs the
   executable. The key covers the program's own bytes and the SDK banner, so
   a changed helper or a moved SDK builds afresh instead of being served a
   stale binary.

   Every entry answers a VALUE: a missing SDK, a failed build, a helper that
   dies and unreadable output are all `{:error ...}` maps."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-dart.boundary.dart :as dart]
            [hive-shape-dart.port :as port]
            [hive-shape.lang.toolchain :as toolchain])
  (:import [java.nio.file CopyOption Files Path Paths StandardCopyOption]
           [java.nio.file.attribute FileAttribute]))

(def ^:const helper-root "dartast/")

(def ^:const helper-resources
  ["dartast/pubspec.yaml" "dartast/pubspec.lock" "dartast/bin/dartast.dart"])

(def ^:const exe-name "dartast")

(defn- cache-dir ^Path []
  (Paths/get (System/getProperty "user.home")
             (into-array String [".cache" "hive-shape-dart"])))

(defn helper-texts
  "The `helper-resources` texts, in order, or nil when any is missing."
  []
  (let [ts (mapv #(some-> (io/resource %) slurp) helper-resources)]
    (when (every? some? ts) ts)))

(defn cache-key
  "The staging directory's name, from the helper's bytes and the SDK banner.
   Pure in its arguments."
  [texts sdk-banner]
  (toolchain/helper-key texts sdk-banner {:length 12}))

(defn- in-dir
  [^Path dir & args]
  (apply sh/sh (concat args [:dir (str dir)])))

(defn- step-error
  [k {:keys [exit out err]}]
  {:error k
   :reason (str "exit " exit ": " (str/trim (str (or err "") " " (or out ""))))})

(defn- build!
  "Stage `texts` into `dir`, resolve and compile. The executable's path, or an
   `{:error ...}` map naming the step that refused."
  [^Path dir texts]
  (try
    (doseq [[r text] (map vector helper-resources texts)]
      (let [f (.toFile (.resolve dir (subs r (count helper-root))))]
        (io/make-parents f)
        (spit f text)))
    (let [bin (dart/command)
          pub (let [off (in-dir dir bin "pub" "get" "--offline")]
                (if (zero? (:exit off)) off (in-dir dir bin "pub" "get")))]
      (if-not (zero? (:exit pub))
        (step-error :dartast/pub-get-failed pub)
        (let [tmp (.resolve dir (str exe-name "." (System/nanoTime)))
              c (in-dir dir bin "compile" "exe" "bin/dartast.dart" "-o" (str tmp))]
          (if-not (zero? (:exit c))
            (step-error :dartast/compile-failed c)
            (let [exe (.resolve dir exe-name)]
              (Files/move tmp exe (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                                          StandardCopyOption/REPLACE_EXISTING]))
              (str exe))))))
    (catch java.io.IOException e
      {:error :dartast/build-failed :reason (ex-message e)})))

(defonce ^:private built
  (atom {}))

(def ^:private build-lock (Object.))

(defn executable
  "The compiled helper's path, building it when absent, or an `{:error ...}`
   map. A successful build is remembered per dart binary for the life of the
   process; a failure is not, so a transient one recovers on the next call."
  []
  (let [bin (dart/command)]
    (or (get @built bin)
        (locking build-lock
          (or (get @built bin)
              (cond
                (not (dart/available?)) (dart/unrunnable)
                :else
                (if-let [texts (helper-texts)]
                  (let [dir (.resolve (cache-dir) (cache-key texts (dart/banner)))
                        exe (.resolve dir exe-name)
                        r (if (Files/isExecutable exe) (str exe) (build! dir texts))]
                    (when (string? r) (swap! built assoc bin r))
                    r)
                  {:error :dartast/no-helper-source
                   :reason "a helper resource is missing from the jar"})))))))

(defn run
  "Run the helper with `args`, feeding `input` on stdin when given, and read
   its answer: the `:ok` payload, or an `{:error ...}` map. Total."
  [args input]
  (let [exe (executable)]
    (if (map? exe)
      exe
      (try
        (let [{:keys [exit out err]} (apply sh/sh (concat [exe] args
                                                          (when input [:in input])))]
          (cond
            (str/blank? out)
            {:error :dartast/empty-answer
             :reason (str "exit " exit ": " (str/trim (or err "")))}

            :else
            (try
              (let [a (json/read-str out :key-fn keyword)]
                (if-let [e (:error a)]
                  {:error :dartast/parse-failed :reason e}
                  (:ok a)))
              (catch Exception e
                {:error :dartast/unreadable-answer :reason (ex-message e)}))))
        (catch java.io.IOException e
          {:error :dartast/helper-failed :reason (ex-message e)})))))

(def ^:const probe-source "int x = 1;\n")

(defrecord AnalyzerHost []
  port/IAstSource
  (available? [_]
    (let [a (run ["parse"] probe-source)]
      (boolean (and (map? a) (not (:error a)) (:declarations a)))))
  (ast-of [_ source] (run ["parse"] (str source)))
  (index-of [_ root] (run ["index" (str root)] nil)))

(def host
  "The default host. A value, so a caller can substitute another."
  (->AnalyzerHost))

(defn vocab-of
  "Every class declared in the Dart file at `path`, with its supertypes:
   `{:classes {Name [Super ...]}}`, or an `{:error ...}` map."
  [path]
  (run ["vocab" (str path)] nil))
