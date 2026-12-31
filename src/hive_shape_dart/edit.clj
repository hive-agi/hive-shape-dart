;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.edit
  "Extents, the four edit operations, the verify postcondition and the module
   gate.

   The ports arrive through vars, so a caller rebinds `*formatter*` or
   `*ast-source*` and the seam resolves at call time. Nothing here names a
   subprocess except the module gate, which runs the project's own tools.

   The extent is read from the analyzer's AST, so it is exact: a
   declaration's span includes its doc comment and annotations, and a member
   of a class is addressable by its own line."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape-dart.boundary.dart :as dart]
            [hive-shape-dart.boundary.dartast :as dartast]
            [hive-shape-dart.boundary.dartformat :as dartformat]
            [hive-shape-dart.calc.ast :as ast]
            [hive-shape-dart.calc.lines :as lines]
            [hive-shape-dart.policy.oracle :as oracle]
            [hive-shape-dart.port :as port]
            [hive-shape-dart.render :as render]))

(def ^:dynamic *formatter*
  "The `IFormatter` edits are held to. Rebind to substitute the oracle."
  dartformat/oracle)

(def ^:dynamic *ast-source*
  "The `IAstSource` extents are read from."
  dartast/host)

;; =============================================================================
;; Verify
;; =============================================================================

(defn- format-opts
  [opts]
  (select-keys opts [:path]))

(defn formatted?
  "True iff the oracle would leave `source` alone. nil when it could not look."
  ([source] (formatted? source nil))
  ([source opts]
   (let [a (oracle/clean? *formatter* source (format-opts opts))]
     (when-not (:error a) (:ok a)))))

(defn verify
  "Source -> the source, or a map carrying `:error`.

   The tier's `:verify` entry, and the postcondition every edit re-asserts.
   With `:path` in `opts` the file's own project configuration governs."
  ([source] (verify source nil))
  ([source opts]
   (let [a (oracle/clean? *formatter* source (format-opts opts))]
     (cond
       (:error a) a
       (:ok a) source
       :else {:error :not-formatted
              :reason "dart format would reformat this source"
              :formatted (:expected a)}))))

;; =============================================================================
;; Extent
;; =============================================================================

(defn decl-extent
  "The 1-based inclusive line range of the declaration at `line`, as
   `{:start-line n :end-line n}`, or a map carrying `:error`.

   A declaration STARTING on `line` wins, the top-level one before a member
   that shares its first line. Otherwise the innermost declaration covering
   `line` answers, so a line inside a method addresses that method."
  ([source line] (decl-extent source line nil))
  ([source line opts]
   (let [host (or (:host opts) *ast-source*)
         n (lines/line-count source)]
     (if (or (not (integer? line)) (< line 1) (> line n))
       {:error :extent/out-of-range
        :reason (str "line " line " is outside a source of " n " lines")}
       (let [a (port/ast-of host source)]
         (if (:error a)
           a
           (let [ds (ast/declarations a)
                 hit (or (first (filter #(= line (:line %)) ds))
                         (ast/innermost ds line))]
             (if hit
               {:start-line (:line hit) :end-line (:end-line hit)}
               {:error :extent/no-declaration
                :reason (str "no declaration covers line " line)}))))))))

;; =============================================================================
;; Edits
;; =============================================================================

(defn fit-indent
  "`text` indented to match line `n` of `source` when `text` arrives flush
   left and the anchor is not, so a member written without its class's
   indentation still lands inside the body."
  [source n text]
  (let [ind (lines/indentation source n)
        first-line (first (remove str/blank? (lines/split-lines* text)))]
    (if (or (empty? ind) (nil? first-line) (re-find #"^\s" first-line))
      text
      (->> (lines/split-lines* text)
           (map #(if (str/blank? %) % (str ind %)))
           (str/join "\n")))))

(defn- edited
  "Apply `f` to produce candidate source, then hold it to the postcondition.

   Answers `{:source text}`. The input is checked FIRST and separately, so a
   caller learns which side of the edit was unclean."
  [source opts f]
  (let [in (formatted? source opts)]
    (cond
      (nil? in) (let [a (oracle/clean? *formatter* source (format-opts opts))]
                  (if (:error a)
                    a
                    {:error :dart-format/unavailable
                     :reason "dart format could not be asked, so an edit cannot be verified"}))
      (false? in) {:error :input-not-formatted
                   :reason "the source was not dart-format-clean BEFORE the edit, so no edit was attempted"}
      :else
      (let [candidate (f)
            v (verify candidate opts)]
        (if (:error v) v {:source candidate})))))

(defn replace-decl
  "Replace the declaration at `line` in `source` with `new-text`."
  ([source line new-text] (replace-decl source line new-text nil))
  ([source line new-text opts]
   (let [ext (decl-extent source line opts)]
     (if (:error ext)
       ext
       (edited source opts
               #(lines/splice source (:start-line ext) (:end-line ext)
                              (fit-indent source (:start-line ext) new-text)))))))

(defn replace-decl-with
  "Replace the declaration at `line` with the rendering of `node`."
  [source line node]
  (replace-decl source line (render/render node) nil))

(defn insert-decl-after
  "Insert `new-text` as a declaration following the one at `line`, one blank
   line after it."
  ([source line new-text] (insert-decl-after source line new-text nil))
  ([source line new-text opts]
   (let [ext (decl-extent source line opts)]
     (if (:error ext)
       ext
       (let [end (:end-line ext)
             text (fit-indent source (:start-line ext) new-text)]
         (edited source opts
                 #(lines/splice source (inc end) end
                                (str (apply str (repeat lines/separator-lines "\n")) text))))))))

(defn delete-decl
  "Remove the declaration at `line`, together with the blank lines that
   separated it from its neighbour."
  ([source line] (delete-decl source line nil))
  ([source line opts]
   (let [ext (decl-extent source line opts)]
     (if (:error ext)
       ext
       (let [[a b] (lines/with-separator source (:start-line ext) (:end-line ext))]
         (edited source opts #(lines/splice source a b nil)))))))

;; =============================================================================
;; The module gate
;; =============================================================================

(defn- gate
  "Run one module gate and report it as a named verdict, in hive-shape's
   CheckAnswer spelling."
  [id root args]
  (try
    (let [{:keys [exit out err]} (apply sh/sh (concat args [:dir (str root)]))]
      {:gate id
       :ok (zero? exit)
       :output (str/trim (str (or err "") (or out "")))})
    (catch java.io.IOException e
      {:gate id :ok false :output (str (ex-message e))})))

(defn- resolved?
  [root]
  (.isFile (io/file root ".dart_tool" "package_config.json")))

(defn check-module
  "Run Dart's own gates over the package at `root` after `files` changed, and
   name the gate that refused.

   In cost order, stopping at the first refusal: `resolve` (`dart pub get`,
   only when the package was never resolved), `format` (the project's own
   configuration governs), `analyze`, and `test` unless `:skip-tests?` or
   there is no `test/` directory. Answers hive-shape's CheckAnswer."
  [root _files opts]
  (let [bin (dart/command)
        candidates (cond-> []
                     (not (resolved? root))
                     (conj ["resolve" [bin "pub" "get" "--offline"]])
                     true
                     (conj ["format" [bin "format" "--output=none" "--set-exit-if-changed" "."]])
                     (not (:skip-analyze? opts))
                     (conj ["analyze" [bin "analyze"]])
                     (and (not (:skip-tests? opts)) (.isDirectory (io/file root "test")))
                     (conj ["test" [bin "test"]]))]
    (loop [[[id args] & more] candidates, ran []]
      (if (nil? id)
        {:ok true :runs ran}
        (let [v (gate id root args)
              ran' (conj ran v)]
          (if (:ok v)
            (recur more ran')
            {:ok false :runs ran' :failed id}))))))
