;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.calc.ids
  "Declaration ids: minting, reading and the uniqueness guarantee.

       <module>/<name>              lib.src.store/openStore
       <module>/<Container>.<name>  lib.src.store/Store.save
       <module>/library             the library itself, as an index node
       <id>~2                       a later holder of a taken id

   `<module>` is the file's path under the package root with `/` read as `.`
   and `.dart` dropped, so it never contains `/` and the first `/` of an id
   always ends it. A Dart identifier never contains `.`, so the LAST `.` of
   the name part separates a member from its container. `library` is a
   reserved word, so no declaration can take the library node's id."
  (:require [clojure.string :as str]))

(def ^:const module-sep "/")
(def ^:const member-sep ".")
(def ^:const dup-sep "~")
(def ^:const library-name "library")

(defn mint
  "`module`, an optional `container` and `name` -> the id."
  ([module name] (mint module nil name))
  ([module container name]
   (str module module-sep
        (when-not (str/blank? container) (str container member-sep))
        name)))

(defn library-id
  "The id of `module`'s library node."
  [module]
  (str module module-sep library-name))

(defn parse
  "An id -> `{:module :container :name}`, or nil when it is not one. A `~n`
   ordinal is positional bookkeeping and parses away."
  [id]
  (let [s (str id)
        i (str/index-of s module-sep)]
    (when i
      (let [n (subs s (inc i))
            n (if-let [j (str/index-of n dup-sep)] (subs n 0 j) n)
            k (str/last-index-of n member-sep)]
        (when-not (str/blank? n)
          {:module (subs s 0 i)
           :container (when k (subs n 0 k))
           :name (if k (subs n (inc k)) n)})))))

(defn module-of-path
  "A source path relative to the package root -> the module id.
   `lib/src/store.dart` -> `lib.src.store`."
  [rel-path]
  (-> (str rel-path)
      (str/replace #"^\./" "")
      (str/replace #"\.dart$" "")
      (str/replace "/" ".")))

(defn uniquify
  "Give every declaration in `decls` an id nothing else in `decls` holds.

   The FIRST holder keeps its id; later holders take `~2`, `~3` in source
   order. Postcondition: `(unique? (uniquify decls))`."
  [decls]
  (first
   (reduce (fn [[out seen] d]
             (let [id (:id d)
                   n (get seen id 0)]
               [(conj out (assoc d :id (if (zero? n) id (str id dup-sep (inc n)))))
                (assoc seen id (inc n))]))
           [[] {}]
           decls)))

(defn unique?
  "True when no two declarations in `decls` share an id."
  [decls]
  (let [ids (map :id decls)]
    (= (count ids) (count (set ids)))))
