;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.policy.oracle
  "The render law, asked of an oracle. A POLICY over one port.

   `(fmt (fmt s)) = (fmt s)` is what licenses rendering without shelling out.
   Depends on `port`, never on `boundary`."
  (:require [hive-shape-dart.port :as port]))

(defn formatted
  "`source` -> the oracle's answer, `{:source ...}` or `{:error ...}`."
  ([fmt source] (formatted fmt source nil))
  ([fmt source opts] (port/format-source fmt source opts)))

(defn clean?
  "Is `source` already what the oracle would produce?

   `{:ok bool :expected text}`, or the oracle's `{:error ...}`. Cleanliness is
   DERIVED from the formatted text, never asked separately."
  ([fmt source] (clean? fmt source nil))
  ([fmt source opts]
   (let [a (formatted fmt source opts)]
     (if (:error a)
       a
       {:ok (= (:source a) source) :expected (:source a)}))))

(defn law-holds?
  "Does `(fmt (fmt s)) = (fmt s)` hold for `source`?"
  [fmt source]
  (let [once (formatted fmt source)]
    (if (:error once)
      once
      (let [twice (formatted fmt (:source once))]
        (if (:error twice)
          twice
          {:ok (= (:source once) (:source twice))})))))
