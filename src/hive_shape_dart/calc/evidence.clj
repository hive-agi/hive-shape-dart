;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-shape-dart.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-shape-dart.calc.evidence
  "Dart signatures and expression bodies -> the kernel's two shapes.

   PURE over the helper's `:fn` data: `{:returnType T :params [{:name :type
   :kind}] :body E}`, where a type is `{:tag :name :args :nullable
   :spelling}` and an expression is `{:t ...}`. Nothing here parses, formats
   or shells out. Anything the fragment does not carry is a refusal with the
   construct named, never a partial answer."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------- types

(def type-spellings
  "Dart scalar type names with a malli scalar. `num` is absent on purpose:
   it is `int | double`, and widening it silently would claim a type the
   source did not state."
  {"int" :int
   "bool" :boolean
   "double" :double
   "String" :string})

(def unary-containers
  "Dart collection types of one argument, and the malli head each maps to."
  {"List" :vector
   "Iterable" :sequential
   "Set" :set})

(defn type-schema
  "A helper type map (or nil, for an omitted annotation) -> `[schema
   unmapped]`. `unmapped` names every spelling that became `:any`."
  [t]
  (cond
    (nil? t) [:any ["(inferred)"]]

    (not= "NamedType" (:tag t)) [:any [(str (:spelling t))]]

    (:nullable t)
    (let [[s u] (type-schema (assoc t :nullable false
                                    :spelling (str/replace (str (:spelling t)) #"\?$" "")))]
      [[:maybe s] u])

    (some? (:prefix t)) [:any [(str (:spelling t))]]

    :else
    (let [{:keys [name args]} t]
      (cond
        (and (empty? args) (type-spellings name)) [(type-spellings name) []]
        (and (= "void" name) (empty? args)) [:nil []]
        (and (= 1 (count args)) (unary-containers name))
        (let [[s u] (type-schema (first args))] [[(unary-containers name) s] u])
        (and (= "Map" name) (= 2 (count args)))
        (let [[k ku] (type-schema (first args))
              [v vu] (type-schema (second args))]
          [[:map-of k v] (into ku vu)])
        :else [:any [(str (:spelling t))]]))))

(defn contract-of
  "The helper's `:fn` map -> a Contract, or nil when there is none.

   A named or optional parameter still takes a slot, in source order, and is
   also NAMED in `:unmapped`: a positional malli `:cat` does not state how
   Dart binds it, and a consumer must be able to see that."
  [f]
  (when (map? f)
    (let [ps (vec (:params f))
          mapped (mapv (comp type-schema :type) ps)
          [ret ru] (type-schema (:returnType f))
          binding-loss (keep (fn [p]
                               (when-not (= "positional" (:kind p))
                                 (str (:kind p) " parameter " (:name p))))
                             ps)]
      {:schema [:=> (into [:cat] (map first) mapped) ret]
       :unmapped (-> [] (into (mapcat second) mapped) (into ru) (into binding-loss))
       :arity (count ps)})))

;; ------------------------------------------------------------- lowering

(def operator-heads
  "Dart binary operators, and the kernel head each lowers to.

   `~/` is Dart's integer division, so it is `quot`, and `%` is its Euclidean
   modulo, which agrees with `rem` on every value the kernel's Nat holds.
   `/` answers a double in Dart and `!=`, `&&`, `||` are outside the
   fragment; each lowers to the head the kernel refuses BY NAME."
  {"+" '+ "-" '- "*" '* "~/" 'quot "%" 'rem
   "<" '< "<=" '<= ">" '> ">=" '>= "==" '==
   "!=" '!= "/" '/ "&&" 'and "||" 'or})

(defn- unsupported
  [construct]
  {:error :unsupported-construct :construct (str construct)})

(defn- refusal
  "The first refusal among `xs`, or nil. A lowered form is never a map."
  [xs]
  (some #(when (and (map? %) (:error %)) %) xs))

(defn expression-form
  "A helper expression map -> the kernel-surface form, or a refusal.
   `self` is the declaring name, so a call of it is recursion."
  [e self]
  (case (:t e)
    "int" (if (integer? (:v e)) (long (:v e)) (unsupported "integer literal out of range"))
    "bool" (boolean (:v e))
    "id" (symbol (str (:name e)))
    "paren" (expression-form (:e e) self)

    "binary"
    (if-let [h (operator-heads (:op e))]
      (let [l (expression-form (:l e) self)
            r (expression-form (:r e) self)]
        (or (refusal [l r]) (list h l r)))
      (unsupported (:op e)))

    "cond"
    (let [c (expression-form (:c e) self)
          a (expression-form (:a e) self)
          b (expression-form (:b e) self)]
      (or (refusal [c a b]) (list 'if c a b)))

    "prefix"
    (if (= "!" (:op e))
      (let [x (expression-form (:e e) self)] (or (refusal [x]) (list 'not x)))
      (unsupported (str "prefix " (:op e))))

    "call"
    (if (= self (:fn e))
      (let [as (mapv #(expression-form % self) (:args e))]
        (or (refusal as) (apply list (symbol self) as)))
      (unsupported (:fn e)))

    "unsupported" (unsupported (:what e))

    (unsupported (or (:t e) "unknown"))))

(defn lowering-of
  "The declaring `name` and the helper's `:fn` map -> a Lowering, or
   `{:error ...}`. Only positional parameters bind as kernel parameters."
  [name f]
  (cond
    (not (map? f)) {:error :not-a-function-declaration}
    (some #(not= "positional" (:kind %)) (:params f)) (unsupported "non-positional parameter")
    :else
    (let [params (mapv #(symbol (str (:name %))) (:params f))
          body (expression-form (:body f) (str name))]
      (if (and (map? body) (:error body))
        body
        {:name (symbol (str name)) :params params :body body}))))
