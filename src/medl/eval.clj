;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.eval
  "The evaluation pass (spec: @eval): runs the `:eval` blocks of a tree and
  puts their values in their place (@render/splice).

  The parser never evaluates; this is a separate pass, and its host supplies
  the context, so which functions a document may call is the host's decision.
  `default-context` is the sandbox `medl render` uses (@render/render-context):
  functions that compute a value from their arguments, `doc` bound to the tree,
  and the medl.query / medl.view libraries as `q` and `view`.

  SCI is a built-in in babashka and an ordinary dependency (org.babashka/sci)
  on the JVM, so this namespace loads unchanged in both a `bb` and a `clojure`
  REPL."
  (:require [clojure.edn :as edn]
            [medl.query :as q]
            [sci.core :as sci]))

;; --- contexts (@eval/contexts) ----------------------------------------------

(def ^:private effects
  "What SCI's defaults allow that does not compute a value from its arguments
  (@eval/eval-sandbox): output, randomness and fresh names. Files, the
  environment, time and threads SCI already leaves out; object identity goes
  with the `Object` class, below."
  '[print println pr prn printf newline flush time
    rand rand-int rand-nth shuffle random-sample gensym])

(def ^:private core-additions
  "The functions of Clojure 1.12's clojure.core that compute a value from their
  arguments and SCI's defaults leave out (@eval/eval-core)."
  {'abs abs 'NaN? NaN? 'infinite? infinite?
   'parse-long parse-long 'parse-double parse-double 'parse-boolean parse-boolean 'parse-uuid parse-uuid
   'update-vals update-vals 'update-keys update-keys
   'partitionv partitionv 'partitionv-all partitionv-all 'splitv-at splitv-at
   'iteration iteration 'Throwable->map Throwable->map 'StackTraceElement->vec StackTraceElement->vec})

(defn context
  "An evaluation context, as data: the SCI options each form starts from. With
  no opts, the sandbox of @eval/eval-sandbox: the pure subset of clojure.core.
  A host may pass SCI opts to widen or replace what a document may call; its
  `:deny` and `:classes` replace the sandbox's."
  ([] (context {}))
  ([opts] (merge-with (fn [a b] (if (and (map? a) (map? b)) (merge-with merge a b) b))
                      {:deny effects :classes {'java.lang.Object nil}
                       :namespaces {'clojure.core core-additions}}
                      opts)))

(defn default-context
  "The context the pass uses unless its host supplies another (@eval/default-context):
  the sandbox, with `doc` bound to `tree` as given, before any `:eval` in it
  runs (@eval/eval-doc), and the pure libraries medl.query and medl.view as `q`
  and `view`."
  ([tree] (default-context tree {}))
  ([tree opts]
   (require 'medl.view)
   (context
    (merge-with merge
                {:namespaces {'q    (update-vals (ns-publics 'medl.query) deref)
                              'view (update-vals (ns-publics (find-ns 'medl.view)) deref)}
                 :bindings   {'doc tree}}
                opts))))

(defn eval-form
  "Evaluate one form in context `ctx`, in an interpreter of its own started from
  it, so no form sees another's definitions (@eval/eval-isolated). Returns
  {:ok value} or {:error message}.

  The context's `:bindings` live in SCI's `user` namespace and the form runs
  inside a `let` that binds them, so they resolve whatever namespace the
  interpreter starts in: inside a `bb` task it is the task's own, not `user`."
  [ctx form]
  (try
    (let [bs   (:bindings ctx)
          opts (cond-> (dissoc ctx :bindings)
                 (seq bs) (update-in [:namespaces 'user] merge bs))
          form (if (seq bs)
                 (list 'let (vec (mapcat (fn [k] [k (symbol "user" (name k))]) (keys bs))) form)
                 form)]
      {:ok (sci/eval-form (sci/init opts) form)})
    (catch Exception e
      {:error (or (ex-message e) (str e))})))

;; --- values (@eval/eval-valid, @eval/eval-error) ----------------------------

(defn- error-block
  "An @tree/error block for `form`, whose source is the form printed as EDN."
  [form message]
  [:error {:message message} (pr-str form)])

(defn- plain? [v]
  (= v (try (edn/read-string {:default tagged-literal} (pr-str v)) (catch Exception _ ::unreadable))))

(defn- head? [x] (and (q/block? x) (= :h (q/tag x))))

(defn- why-invalid
  "Why value `v`, put among the children of a block that already has a head when
  `parent-head?`, would break a @tree requirement, in a tree whose ids are `ids`;
  nil when it would not."
  [v parent-head? ids]
  (let [bs     (when (q/block? v) (q/blocks v (constantly true)))
        v-ids  (keep q/id bs)]
    (cond
      (not (plain? v)) "the value does not read back as EDN"
      (map? v) "a map among a block's children would read as its attributes"
      (some #(some map? (rest (rest %))) bs) "a map in a block must be its second item"
      (some #(let [i (q/id %)] (and (some? i) (not (and (keyword? i) (nil? (namespace i)))))) bs)
      "an :id is a keyword without a namespace"
      (or (not= (count v-ids) (count (set v-ids))) (some ids v-ids)) "another block already has this :id"
      (some #(and (= :ref (q/tag %)) (not-any? keyword? (q/children %))) bs) "a reference needs a target keyword"
      (some #(< 1 (count (filter head? (q/children %)))) bs) "a block has one head"
      (and parent-head? (head? v)) "a block has one head"
      :else nil)))

;; --- the pass (@eval/eval-every) --------------------------------------------

(defn- eval-block? [x] (and (q/block? x) (= :eval (q/tag x))))

(defn- content-ids
  "The ids of the blocks of `tree` outside `:eval` forms: an `:eval`'s own id
  counts, the blocks its form builds do not (@eval/eval-every)."
  [tree]
  (letfn [(ids [x] (when (q/block? x)
                     (cons (q/id x) (when-not (eval-block? x) (mapcat ids (q/children x))))))]
    (set (remove nil? (ids tree)))))

(defn eval-tree
  "The evaluation pass over `tree` (@eval): the form of every `:eval` in the
  tree's content runs once in `ctx` (by default the @eval/default-context),
  outside another `:eval`'s form and attribute values, and its value is placed
  by @render/splice: an `:eval` with no `:id` is replaced by it; one with an
  `:id` is kept, with one `[:result {:for id} value]` after it, a stale one
  right after it replaced. A failed form, or a value that would break a @tree
  requirement, gives an @tree/error block instead."
  ([tree] (eval-tree (default-context tree) tree))
  ([ctx tree]
   (let [ids (volatile! (content-ids tree))
         value (fn [form parent-head?]
                 (let [{:keys [ok error]} (eval-form ctx form)]
                   (if error
                     (error-block form error)
                     (if-let [why (why-invalid ok parent-head? @ids)]
                       (error-block form why)
                       (do (when (q/block? ok)
                             (vswap! ids into (keep q/id (q/blocks ok (constantly true)))))
                           ok)))))
         walk (fn walk [x]
                (if-not (q/block? x)
                  x
                  (let [attrs  (when (map? (second x)) (second x))
                        head   (some head? (q/children x))
                        kids   (loop [cs (seq (q/children x)), out []]
                                 (if-not cs
                                   out
                                   (let [c (first cs)]
                                     (cond
                                       (and (eval-block? c) (q/id c))
                                       (let [id   (q/id c)
                                             res  [:result {:for id} (value (last c) false)]
                                             next (if (and (q/block? (second cs)) (= :result (q/tag (second cs)))
                                                           (= id (:for (q/attr (second cs)))))
                                                    (nnext cs) (next cs))]
                                         (recur next (conj out c res)))
                                       (eval-block? c) (recur (next cs) (conj out (value (last c) head)))
                                       :else (recur (next cs) (conj out (walk c)))))))]
                    (into (if attrs [(q/tag x) attrs] [(q/tag x)]) kids))))]
     (walk tree))))
