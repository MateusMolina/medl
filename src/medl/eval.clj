;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.eval
  "Optional, sandboxed evaluation of :eval blocks.

  The medl parser never evaluates — this is a deliberately separate pass, so
  the parser stays pure and host-agnostic. The caller supplies the SCI
  context, which means *which* functions are available, and *what* an :eval
  returns (a string, or another block such as [:table ...]) is entirely the
  caller's decision, not medl's.

  SCI is a built-in in babashka and an ordinary dependency (org.babashka/sci)
  on the JVM, so this namespace loads unchanged in both a `bb` and a `clojure`
  REPL."
  (:require [sci.core :as sci]))

(defn context
  "Build an evaluation context.

  With no opts, SCI's defaults apply: the pure subset of clojure.core is
  available, host interop and IO (slurp, System/*, …) are not. Pass SCI opts
  to widen or replace what a document may call, e.g.

      (context {:namespaces {'user {'table-of my-table-fn}}})"
  ([] (context {}))
  ([opts] (sci/init opts)))

(defn doc-context
  "An evaluation context for *in-document* queries: it binds `doc` to the document
  tree and exposes the medl.query / medl.view libraries as the namespaces `q` and
  `view`, so an `:eval` cell can query the document it lives in and splice a
  generated table — e.g. `[:eval {:id :x} (view/table (q/blocks doc :req) [:id])]`.
  Both libraries are pure data functions, so this stays as sandboxed as the
  default context (no IO, no host interop)."
  ([tree] (doc-context tree {}))
  ([tree opts]
   (require 'medl.query 'medl.view)
   (context
     (merge-with merge
       {:namespaces {'q    (update-vals (ns-publics 'medl.query) deref)
                     'view (update-vals (ns-publics 'medl.view) deref)}
        :bindings   {'doc tree}}
       opts))))

(defn eval-form
  "Evaluate a single EDN form in `ctx`.
  Returns {:ok value} on success or {:error {:form .. :message ..}}."
  [ctx form]
  (try
    {:ok (sci/eval-form ctx form)}
    (catch Exception e
      {:error {:form form :message (or (ex-message e) (str e))}})))

;; An :eval block has two splice semantics, selected by its `:id` (see the
;; @render/splice and @lsp/evaluation). Whether and how a result is spliced
;; back is the *host's* job, not the parser's — this namespace is that host
;; pass:
;;
;;   replace  `[:eval form]`            no :id  -> the node becomes its value
;;   cell     `[:eval {:id :x} form]`   has :id -> source is kept and a sibling
;;                                                 `[:result {:for :x} value]`
;;                                                 is spliced/refreshed after it

(defn- cell-eval? [x]
  (and (vector? x) (= :eval (first x)) (map? (second x)) (:id (second x))))

(defn- result-for? [x id]
  (and (vector? x) (= :result (first x)) (= id (:for (second x)))))

(declare eval-node)

(defn- splice-results
  "Walk an already-evaluated child seq; after each cell eval, splice or refresh
  its `[:result {:for id} value]` sibling, replacing any stale one (@render/splice)."
  [ctx children {:keys [on-error]}]
  (loop [cs (seq children), out []]
    (if (empty? cs)
      out
      (let [c (first cs)]
        (if (cell-eval? c)
          (let [id   (:id (second c))
                {:keys [ok error]} (eval-form ctx (last c))
                res  (if error (if on-error (on-error error) [:eval-error error])
                         [:result {:for id} ok])
                tail (if (result-for? (second cs) id) (nnext cs) (next cs))]
            (recur tail (conj out c res)))
          (recur (next cs) (conj out c)))))))

(defn- eval-node
  [ctx x {:keys [on-error] :as opts}]
  (if (and (vector? x) (keyword? (first x)))
    (let [tag   (first x)
          attrs (when (map? (second x)) (second x))]
      (if (and (= tag :eval) (not (:id attrs)))
        ;; replace-mode: the node becomes its value
        (let [{:keys [ok error]} (eval-form ctx (last x))]
          (if error (if on-error (on-error error) [:eval-error error]) ok))
        (let [body (if attrs (drop 2 x) (rest x))
              kids (splice-results ctx (mapv #(eval-node ctx % opts) body) opts)]
          (into (if attrs [tag attrs] [tag]) kids))))
    x))

(defn eval-tree
  "Evaluate the `:eval` blocks in `tree` against `ctx`.

  Replace-mode evals (no `:id`) are substituted by their value, spliced in
  verbatim — the caller decides the value's shape. Cell evals (`:id` present)
  keep their source and gain a refreshed `[:result {:for id} value]` sibling.
  A failed form becomes `[:eval-error {:form .. :message ..}]`, unless an
  `:on-error` fn maps the error map to a replacement node."
  ([tree] (eval-tree (context) tree))
  ([ctx tree] (eval-tree ctx tree nil))
  ([ctx tree opts] (eval-node ctx tree opts)))