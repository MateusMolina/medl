;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.eval
  "The evaluation pass (spec: @eval): runs the `:eval` blocks of a document and
  puts their values in their place (@eval/eval-splice, @eval/eval-cell).

  The parser never evaluates; this is a separate pass, and its host supplies
  the context, so what a document may use is the host's decision.
  `default-context` is what SCI provides with no options less a list of
  effects, `doc` bound to the document, and the two query helpers as
  `q/blocks` and `q/edges` (@eval/eval-sandbox).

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

(defn context
  "An evaluation context, as data: the SCI options each form starts from. With
  no opts, the sandbox of @eval/eval-sandbox: what SCI provides with no options,
  less the vars of `effects` and the `Object` class.
  A host may pass SCI opts to widen or replace what a document may call; its
  `:deny` and `:classes` replace the sandbox's."
  ([] (context {}))
  ([opts] (merge-with (fn [a b] (if (and (map? a) (map? b)) (merge-with merge a b) b))
                      {:deny effects :classes {'java.lang.Object nil}}
                      opts)))

(defn default-context
  "The context the pass uses unless its host supplies another (@eval/default-context):
  the sandbox, with `doc` bound to the document as given, before any `:eval` in
  it runs (@eval/eval-doc), and the two query helpers as `q/blocks` and
  `q/edges` (@query/queries); nothing else of medl.query (@eval/eval-sandbox)."
  ([doc] (default-context doc {}))
  ([doc opts]
   (context
    (merge-with merge
                {:namespaces {'q {'blocks q/blocks 'edges q/edges}}
                 :bindings   {'doc doc}}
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

;; --- values (@eval/eval-error, @eval/eval-form-count) -----------------------

(defn- error-block
  "An @parser/error block whose source is `x` printed as EDN."
  [x message]
  [:error [:message message] (pr-str x)])

(defn- edn-value? [v]
  (= v (try (edn/read-string {:default tagged-literal} (pr-str v)) (catch Exception _ ::unreadable))))

(defn- value
  "The value an `:eval` gives: its one list child's value, or an error block when
  it has none or several (@eval/eval-form-count), when the form fails, or when
  its value is no @block/edn-value (@eval/eval-error)."
  [ctx e]
  (let [forms (filter list? (rest e))]
    (if (not= 1 (count forms))
      (error-block e "an :eval holds exactly one list, its form")
      (let [form (first forms)
            {:keys [ok error]} (eval-form ctx form)]
        (cond error                 (error-block form error)
              (not (edn-value? ok)) (error-block form "the value does not read back as EDN")
              :else                 ok)))))

;; --- the pass (@eval/eval-every) --------------------------------------------

(defn- eval-block? [x] (and (q/block? x) (= :eval (q/tag x))))

(defn- result-for?
  "Is `x` a `[:result [:for @id] …]` for the id `k`?"
  [x k]
  (and (q/block? x) (= :result (q/tag x))
       (let [f (second x)]
         (and (q/block? f) (= :for (q/tag f))
              (let [r (second f)]
                (and (q/block? r) (= :ref (q/tag r)) (= k (second r))))))))

(defn eval-doc
  "The evaluation pass over `doc` (@eval): every `:eval` among its blocks runs
  once in `ctx` (by default the @eval/default-context), and its value is
  placed: an `:eval` with no id is replaced by it (@eval/eval-splice); one with
  an id is kept, followed by `[:result [:for @id] value]`, in place of such a
  result right after it (@eval/eval-cell). Nothing else changes (@eval/eval-only)."
  ([doc] (eval-doc (default-context doc) doc))
  ([ctx doc]
   (let [walk (fn walk [x]
                (if-not (q/block? x)
                  x
                  (loop [cs (seq (rest x)), out [(first x)]]
                    (if-not cs
                      (with-meta out (meta x))
                      (let [c (first cs)]
                        (cond
                          (and (eval-block? c) (q/id c))
                          (let [k    (q/id c)
                                res  [:result [:for [:ref k]] (value ctx c)]
                                more (if (result-for? (second cs) k) (nnext cs) (next cs))]
                            (recur more (conj out (walk c) res)))
                          (eval-block? c) (recur (next cs) (conj out (value ctx c)))
                          :else (recur (next cs) (conj out (walk c)))))))))]
     (if (eval-block? doc)
       (value ctx doc)
       (walk doc)))))
