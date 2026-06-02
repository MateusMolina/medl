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
  (:require [sci.core :as sci]
            [clojure.walk :as walk]))

(defn context
  "Build an evaluation context.

  With no opts, SCI's defaults apply: the pure subset of clojure.core is
  available, host interop and IO (slurp, System/*, …) are not. Pass SCI opts
  to widen or replace what a document may call, e.g.

      (context {:namespaces {'user {'table-of my-table-fn}}})"
  ([] (context {}))
  ([opts] (sci/init opts)))

(defn eval-form
  "Evaluate a single EDN form in `ctx`.
  Returns {:ok value} on success or {:error {:form .. :message ..}}."
  [ctx form]
  (try
    {:ok (sci/eval-form ctx form)}
    (catch Exception e
      {:error {:form form :message (or (ex-message e) (str e))}})))

(defn eval-tree
  "Replace every [:eval form] in `tree` with the evaluation of `form` in `ctx`.

  The evaluated value is spliced in verbatim — caller decides its shape. A
  failed form becomes [:eval-error {:form .. :message ..}], unless an
  `:on-error` fn is supplied to map the error map to a replacement node."
  ([tree] (eval-tree (context) tree))
  ([ctx tree] (eval-tree ctx tree nil))
  ([ctx tree {:keys [on-error]}]
   (walk/postwalk
     (fn [x]
       (if (and (vector? x) (= :eval (first x)))
         (let [{:keys [ok error]} (eval-form ctx (second x))]
           (cond
             error (if on-error (on-error error) [:eval-error error])
             :else ok))
         x))
     tree)))
