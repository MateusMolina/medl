;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.render
  "The passes every backend shares (spec: @render): the tree a backend emits is
  the compiled tree after the evaluation pass, the handlers and the render-mode
  pass (@render/pass-order). No backend ships in this repository."
  (:require [medl.eval :as ev]
            [medl.handlers :as h]
            [medl.transform :as t]))

(defn modes
  "The render-mode configuration for `tree` (@render/mode-config): each tag's
  `[:render-modes …]` config, then the `:modes` option, merged over the
  defaults (medl.transform/default-modes)."
  [tree opts]
  (t/configure t/default-modes (t/doc-modes tree) (:modes opts)))

(defn prepare
  "The tree a backend emits (@render/pass-order): the evaluation pass runs the
  `:eval` blocks with the default context, then the handlers (medl.handlers),
  then the render-mode pass (medl.transform), with the `:prefix` option. `:eval?
  false` skips evaluation. Public so every backend emits the same tree."
  [tree {:keys [eval? prefix] :or {eval? true} :as opts}]
  (let [tree (-> (if eval? (ev/eval-tree tree) tree)
                 h/apply-handlers)]
    (t/apply-modes tree (modes tree opts) {:prefix prefix})))
