;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.view
  "Structure-only views: pure functions from query results to medl blocks.

  A view maps data (a seq of blocks, a relation, a grid) to a plain `:table` or
  `:list` block — the same shape every backend already renders. Views are ordinary
  functions with no privileged status: these ship as convenient defaults, and a
  user's own `defn` is exactly as good. A view never emits style — presentation
  stays the renderer's job (see medl.render / the extensible-render discussion).

  Loaded into the default evaluation context (see medl.eval/default-context) so an in-document
  `:eval` cell can query the document and splice a generated table."
  (:refer-clojure :exclude [list])
  (:require [medl.query :as q]))

(defn- cell-str [x] (cond (nil? x) "" (keyword? x) (name x) :else (str x)))

(defn- label-of [b]
  (or (q/head-text b) (some-> (q/id b) name) ""))

(defn table
  "A `:table` of `blocks`, a head row of `cols` and one row per block. A cell is
  the block's attribute value for that key (its `:id` for the `:id` column)."
  [blocks cols]
  (into [:table (into [:row {:header true}] (for [c cols] [:cell (name c)]))]
        (for [b blocks]
          (into [:row]
                (for [c cols]
                  [:cell (cell-str (if (= c :id) (q/id b) (get (q/attr b) c)))])))))

(defn matrix
  "A traceability grid: `rows` down the side, `cols` across the top, and
  `(cell row col)` in each body cell (nil ⇒ blank). Header labels default to a
  block's head (@tree/head) or `:id`; pass `:label` to override."
  [rows cols cell & {:keys [label] :or {label label-of}}]
  (into [:table (into [:row {:header true} [:cell ""]] (for [c cols] [:cell (label c)]))]
        (for [r rows]
          (into [:row [:cell (label r)]]
                (for [c cols] [:cell (cell-str (cell r c))])))))

(defn list
  "A `:list` of `blocks`; item text defaults to a block's head/`:id`, override
  with `:text`."
  [blocks & {:keys [text] :or {text label-of}}]
  (into [:list] (for [b blocks] [:item (cell-str (text b))])))
