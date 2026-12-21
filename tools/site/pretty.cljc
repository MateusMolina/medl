;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns site.pretty
  "EDN laid out for reading on the website, by the renderer (tools/site.clj)
  and by the live editor in the browser (site.editor)."
  (:require [clojure.string :as str]))

(defn- block? [x] (and (vector? x) (keyword? (first x))))

(defn pretty
  "EDN `x` laid out within `width` columns, starting at column `col`. A block
  that does not fit on one line keeps its tag, and its ids and data, beside
  the bracket; its other children are aligned under the first of them, or,
  `compact?`, each indented two columns from the bracket, the first beside
  the tag when it fits there (for narrow screens, where aligning nested
  children would run off the right). A map puts one entry on each line, and
  any other vector one item."
  ([x] (pretty x 0 56 false))
  ([x col width] (pretty x col width false))
  ([x col width compact?]
   (let [flat (pr-str x)
         pad  (fn [n] (apply str "\n" (repeat n " ")))
         sub  (fn [y c] (pretty y c width compact?))]
     (cond
       (or (<= (+ col (count flat)) width) (not (coll? x)) (empty? x)) flat
       (map? x)
       (str "{" (str/join (str "," (pad (inc col)))
                          (for [[k v] x]
                            (str (pr-str k) " " (sub v (+ col 2 (count (pr-str k)))))))
            "}")
       (block? x)
       (let [[t & more] x
             lead (take-while #(and (not (string? %))
                                    (or (not (block? %)) (#{:id :lang :path :file} (first %))))
                              more)
             tail (drop (count lead) more)
             head (str "[" (pr-str t) (apply str (map #(str " " (pr-str %)) lead)))]
         (if compact?
           (let [at     (+ col 2)
                 fst    (first tail)
                 beside (and (some? fst)
                             (<= (+ col (count head) 1 (count (pr-str fst)) 1) width))
                 others (if beside (rest tail) tail)]
             (str head
                  (when beside (str " " (pr-str fst)))
                  (apply str (map #(str (pad at) (sub % at)) others))
                  "]"))
           (let [at (+ col 2 (count (pr-str t)))]
             (str head
                  (when (seq tail)
                    (str (if (seq lead) (pad at) " ")
                         (str/join (pad at) (map #(sub % at) tail))))
                  "]"))))
       (vector? x)
       (str "[" (str/join (pad (inc col)) (map #(sub % (inc col)) x)) "]")
       :else flat))))
