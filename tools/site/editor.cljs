;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns site.editor
  "The website's live editor: medl text typed in the page, compiled in the
  browser by the ClojureScript build of medl's own parser and analysis
  (medl.parser, medl.analyze), and shown as the EDN `medl parse` or
  `medl analyze` gives for it."
  (:require [clojure.string :as str]
            [medl.analyze :as a]
            [medl.parser :as p]
            [site.highlight :as hl]
            [site.pretty :as pretty]))

(defn- escape [s]
  (-> s (str/replace "&" "&amp;") (str/replace "<" "&lt;") (str/replace ">" "&gt;")))

(defn- html [runs]
  (apply str (for [[c t] runs]
               (if c
                 (str "<span class=\"hl-" (name c) "\">" (escape t) "</span>")
                 (escape t)))))

(defn- lines-html
  "One block per line, as the renderer writes them (tools/site.clj, code-lines)."
  [runs]
  (apply str (for [{:keys [indent runs]} (hl/lines runs)]
               (str "<span class=\"ln\" style=\"--i:" indent "\">" (html runs) "</span>"))))

(defn- output [mode text]
  (try
    (case mode
      "analyze" (let [doc (into [:doc [:path "doc.medl"]] (rest (p/parse text)))]
                  (first (a/resolve-workspace [doc])))
      (p/parse text))
    (catch :default e
      [:error [:message (str (.-message e))]])))

(defn- width
  "The columns the output pane `el` holds, measured in its own font."
  [el code]
  (let [probe (.createElement js/document "span")
        style (js/getComputedStyle el)]
    (set! (.-textContent probe) "0000000000")
    (set! (.. probe -style -position) "absolute")
    (set! (.. probe -style -visibility) "hidden")
    (.appendChild code probe)
    (let [ch   (/ (.-width (.getBoundingClientRect probe)) 10)
          room (- (.-clientWidth el)
                  (js/parseFloat (.-paddingLeft style))
                  (js/parseFloat (.-paddingRight style)))]
      (.removeChild code probe)
      (if (pos? ch) (max 24 (int (/ room ch))) 56))))

(defn- mount [root]
  (let [src  (.querySelector root "textarea")
        hl   (.querySelector root ".editor-hl code")
        out  (.querySelector root ".editor-out code")
        mode (.querySelector root "select")
        pane (.querySelector root ".editor-out")
        update!
        (fn []
          (let [text (.-value src)]
            ;; a trailing newline keeps the overlay as tall as the textarea
            (set! (.-innerHTML hl) (str (html (hl/medl text)) "\n"))
            (set! (.-innerHTML out)
                  (lines-html (hl/edn (let [w (width pane out)] (pretty/pretty (output (.-value mode) text) 0 w (< w 50))))))))
        sync-scroll (fn []
                      (set! (.-scrollTop (.-parentNode hl)) (.-scrollTop src))
                      (set! (.-scrollLeft (.-parentNode hl)) (.-scrollLeft src)))]
    (.addEventListener src "input" update!)
    (.addEventListener src "scroll" sync-scroll)
    (.addEventListener mode "change" update!)
    (.addEventListener src "keydown"
                       (fn [e]
                         (when (= "Tab" (.-key e))
                           (.preventDefault e)
                           (let [s (.-selectionStart src) t (.-value src)]
                             (set! (.-value src) (str (subs t 0 s) "    " (subs t (.-selectionEnd src))))
                             (set! (.-selectionStart src) (+ s 4))
                             (set! (.-selectionEnd src) (+ s 4))
                             (update!)))))
    (.addEventListener js/window "resize" update!)
    (.add (.-classList root) "live")
    (update!)))

(defn ^:export init []
  (doseq [root (array-seq (.querySelectorAll js/document ".editor"))]
    (mount root)))

(init)
