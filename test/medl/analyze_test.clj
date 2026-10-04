(ns medl.analyze-test
  (:require [clojure.test :refer [deftest is testing]]
            [medl.analyze :as a]))

(def src
  (str "{:title \"Demo\"}\n"            ; 0
       "\n"                              ; 1
       "See @b and @missing.\n"          ; 2
       "\n"                              ; 3
       "# Alpha\n"                       ; 4
       "{#a}\n"                          ; 5
       "\n"                              ; 6
       "body links @a.\n"                ; 7
       "\n"                              ; 8
       "# Beta\n"                        ; 9
       "{#b}\n"                          ; 10
       "\n"                              ; 11
       "an example `{:id :ignored}` and `@also-ignored` in code"))           ; 12

(def idx (a/index "file:///demo.md" src))
(def ws {"demo" [{:uri "file:///demo.md" :index idx}]})

(deftest scan-ignores-code-spans
  (is (= #{:a :b} (set (keys (:def-ranges idx))))
      "an id inside inline code is not a definition")
  (is (= 3 (count (:refs idx)))
      "an `@…` inside inline code is not a reference"))

(deftest scan-ignores-edn-code-blocks-and-math
  (testing "ids/refs inside [:code-block …] and $$ blocks are not indexed (disc002 issue 1)"
    (let [s2  (str "{:title \"D\"}\n"                                       ; 0
                   "\n"                                                     ; 1
                   "real @keep here.\n"                                     ; 2  (a real prose ref)
                   "\n"                                                     ; 3
                   "[:code-block {:lang :edn}\n"                            ; 4
                   " \"[:p {:id :fake}] and a @fakeref\"]\n"                ; 5
                   "\n"                                                     ; 6
                   "$$\n"                                                   ; 7
                   ":id :alsofake and @alsoref\n"                          ; 8
                   "$$\n"                                                   ; 9
                   "\n"                                                     ; 10
                   "# H\n"                                                  ; 11
                   "{#keep}\n")                                             ; 12
          i2  (a/index "file:///d2.md" s2)
          ref-targets (set (mapcat :targets (:refs i2)))
          def-ids     (set (keys (:def-ranges i2)))]
      (is (contains? ref-targets :keep) "a real prose ref is still indexed")
      (is (not (contains? ref-targets :fakeref)) "a ref inside an EDN code-block string is ignored")
      (is (not (contains? ref-targets :alsoref)) "a ref inside a $$ block is ignored")
      (is (contains? def-ids :keep) "a real :id under a heading is still indexed")
      (is (not (contains? def-ids :fake)) ":id inside an EDN code-block string is ignored")
      (is (not (contains? def-ids :alsofake)) ":id inside a $$ block is ignored"))))

(deftest folding-covers-sections
  (testing "one folding range per section, spanning its body (disc002 issue 1.2)"
    (let [frs (a/folding-ranges idx)]
      (is (seq frs) "sections produce fold ranges")
      (is (every? #(< (:startLine %) (:endLine %)) frs)
          "each range spans more than one line so it can collapse")
      (let [alpha (first (filter #(= 4 (:startLine %)) frs))]
        (is (some? alpha) "Alpha (heading on line 4) is foldable")))))

(deftest goto-definition
  (let [pos {:line 2 :character 5}]                 ; inside @b
    (is (= 10 (-> (a/definition idx ws pos) first :range :start :line)))))

(deftest find-references
  (let [pos {:line 5 :character 2}]                 ; on :a's declaration ({#a})
    (is (= [7] (map #(-> % :range :start :line) (a/references idx ws pos))))))

(deftest hover-shows-kind
  (let [pos {:line 2 :character 5}]                 ; @b -> section Beta
    (is (re-find #"Beta" (get-in (a/hover idx ws pos) [:contents :value])))))

(deftest diagnostics-flag-unresolved
  (let [ds (a/diagnostics idx ws)]
    (is (some #(re-find #"missing" (:message %)) ds))
    (is (not (some #(re-find #":a" (:message %)) ds)))))

(deftest references-in-attribute-values
  (testing "a `@`/`[@…]` ref inside an attribute map is indexed, navigable, completable"
    (let [s (str "{:title \"D\"}\n"                 ; 0
                 "\n"                                ; 1
                 "# Alpha\n"                         ; 2
                 "{#a}\n"                            ; 3
                 "\n"                                ; 4
                 "[:rel {:from @a :to @b}]\n"        ; 5  literal-block attr map
                 "\n"                                ; 6
                 "# Beta\n"                          ; 7
                 "{:author @a}\n"                    ; 8  heading attr map
                 "\n"                                ; 9
                 "para {:author @b}\n"               ; 10 inline attr map
                 "\n"                                ; 11
                 "# B2\n"                            ; 12
                 "{#b}\n")                           ; 13
          i   (a/index "file:///r.md" s)
          ws* {"r" [{:uri "file:///r.md" :index i}]}]
      (is (= [[:a] [:b] [:a] [:b]] (map :targets (:refs i)))
          "refs in literal-block, heading, and inline attribute maps are all indexed")
      (is (= [3] (map #(get-in % [:range :start :line])
                      (a/definition i ws* {:line 5 :character 14})))
          "goto resolves from a ref inside the [:rel …] attribute map")
      (is (some #(= "a" (:label %)) (a/completion i ws* {:line 5 :character 14}))
          "completion fires with the cursor on a ref inside the attribute map")
      (is (= #{5 8} (set (map #(get-in % [:range :start :line])
                              (a/references i ws* {:line 3 :character 2}))))
          "find-references sees the attribute-map refs to :a"))))

(deftest malformed-attribute-map-warns
  (testing "a `{…}` that looks like an attribute map but is not valid EDN warns"
    (let [;; :title gets two values (a string AND a @ref) — invalid EDN
          i  (a/index "file:///m.md" "```mermaid\nx\n```\n{#fig :title \"by \" @cite/w}")
          ws {"m" [{:uri "file:///m.md" :index i}]}
          ds (a/diagnostics i ws)]
      (is (some #(and (= 2 (:severity %)) (re-find #"malformed attribute map" (:message %))) ds))))
  (testing "the vector-wrapped fix reads as EDN and does not warn"
    (let [i  (a/index "file:///m.md" "```mermaid\nx\n```\n{#fig :title [\"by \" @cite/w]}")
          ws {"m" [{:uri "file:///m.md" :index i}]}]
      (is (not (some #(re-find #"malformed attribute map" (:message %)) (a/diagnostics i ws))))))
  (testing "prose braces with no keyword key are not flagged"
    (let [i  (a/index "file:///m.md" "the set\n{a, b, c}\nis finite")
          ws {"m" [{:uri "file:///m.md" :index i}]}]
      (is (not (some #(re-find #"malformed attribute map" (:message %)) (a/diagnostics i ws)))))))

(deftest firstheader-lints
  ;; @disc009/iss-firstheader — a leading `#` is title sugar; the linter flags
  ;; only the redundant/conflicting and ignored-id cases.
  (let [ws {}]
    (testing "a lone leading `#` that repeats the frontmatter title warns (redundant)"
      (let [i (a/index "file:///t.md" "{:title \"My Report\"}\n\n# My Report\n\n## Intro")]
        (is (some #(and (= 2 (:severity %)) (re-find #"redundant leading" (:message %)))
                  (a/diagnostics i ws)))))
    (testing "a lone leading `#` that differs from the frontmatter title is a conflict (error)"
      (let [i (a/index "file:///t.md" "{:title \"R\"}\n\n# My Report\n\n## Intro")]
        (is (some #(and (= 1 (:severity %)) (re-find #"title conflict" (:message %)))
                  (a/diagnostics i ws)))))
    (testing "several top-level `#` sections with a frontmatter title are not flagged"
      (let [i (a/index "file:///t.md" "{:title \"T\"}\n\n# Process\n\nx\n\n# Issue 1\n\ny")]
        (is (not (some #(re-find #"redundant leading|title conflict" (:message %))
                       (a/diagnostics i ws))))))
    (testing "a leading `#` with no frontmatter title is valid title sugar — not flagged"
      (let [i (a/index "file:///t.md" "# My Report\n\n## Intro\n\ntext")]
        (is (not (some #(re-find #"redundant leading|title conflict" (:message %))
                       (a/diagnostics i ws))))))
    (testing "an explicit `{#id}` on a promoted title heading warns (id ignored)"
      (let [i (a/index "file:///t.md" "# My Report\n{#rep}\n\n## Intro")]
        (is (some #(and (= 2 (:severity %)) (re-find #"is ignored" (:message %)))
                  (a/diagnostics i ws)))))))

(deftest id-shorthand-tag-clash-warns
  (testing "a `{#inst}` id (colliding with the #inst reader tag) warns, not silently"
    (let [i  (a/index "file:///t.md" "{:title \"T\"}\n\n# H\n{#inst}\n")
          ws* {"t" [{:uri "file:///t.md" :index i}]}
          ds (a/diagnostics i ws*)]
      (is (some #(and (= 2 (:severity %)) (re-find #"shadows the reader tag" (:message %))) ds))))
  (testing "an ordinary `{#intro}` id does not warn"
    (let [i  (a/index "file:///t.md" "{:title \"T\"}\n\n# H\n{#intro}\n")
          ws* {"t" [{:uri "file:///t.md" :index i}]}]
      (is (not (some #(re-find #"shadows" (:message %)) (a/diagnostics i ws*)))))))

(deftest completion-in-ref-context
  (let [items (a/completion idx ws {:line 2 :character 6})] ; mid-typing "@b"
    (is (some #(= "a" (:label %)) items))
    (is (some #(= "b" (:label %)) items))))

(deftest document-outline
  (is (= ["Alpha" "Beta"] (map :name (a/document-symbols idx))))
  (testing "sections fold over their body, not a single line"
    (let [alpha (first (a/document-symbols idx))]
      (is (= 4 (-> alpha :range :start :line)))
      (is (< 4 (-> alpha :range :end :line))
          "Alpha's range extends past its heading line so it can collapse"))))

(deftest outline-includes-id-bearing-blocks
  (let [src2 (str "{:title \"D\"}\n"                                  ; 0
                  "\n"                                                ; 1
                  "# Alpha\n"                                         ; 2
                  "{:id :a}\n"                                        ; 3
                  "\n"                                                ; 4
                  "[:figure {:id :fig :src \"p\"} \"A caption\"]\n"   ; 5
                  "\n"                                                ; 6
                  "[:table {:id :tbl}\n"                              ; 7
                  " [:caption \"Some table\"]\n"                      ; 8
                  " [:tbody [:tr [:td \"x\"]]]]\n")                   ; 9
        i2  (a/index "file:///d.md" src2)
        alpha (first (a/document-symbols i2))
        kids (set (map :name (:children alpha)))]
    (is (contains? kids "A caption") "figure appears as a leaf, labelled by its caption")
    (is (contains? kids "Some table") "table appears as a leaf, labelled by its caption")
    (is (not (some #(= "Alpha" (:name %)) (:children alpha)))
        "the section's own id is not duplicated as a child leaf")))

(deftest rename-edits-def-and-refs
  (let [edits (a/rename idx ws {:line 5 :character 2} "alpha")
        my    (get edits "file:///demo.md")]
    (is (some #(= "alpha" (:newText %)) my))          ; the {#a} declaration
    (is (some #(= "@alpha" (:newText %)) my))))       ; the @a reference

(deftest cross-document-resolution
  (testing "namespaced target resolves into another open document"
    (let [other (a/index "file:///other.md" "{:title \"Other\"}\n\n# X\n{:id :x}\n")
          ws2   (assoc ws "other" [{:uri "file:///other.md" :index other}])
          ;; a doc that references other/x
          ref-doc (a/index "file:///r.md" "{:title \"R\"}\n\nsee @other/x.\n")
          ws3   (assoc ws2 "r" [{:uri "file:///r.md" :index ref-doc}])
          loc   (first (a/definition ref-doc ws3 {:line 2 :character 6}))]
      (is (= "file:///other.md" (:uri loc))))))

(deftest basename-collision-resolves-not-fails
  (testing "two same-named docs in different dirs resolve to all candidates + a warning"
    (let [a1   (a/index "file:///x/index.medl" "{:title \"A\"}\n\n# T\n{:id :t}\n")
          a2   (a/index "file:///y/index.medl" "{:title \"B\"}\n\n# T\n{:id :t}\n")
          rd   (a/index "file:///r.medl" "{:title \"R\"}\n\nsee @index/t.\n")
          ws*  {"index" [{:uri "file:///x/index.medl" :index a1}
                         {:uri "file:///y/index.medl" :index a2}]
                "r"     [{:uri "file:///r.medl" :index rd}]}
          locs (a/definition rd ws* {:line 2 :character 6})
          ds   (a/diagnostics rd ws*)]
      (is (= 2 (count locs)) "ambiguous ref resolves to both candidates, no failure")
      (is (some #(and (= 2 (:severity %)) (re-find #"ambiguous" (:message %))) ds)
          "ambiguity surfaces as a warning, not an error"))))

(deftest dotted-namespace-disambiguates
  (testing "a dotted qualifier :dir.file/id narrows to the matching directory"
    (let [a1   (a/index "file:///x/index.medl" "{:title \"A\"}\n\n# T\n{:id :t}\n")
          a2   (a/index "file:///y/index.medl" "{:title \"B\"}\n\n# T\n{:id :t}\n")
          rd   (a/index "file:///r.medl" "{:title \"R\"}\n\nsee @y.index/t.\n")
          ws*  {"index" [{:uri "file:///x/index.medl" :index a1}
                         {:uri "file:///y/index.medl" :index a2}]
                "r"     [{:uri "file:///r.medl" :index rd}]}
          locs (a/definition rd ws* {:line 2 :character 6})]
      (is (= ["file:///y/index.medl"] (map :uri locs))))))

(deftest completion-inserts-shortest-path
  ;; @disc010/iss-completion-path — insert what resolves, qualify only when needed
  (let [mk   (fn [uri src] {:uri uri :index (a/index uri src)})
        near (mk "file:///w/a/x.medl" "[:def {#ablock}] Near")
        far  (mk "file:///w/other/adoc.medl" "[:def {#ablock}] Far\n\n[:def {#only}] Only")
        me   (a/index "file:///w/a/notes.medl" "See @")
        ws   (reduce (fn [m d] (update m (:basename (:index d)) (fnil conj []) d))
                     {} [near far {:uri (:uri me) :index me}])
        items (fn [opts] (set (map (juxt :insertText :detail)
                                   (a/completion me ws {:line 0 :character 5} opts))))]
    (is (contains? (items {}) ["ablock" "w/a/x"]) "the nearest #ablock is reachable bare")
    (is (contains? (items {}) ["adoc/ablock" "w/other/adoc"]) "the shadowed one needs its doc")
    (is (contains? (items {}) ["only" "w/other/adoc"]) "a unique id is bare even from afar")
    (is (contains? (items {:ref-style "qualified"}) ["adoc/only" "w/other/adoc"]))))

(deftest ambiguity-lists-candidates-and-quick-fixes
  ;; @disc010/iss-ambiguity (D6): a true tie warns, names each candidate, and offers to qualify
  (let [mk (fn [uri src] {:uri uri :index (a/index uri src)})
        ga (mk "file:///w/a.medl" "[:def {#block}] A")
        gb (mk "file:///w/b.medl" "[:def {#block}] B")
        me (a/index "file:///w/sub/c.medl" "See [@block|the block].")
        ws (reduce (fn [m d] (update m (:basename (:index d)) (fnil conj []) d))
                   {} [ga gb {:uri (:uri me) :index me}])
        d  (first (filter #(re-find #"ambiguous" (:message %)) (a/diagnostics me ws)))]
    (is (= "ambiguous reference @block: @a/block, @b/block" (:message d)))
    (is (= 2 (:severity d)))
    (is (= #{"See [@a/block|the block]." "See [@b/block|the block]."}
           (set (for [act (a/code-actions me (:uri me) [d])
                      :let [{:keys [newText range]} (first (get-in act [:edit :changes (:uri me)]))]]
                  (str "See " newText "."))))
        "the fix keeps the display alias")))

(deftest midword-at-is-a-hint-with-fix
  ;; @disc010/iss-ref-midword — hint only when the name is a real target
  (let [me (a/index "file:///m.medl" "[:def {#a}] A\n\nper-@a and user@example.com and `x@a`.")
        ws {"m" [{:uri "file:///m.medl" :index me}]}
        hs (filter #(= 4 (:severity %)) (a/diagnostics me ws))]
    (is (= 1 (count hs)) "per-@a only — the email and the code span stay quiet")
    (is (= "[@a]" (-> (a/code-actions me "file:///m.medl" hs) first :edit :changes (get "file:///m.medl") first :newText)))))
