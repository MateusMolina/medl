(ns medl.analyze-test
  (:require [clojure.test :refer [deftest is testing]]
            [medl.analyze :as a]))

(def src
  (str "{:title \"Demo\"}\n"          ; 0
       "\n"                            ; 1
       "See [[b]] and [[missing]].\n" ; 2
       "\n"                            ; 3
       "# Alpha\n"                     ; 4
       "{:id :a}\n"                    ; 5
       "\n"                            ; 6
       "body links [[a]].\n"          ; 7
       "\n"                            ; 8
       "# Beta\n"                      ; 9
       "{:id :b}\n"                    ; 10
       "\n"                            ; 11
       "an example `{:id :ignored}` and `[[also-ignored]]` in code"))           ; 12

(def idx (a/index "file:///demo.md" src))
(def ws {"demo" {:uri "file:///demo.md" :index idx}})

(deftest scan-ignores-code-spans
  (is (= #{:a :b} (set (keys (:def-ranges idx))))
      ":id inside inline code is not a definition")
  (is (= 3 (count (:refs idx)))
      "[[...]] inside inline code is not a reference"))

(deftest goto-definition
  (let [pos {:line 2 :character 6}]                 ; inside [[b]]
    (is (= 10 (-> (a/definition idx ws pos) first :range :start :line)))))

(deftest find-references
  (let [pos {:line 5 :character 6}]                 ; on :a's declaration
    (is (= [7] (map #(-> % :range :start :line) (a/references idx ws pos))))))

(deftest hover-shows-kind
  (let [pos {:line 2 :character 6}]                 ; [[b]] -> section Beta
    (is (re-find #"Beta" (get-in (a/hover idx ws pos) [:contents :value])))))

(deftest diagnostics-flag-unresolved
  (let [ds (a/diagnostics idx ws)]
    (is (some #(re-find #"missing" (:message %)) ds))
    (is (not (some #(re-find #":a" (:message %)) ds)))))

(deftest completion-in-ref-context
  (let [items (a/completion idx ws {:line 2 :character 7})] ; just after "[["
    (is (some #(= "a" (:label %)) items))
    (is (some #(= "b" (:label %)) items))))

(deftest document-outline
  (is (= ["Alpha" "Beta"] (map :name (a/document-symbols idx)))))

(deftest rename-edits-def-and-refs
  (let [edits (a/rename idx ws {:line 5 :character 6} "alpha")
        my    (get edits "file:///demo.md")]
    (is (some #(= ":alpha" (:newText %)) my))       ; the declaration
    (is (some #(= "[[alpha]]" (:newText %)) my))))   ; the [[a]] reference

(deftest cross-document-resolution
  (testing "namespaced target resolves into another open document"
    (let [other (a/index "file:///other.md" "{:title \"Other\"}\n\n# X\n{:id :x}\n")
          ws2   (assoc ws "other" {:uri "file:///other.md" :index other})
          ;; a doc that references other/x
          ref-doc (a/index "file:///r.md" "{:title \"R\"}\n\nsee [[other/x]].\n")
          ws3   (assoc ws2 "r" {:uri "file:///r.md" :index ref-doc})
          loc   (first (a/definition ref-doc ws3 {:line 2 :character 6}))]
      (is (= "file:///other.md" (:uri loc))))))
