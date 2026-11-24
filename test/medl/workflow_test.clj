;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.workflow-test
  "Implementation tests of the workflow tooling that no conformance case
  reaches (@workflow/impl-test-reach)."
  (:require [clojure.test :refer [deftest is testing]]
            [medl.workflow :as wf]))

(def ^:private parts
  [["src/**" "bb test"] ["test/medl/**" "bb test"]
   ["tree-sitter-medl/**" "cd tree-sitter-medl && tree-sitter test"] ["editors/**" nil]])

(deftest impl-test-plan
  (testing "each touched part's command runs once, in declaration order"
    (is (= {:run ["bb test" "cd tree-sitter-medl && tree-sitter test"] :untested []}
           (wf/impl-test-plan ["tree-sitter-medl/grammar.js" "src/medl/parser.clj" "test/medl/x_test.clj"] parts))))
  (testing "a touched part with no command is named"
    (is (= {:run [] :untested ["editors/**"]}
           (wf/impl-test-plan ["editors/vscode/extension.js"] parts))))
  (testing "files outside the impl area run nothing"
    (is (= {:run [] :untested []}
           (wf/impl-test-plan ["spec/workflow.medl" "test/corpus/a/cases.edn" "README.md"] parts)))))
