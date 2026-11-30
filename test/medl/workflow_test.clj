;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.workflow-test
  "Implementation tests of the workflow tooling that no conformance case
  reaches (@workflow/impl-test-reach)."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.java.shell :as sh]
            [medl.workflow :as wf]))

(defn- temp-repo
  "A fresh git repository holding `files` ({path text}), with one commit per
  message of `messages`, in order. Returns its directory."
  [files messages]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory "medl-wf" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (doseq [[p t] files] (let [f (io/file dir p)] (io/make-parents f) (spit f t)))
    (sh/with-sh-dir dir
      (sh/sh "git" "init" "-q")
      (sh/sh "git" "config" "user.email" "t@example.org")
      (sh/sh "git" "config" "user.name" "t")
      (doseq [m messages] (sh/sh "git" "commit" "-q" "--allow-empty" "--no-verify" "-m" m)))
    dir))

(defn- subject-of [dir rev]
  (when rev (str/trim (:out (sh/with-sh-dir dir (sh/sh "git" "log" "-1" "--format=%s" rev))))))

(deftest last-unfold
  (let [dir (temp-repo {} ["deflate(a): old" "spec: x" "test: y"])]
    (sh/with-sh-dir dir
      (testing "a commit that declared a former name of unfold is the last unfold"
        (is (= "deflate(a): old" (subject-of dir (wf/last-unfold {"deflate" "unfold"})))))
      (testing "without the former name there is none"
        (is (nil? (wf/last-unfold {}))))
      (testing "a listed name is never searched as a former one"
        (is (nil? (wf/last-unfold {"test" "unfold"})))))
    (sh/with-sh-dir (temp-repo {} ["deflate(a): old" "unfold(a): new" "fix: z"])
      (is (= "unfold(a): new" (subject-of sh/*sh-dir* (wf/last-unfold {"deflate" "unfold"})))
          "the newest of either name"))))

(deftest a-failing-indexer-stops-the-tool
  (let [dir (temp-repo {"workflow.edn" "{:areas {:spec [\"spec/*.medl\"]} :indexer \"echo broken >&2; exit 3\"}"
                        "spec/a.medl" "[:req #r1]\n    It MUST hold.\n"}
                       ["tool: x"])]
    (sh/with-sh-dir dir
      (let [e (try (wf/trace-cmd) nil (catch clojure.lang.ExceptionInfo e e))]
        (is (some? e) "trace throws instead of reading no tests")
        (is (re-find #"exited with 3: broken" (ex-message e)))))))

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
