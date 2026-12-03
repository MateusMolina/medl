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

(defn- commit-msg
  "Run the commit-msg hook in the current repository on `message`; the exit code."
  [message]
  (let [f (io/file sh/*sh-dir* ".git" "TEST_MSG")]
    (spit f message)
    (binding [*err* (java.io.StringWriter.)] (wf/check-commit (.getPath f)))))

(def ^:private config "{:areas {:spec [\"spec/*.medl\"] :test [\"test/golden/**\"] :impl [\"src/**\"]}}")

(deftest a-merge-declares-no-kind
  (let [dir (temp-repo {"workflow.edn" config} ["tool: base"])]
    (sh/with-sh-dir dir
      (testing "a message that declares no kind, on a change that joins none"
        (is (= 1 (commit-msg "joined b"))))
      (sh/sh "git" "checkout" "-q" "-b" "b")
      (sh/sh "git" "commit" "-q" "--allow-empty" "--no-verify" "-m" "tool: on b")
      (sh/sh "git" "checkout" "-q" "-")
      (sh/sh "git" "commit" "-q" "--allow-empty" "--no-verify" "-m" "tool: on main")
      (sh/sh "git" "merge" "-q" "--no-ff" "--no-commit" "b")
      (testing "while git joins b, the same message breaks nothing"
        (is (= 0 (commit-msg "joined b")))))))

(deftest a-fix-names-a-requirement-of-the-last-unfold
  (let [dir (temp-repo {"workflow.edn" config
                        "spec/a.medl" "[:req #old]\n    It MUST hold.\n"} [])]
    (sh/with-sh-dir dir
      (sh/sh "git" "add" "--" ".")
      (sh/sh "git" "commit" "-q" "--no-verify" "-m" "unfold(a): old")
      (spit (io/file dir "spec/a.medl") "Nothing is required.\n")
      (sh/sh "git" "commit" "-q" "-a" "--no-verify" "-m" "spec(a): drop old")
      (doseq [[p t] {"src/a.clj" "x" "test/golden/t.edn" "{}"}]
        (let [f (io/file dir p)] (io/make-parents f) (spit f t)))
      (sh/sh "git" "add" "--" "src" "test")
      (is (= 0 (commit-msg "fix(a): restores @a/old"))
          "@a/old is a requirement of the last unfold's specification")
      (is (= 1 (commit-msg "fix(a): restores @a/never"))
          "a requirement of neither specification is no requirement"))))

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
