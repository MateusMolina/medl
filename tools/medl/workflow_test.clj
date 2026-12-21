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
      (doseq [m messages]
        (sh/sh "git" "add" "-A" "--" ".")
        (sh/sh "git" "commit" "-q" "--allow-empty" "--no-verify" "-m" m)))
    dir))

(deftest a-failing-indexer-stops-the-tool
  (let [dir (temp-repo {"workflow.edn" "{:areas {:spec [\"spec/*.medl\"]} :indexer \"echo broken >&2; exit 3\"}"
                        "spec/a.medl" "[:req [#r1]]\n    It MUST hold.\n"}
                       ["workflow: x"])]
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

(def ^:private config
  "{:areas {:spec [\"spec/**/*.medl\"] :test [\"test/golden/**\"] :state [\"test/state/**/*.edn\"] :escalation [\"escalations/*.medl\"] :impl [\"src/**\"]}}")

(deftest a-merge-declares-no-kind
  (let [dir (temp-repo {"workflow.edn" config} ["workflow: base"])]
    (sh/with-sh-dir dir
      (testing "a message that declares no kind, on a change that joins none"
        (is (= 1 (commit-msg "joined b"))))
      (sh/sh "git" "checkout" "-q" "-b" "b")
      (sh/sh "git" "commit" "-q" "--allow-empty" "--no-verify" "-m" "workflow: on b")
      (sh/sh "git" "checkout" "-q" "-")
      (sh/sh "git" "commit" "-q" "--allow-empty" "--no-verify" "-m" "workflow: on main")
      (sh/sh "git" "merge" "-q" "--no-ff" "--no-commit" "b")
      (testing "while git joins b, the same message breaks nothing"
        (is (= 0 (commit-msg "joined b")))))))

(deftest a-spec-change-may-carry-its-tests
  (let [dir (temp-repo {"workflow.edn" config} ["workflow: base"])]
    (sh/with-sh-dir dir
      (io/make-parents (io/file dir "spec/a.medl"))
      (spit (io/file dir "spec/a.medl") "[:req [#r]]\n    It MUST hold.\n")
      (io/make-parents (io/file dir "test/golden/r/in.medl"))
      (spit (io/file dir "test/golden/r/in.medl") "x\n")
      (sh/sh "git" "add" "-A" "--" ".")
      (testing "a spec change touches the spec and test areas"
        (is (= 0 (commit-msg "spec(a): r with its test"))))
      (io/make-parents (io/file dir "src/a.clj"))
      (spit (io/file dir "src/a.clj") "(ns a)\n")
      (sh/sh "git" "add" "-A" "--" ".")
      (testing "a spec change may not touch the impl area"
        (is (= 1 (commit-msg "spec(a): r with its code")))))))

(defn- open-edn []
  (let [out (with-out-str (wf/open-cmd "--edn"))]
    (set (map (fn [{:keys [id status]}] [id status]) (read-string out)))))

(deftest stamp-and-open-work-purely-from-working-tree
  (let [dir (temp-repo {"workflow.edn" config
                        "spec/a.medl" "[:req [#r1]]\n    It MUST hold.\n\n[:req [#r2]]\n    It MUST pass.\n"}
                       ["spec(a): initial"])]
    (sh/with-sh-dir dir
      (is (= #{[:a/r1 :added] [:a/r2 :added]} (open-edn)))
      (testing "scoped stamp stamps only the chosen requirement as EDN"
        (is (= 0 (wf/stamp-cmd "@a/r1")))
        (is (.exists (io/file dir "test/state/a.edn")))
        (is (= #{[:a/r2 :added]} (open-edn)))
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 0 (commit-msg "unfold(a): r1")))
        (sh/sh "git" "commit" "-q" "--no-verify" "-m" "unfold(a): r1"))
      (testing "stamp --all skips requirements with an unsettled escalation"
        (let [ef (io/file dir "escalations/esc-r2.medl")]
          (io/make-parents ef)
          (spit ef "[:escalation [#e2] [:escalates @a/r2] \"Witness: x\"]\n"))
        (is (= 0 (wf/stamp-cmd "--all")))
        (is (= #{[:a/r2 :escalated]} (open-edn)))
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 0 (commit-msg "unfold(a): escalate r2")))
        (sh/sh "git" "commit" "-q" "--no-verify" "-m" "unfold(a): escalate r2"))
      (testing "hook rejects unfold removing an unsettled escalation"
        (io/delete-file (io/file dir "escalations/esc-r2.medl"))
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 1 (commit-msg "unfold(a): drop unsettled"))))
      (testing "scoped stamp removes a removed requirement and deletes empty state file"
        (spit (io/file dir "spec/a.medl") "Nothing left.\n")
        (is (= 0 (wf/stamp-cmd "@a/r1")))
        (is (not (.exists (io/file dir "test/state/a.edn"))))))))

(deftest nested-spec-folders-sharing-basename-stamp-cleanly
  (let [dir (temp-repo {"workflow.edn" config
                        "spec/a/foo.medl" "[:req [#r]]\n    It MUST hold.\n"
                        "spec/b/foo.medl" "[:req [#r]]\n    It MUST pass.\n"}
                       ["spec: nested"])]
    (sh/with-sh-dir dir
      (testing "endpoint vector stamps one nested doc without touching the sibling"
        (is (= 0 (wf/stamp-cmd "[\"spec/a/foo.medl\" :r]")))
        (is (.exists (io/file dir "test/state/a/foo.edn")))
        (is (not (.exists (io/file dir "test/state/b/foo.edn"))))
        (let [open (read-string (with-out-str (wf/open-cmd "--edn")))]
          (is (= [{:endpoint ["spec/b/foo.medl" :r] :id :foo/r :status :added}] open))))
      (testing "stamp --all settles both nested docs cleanly"
        (is (= 0 (wf/stamp-cmd "--all")))
        (is (.exists (io/file dir "test/state/b/foo.edn")))
        (is (= [] (read-string (with-out-str (wf/open-cmd "--edn")))))))))

(deftest check-change-over-pr-range-and-indexer-diff
  (let [cfg "{:areas {:spec [\"spec/*.medl\"] :test [\"test/golden/**\"] :state [\"test/state/**/*.edn\"] :impl [\"src/**\"]} :indexer \"cat index.txt\"}"
        dir (temp-repo {"workflow.edn" cfg
                        "spec/a.medl" "[:req [#r1]]\n    It MUST hold.\n"
                        "index.txt" "[:test [#t-orphan]]\n"}
                       ["workflow: base"])]
    (sh/with-sh-dir dir
      (spit (io/file dir "spec/a.medl") "[:req [#r1]]\n    It MUST hold.\n\n[:req [#r2]]\n    It MUST pass.\n")
      (let [tf (io/file dir "test/golden/t.edn")]
        (io/make-parents tf)
        (spit tf "{}"))
      (spit (io/file dir "index.txt") "[:test [#t-orphan]]\n[:test [#t2] [:satisfy @a/r2]]\n")
      (is (= 0 (wf/stamp-cmd "@a/r2")))
      (sh/sh "git" "add" "-A" "--" ".")
      (sh/sh "git" "commit" "-q" "--no-verify" "-m" "wip: partial")
      (testing "valid spec+unfold PR range ignores untouched orphan test"
        (is (= 0 (binding [*err* (java.io.StringWriter.)]
                   (wf/check-change-cmd "--base" "HEAD~1" "--head" "HEAD" "--message" "spec+unfold(a): add r2")))))
      (testing "adding a new orphan test fails check-change-trace"
        (spit (io/file dir "index.txt") "[:test [#t-orphan]]\n[:test [#t2] [:satisfy @a/r2]]\n[:test [#t-new-orphan]]\n")
        (sh/sh "git" "add" "-A" "--" ".")
        (sh/sh "git" "commit" "-q" "--no-verify" "-m" "wip: orphan")
        (is (= 1 (binding [*err* (java.io.StringWriter.)]
                   (wf/check-change-cmd "--base" "HEAD~2" "--head" "HEAD" "--message" "spec+unfold(a): add r2"))))))))

(deftest external-spec-excluded-from-stamp-and-complete-check
  (let [cfg "{:areas {:spec [\"spec/*.medl\"] :state [\"test/state/**/*.edn\"]} :external-spec [\"spec/ext.medl\"] :indexer \"cat index.txt\"}"
        dir (temp-repo {"workflow.edn" cfg
                        "spec/a.medl" "[:req [#r1]]\n    It MUST hold.\n"
                        "spec/ext.medl" "[:req [#e1]]\n    It MUST hold externally.\n"
                        "index.txt" "[:test [#t1] [:satisfy @a/r1]]\n"}
                       ["spec: init"])]
    (sh/with-sh-dir dir
      (is (= 0 (wf/stamp-cmd "--all")))
      (is (.exists (io/file dir "test/state/a.edn")))
      (is (not (.exists (io/file dir "test/state/ext.edn"))))
      (is (= [] (read-string (with-out-str (wf/open-cmd "--edn")))))
      (is (= 0 (binding [*out* (java.io.StringWriter.)] (wf/check-complete-cmd)))))))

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
           (wf/impl-test-plan ["workflow/workflow.medl" "test/corpus/a/cases.edn" "README.md"] parts)))))

(deftest docs-and-workflow-footprints
  (let [cfg "{:areas {:spec [\"spec/*.medl\"] :docs [\"README.md\" \"CONTRIBUTING.md\" \"docs/**\"]}}"
        dir (temp-repo {"workflow.edn" cfg
                        "README.md" "hello\n"
                        "bb.edn" "{}\n"}
                       ["workflow: base"])]
    (sh/with-sh-dir dir
      (testing "docs change touching only README.md passes"
        (spit (io/file dir "README.md") "hello world\n")
        (sh/sh "git" "add" "README.md")
        (is (= 0 (commit-msg "docs: update readme"))))
      (testing "workflow change touching README.md is refused"
        (is (= 1 (commit-msg "workflow: touch readme"))))
      (testing "docs change touching a file outside every area is refused"
        (spit (io/file dir "bb.edn") "{:tasks {}}\n")
        (sh/sh "git" "add" "bb.edn")
        (is (= 1 (commit-msg "docs: touch bb.edn")))))))
