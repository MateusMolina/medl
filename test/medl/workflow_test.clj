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

(deftest a-failing-indexer-stops-the-tool
  (let [dir (temp-repo {"workflow.edn" "{:areas {:spec [\"spec/*.medl\"]} :indexer \"echo broken >&2; exit 3\"}"
                        "spec/a.medl" "[:req [#r1]]\n    It MUST hold.\n"}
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

(defn- commit!
  "Write `files` ({path text}, nil deletes) in the current repository and commit
  them all with `message`, unchecked. Returns the new commit's sha."
  [files message]
  (doseq [[p t] files]
    (let [f (io/file sh/*sh-dir* p)]
      (if t (do (io/make-parents f) (spit f t)) (io/delete-file f true))))
  (sh/sh "git" "add" "-A" "--" ".")
  (sh/sh "git" "commit" "-q" "--allow-empty" "--no-verify" "-m" message)
  (str/trim (:out (sh/sh "git" "rev-parse" "HEAD"))))

(def ^:private q "[:req [#q]]\n    It MUST hold.\n")

(defn- branched-repo
  "The witness of #62 as a repository: U0 unfolds @a/q; on main UA escalates
  it; on b, UB adds and unfolds @b/s, newer than UA. Returns [dir shas]."
  []
  (let [dir (temp-repo {"workflow.edn" (str "{:areas {:spec [\"spec/*.medl\"] :test [\"test/golden/**\"] :impl [\"src/**\"]}"
                                            " :former-names {\"deflate\" \"unfold\"}}")} [])]
    (sh/with-sh-dir dir
      (let [u0 (commit! {"spec/a.medl" q} "deflate(a): q\n\nunfolded: @a/q")
            _  (sh/sh "git" "checkout" "-q" "-b" "b")
            ub (commit! {"spec/b.medl" "[:req [#s]]\n    It MUST pass.\n" "src/b.clj" "(ns b)"}
                        "unfold(b): s\n\nunfolded: @b/s")
            _  (sh/sh "git" "checkout" "-q" "-")
            ua (commit! {"src/a.clj" "(ns a)"} "unfold(a): x\n\nescalated: @a/q (underspecified)\n  more words\n")]
        [dir {:u0 u0 :ua ua :ub ub}]))))

(deftest history-reads-every-commit-and-each-unfolds-specification
  (let [[dir {:keys [u0 ua ub]}] (branched-repo)]
    (sh/with-sh-dir dir
      (sh/sh "git" "merge" "-q" "--no-ff" "-m" "Merge b" "b")
      (let [m    (str/trim (:out (sh/sh "git" "rev-parse" "HEAD")))
            tool (commit! {"spec/a.medl" nil "README.md" "x"} "chore: drop a")
            h    (wf/history tool {:spec ["spec/*.medl"]} {"deflate" "unfold"})]
        (is (= #{u0 ua ub m tool} (set (keys h))) "every commit the revision stands on, merges too")
        (is (= [ua ub] (:parents (h m))) "a merge's parents, in order")
        (is (= "unfold(a): x\n\nescalated: @a/q (underspecified)\n  more words\n" (:message (h ua)))
            "the whole message, its lines kept")
        (is (= {"a" q} (force (:spec (h u0)))) "a former name of unfold is an unfold")
        (is (= {"a" q "b" "[:req [#s]]\n    It MUST pass.\n"} (force (:spec (h ub)))))
        (is (= {"a" q} (force (:spec (h ua)))) "each unfold's own documents, not those of a later commit")
        (is (every? nil? (map (comp :spec h) [m tool])) "no documents read for a change that is no unfold")))
    (is (= {} (wf/history nil {:spec ["spec/*.medl"]} {})) "no commit, no history")))

(defn- open-edn []
  (let [out (with-out-str (wf/open-cmd "--edn"))]
    (set (map (fn [{:keys [id status]}] [id status]) (read-string out)))))

(deftest open-measures-each-requirement-against-its-own-last-unfolds
  (let [[dir _] (branched-repo)]
    (sh/with-sh-dir dir
      (sh/sh "git" "merge" "-q" "--no-ff" "-m" "Merge b" "b")
      (is (= #{[:a/q :escalated]} (open-edn))
          "the escalation on main survives the newer unfold of b")
      (testing "the hook asks the next unfold to name it"
        (spit (io/file dir "src/c.clj") "(ns c)")
        (sh/sh "git" "add" "--" "src")
        (is (= 1 (commit-msg "unfold(a): y\n\nunfolded: @b/s")))
        (is (= 0 (commit-msg "unfold(a): y\n\nescalated: @a/q (still)")))))))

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
