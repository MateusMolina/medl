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

(defn- check-change-err
  "Run `check-change` against the staged changes with `message`; returns {:exit int :err str}."
  [message]
  (let [sw (java.io.StringWriter.)]
    {:exit (binding [*err* sw] (wf/check-change-cmd "--message" message))
     :err  (str sw)}))

(defn- check-change
  "Run `check-change` against the staged changes with `message`; the exit code."
  [message]
  (:exit (check-change-err message)))

(defn- check-staged-err
  "Run the pre-commit hook (`check-staged`) on the staged changes; returns {:exit int :err str}."
  []
  (let [sw (java.io.StringWriter.)]
    {:exit (binding [*err* sw] (wf/check-staged))
     :err  (str sw)}))

(defn- check-staged
  "Run the pre-commit hook (`check-staged`) on the staged changes; the exit code."
  []
  (:exit (check-staged-err)))

(def ^:private config
  "{:areas {:spec [\"spec/**/*.medl\"] :test [\"test/golden/**\"] :state [\"test/state/**/*.edn\"] :escalation [\"escalations/*.medl\"] :impl [\"src/**\"]}}")

(deftest area-driven-checks-independent-of-message
  (let [cfg "{:areas {:spec [\"spec/*.medl\"] :test [\"test/golden/**\"] :state [\"test/state/**/*.edn\"] :impl [\"src/**\"]} :indexer \"cat index.txt\"}"
        dir (temp-repo {"workflow.edn" cfg
                        "spec/a.medl" "[:req [#r1]]\n    It MUST hold.\n"
                        "index.txt" "[:test [#t1] [:digest \"sha256:t1\"] [:satisfy @a/r1]]\n"}
                       ["initial"])]
    (sh/with-sh-dir dir
      (testing "a change touching spec, test, state and src passes whatever its message says"
        (spit (io/file dir "spec/a.medl") "[:req [#r1]]\n    It MUST hold.\n\n[:req [#r2]]\n    It MUST pass.\n")
        (io/make-parents (io/file dir "test/golden/t2.edn"))
        (spit (io/file dir "test/golden/t2.edn") "{}\n")
        (spit (io/file dir "index.txt")
              (str "[:test [#t1] [:digest \"sha256:t1\"] [:satisfy @a/r1]]\n"
                   "[:test [#t2] [:digest \"sha256:t2\"] [:satisfy @a/r2]]\n"))
        (io/make-parents (io/file dir "src/a.clj"))
        (spit (io/file dir "src/a.clj") "(ns a)\n")
        (is (= 0 (wf/stamp-cmd "@a/r2")))
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 0 (check-change "add r2 with test, stamp and impl")))
        (is (= 0 (check-change "x")))
        (is (= 0 (check-staged))))
      (testing "a non-current stamp added by any change fails @workflow/unfold-stamp"
        (spit (io/file dir "test/state/a.edn")
              (pr-str {["spec/a.medl" :r2] {:digest "sha256:wrong"
                                            :tests {["test/index.medl" :t2] "sha256:t2"}}}))
        (sh/sh "git" "add" "test/state/a.edn")
        (let [{:keys [exit err]} (check-change-err "whatever message")]
          (is (= 1 exit))
          (is (str/includes? err "@workflow/unfold-stamp")))
        (let [{:keys [exit err]} (check-staged-err)]
          (is (= 1 exit))
          (is (str/includes? err "@workflow/unfold-stamp")))))))

(defn- open-edn []
  (let [out (with-out-str (wf/open-cmd "--edn"))]
    (set (map (fn [{:keys [id status]}] [id status]) (read-string out)))))

(deftest stamp-and-open-work-purely-from-working-tree
  (let [dir (temp-repo {"workflow.edn" config
                        "spec/a.medl" "[:req [#r1]]\n    It MUST hold.\n\n[:req [#r2]]\n    It MUST pass.\n"}
                       ["initial"])]
    (sh/with-sh-dir dir
      (is (= #{[:a/r1 :added] [:a/r2 :added]} (open-edn)))
      (testing "scoped stamp stamps only the chosen requirement as EDN"
        (is (= 0 (wf/stamp-cmd "@a/r1")))
        (is (.exists (io/file dir "test/state/a.edn")))
        (is (= #{[:a/r2 :added]} (open-edn)))
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 0 (check-change "unfold r1")))
        (is (= 0 (check-staged)))
        (sh/sh "git" "commit" "-q" "--no-verify" "-m" "unfold r1"))
      (testing "stamp --all skips requirements with an unsettled escalation"
        (let [ef (io/file dir "escalations/esc-r2.medl")]
          (io/make-parents ef)
          (spit ef "[:escalation [#e2] [:escalates @a/r2] \"Witness: x\"]\n"))
        (is (= 0 (wf/stamp-cmd "--all")))
        (is (= #{[:a/r2 :escalated]} (open-edn)))
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 0 (check-change "escalate r2")))
        (is (= 0 (check-staged)))
        (sh/sh "git" "commit" "-q" "--no-verify" "-m" "escalate r2"))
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
      (spit (io/file dir "index.txt") "[:test [#t-orphan]]\n[:test [#t2] [:digest \"sha256:t2\"] [:satisfy @a/r2]]\n")
      (is (= 0 (wf/stamp-cmd "@a/r2")))
      (sh/sh "git" "add" "-A" "--" ".")
      (sh/sh "git" "commit" "-q" "--no-verify" "-m" "wip: partial")
      (testing "valid PR range ignores untouched orphan test"
        (is (= 0 (binding [*err* (java.io.StringWriter.)]
                   (wf/check-change-cmd "--base" "HEAD~1" "--head" "HEAD" "--message" "add r2")))))
      (testing "adding a new orphan test fails check-change-trace"
        (spit (io/file dir "index.txt") "[:test [#t-orphan]]\n[:test [#t2] [:digest \"sha256:t2\"] [:satisfy @a/r2]]\n[:test [#t-new-orphan]]\n")
        (sh/sh "git" "add" "-A" "--" ".")
        (sh/sh "git" "commit" "-q" "--no-verify" "-m" "wip: orphan")
        (is (= 1 (binding [*err* (java.io.StringWriter.)]
                   (wf/check-change-cmd "--base" "HEAD~2" "--head" "HEAD" "--message" "add r2"))))))))

(deftest external-spec-excluded-from-stamp-and-complete-check
  (let [cfg "{:areas {:spec [\"spec/*.medl\"] :state [\"test/state/**/*.edn\"]} :external-spec [\"spec/ext.medl\"] :indexer \"cat index.txt\"}"
        dir (temp-repo {"workflow.edn" cfg
                        "spec/a.medl" "[:req [#r1]]\n    It MUST hold.\n"
                        "spec/ext.medl" "[:req [#e1]]\n    It MUST hold externally.\n"
                        "index.txt" "[:test [#t1] [:digest \"sha256:t1\"] [:satisfy @a/r1]]\n"}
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

(deftest canonical-edn-covers-control-chars-floats-and-tagged-literals
  (testing "strings escape control chars below U+0020"
    (is (= "\"a\\\\b\\\"c\\nd\\re\\tf\\u0000\\u0008\\u001f\""
           (wf/canonical-edn "a\\b\"c\nd\re\tf\u0000\u0008\u001f"))))
  (testing "characters print named or \\u00xx for control chars below U+0020"
    (is (= "\\newline" (wf/canonical-edn \newline)))
    (is (= "\\return" (wf/canonical-edn \return)))
    (is (= "\\space" (wf/canonical-edn \space)))
    (is (= "\\tab" (wf/canonical-edn \tab)))
    (is (= "\\u0007" (wf/canonical-edn \u0007)))
    (is (= "\\u0008" (wf/canonical-edn \backspace)))
    (is (= "\\a" (wf/canonical-edn \a))))
  (testing "floating-point numbers keep decimal point and lowercase e"
    (is (= "0.0" (wf/canonical-edn 0.0)))
    (is (= "1.0" (wf/canonical-edn 1.0)))
    (is (= "1.0e20" (wf/canonical-edn 1e20)))
    (is (= "1.0e-5" (wf/canonical-edn 1e-5)))
    (is (= "0.1" (wf/canonical-edn (float 0.1))))
    (is (= "1.0e20" (wf/canonical-edn (float 1e20))))
    (is (= "1.0e+20M" (wf/canonical-edn 1.0E+20M))))
  (testing "tagged literals print #tag followed by space and canonical value"
    (is (= "#my/tag {:a 1 :b 2}"
           (wf/canonical-edn (tagged-literal 'my/tag {:b 2 :a 1})))))
  (testing "maps and sets sort by string-order of printed form without commas"
    (is (= "{:a 1 :b 2}" (wf/canonical-edn {:b 2 :a 1})))
    (is (= "#{1 2}" (wf/canonical-edn #{2 1})))
    (is (= "(1 2)" (wf/canonical-edn '(1 2))))))

(deftest indexer-emits-test-digests
  (let [cfg "{:areas {:spec [\"spec/*.medl\"] :test [\"test/corpus/**\"]}}"
        dir (temp-repo
             {"workflow.edn" cfg
              "test/corpus/d1/input.medl" "hello\n"
              "test/corpus/d1/sub/extra.medl" "sub\n"
              "test/corpus/d1/expected.edn" "[:doc \"hello\"]\n"
              "test/corpus/d1/satisfy.edn" "[:a/r1]\n"
              "test/corpus/d2/input.medl" "hello\n"
              "test/corpus/d2/sub/extra.medl" "sub\n"
              "test/corpus/d2/expected.edn" "[:doc \"hello\"]\n"
              "test/corpus/d2/satisfy.edn" "[:a/r2]\n"
              "test/corpus/p/cases.edn"
              (str "[{:name \"c1\" :satisfy [:a/r1] :input \"x\" :expect [:doc \"x\"]}\n"
                   " {:name \"c2\" :satisfy [:a/r2] :input \"x\" :expect [:doc \"x\"]}\n"
                   " {:name \"c3\" :satisfy [:a/r1] :input \"y\" :expect [:doc \"y\"]}]\n")}
             ["workflow: base"])
        areas {:test ["test/corpus/**"]}
        by-id #(into {} (map (juxt :id :digest) (wf/corpus-tests dir areas)))]
    (let [m1 (by-id)]
      (testing "every test gets a sha256 digest"
        (is (every? #(re-matches #"sha256:[0-9a-f]{64}" %) (vals m1))))
      (testing "directory cases differing only in satisfy.edn share a digest"
        (is (= (m1 :d1) (m1 :d2))))
      (testing "inline cases differing only in :satisfy (and :name) share a digest"
        (is (= (m1 :p/c1) (m1 :p/c2)))
        (is (not= (m1 :p/c1) (m1 :p/c3))))
      (testing "index-text prints one [:digest \"sha256:...\"] child per :test block"
        (let [txt (wf/index-text (wf/corpus-tests dir areas))]
          (is (str/includes? txt (str "[:test [#d1] [:digest \"" (m1 :d1) "\"] [:satisfy @a/r1]]")))
          (is (str/includes? txt (str "[:test [#p+c1] [:digest \"" (m1 :p/c1) "\"] [:satisfy @a/r1]]")))))
      (testing "changing a nested file in a directory case changes its digest"
        (spit (io/file dir "test/corpus/d1/sub/extra.medl") "changed\n")
        (let [m2 (by-id)]
          (is (not= (m1 :d1) (m2 :d1)))
          (is (= (m1 :d2) (m2 :d2)))))
      (testing "changing only satisfy.edn does not change the digest"
        (spit (io/file dir "test/corpus/d2/satisfy.edn") "[:a/r1 :a/r2]\n")
        (is (= (m1 :d2) ((by-id) :d2)))))))

(deftest stamps-carry-tests-and-track-test-changes
  (let [cfg "{:areas {:spec [\"spec/*.medl\"] :test [\"test/golden/**\"] :state [\"test/state/**/*.edn\"] :impl [\"src/**\"]} :indexer \"cat index.txt\"}"
        dir (temp-repo {"workflow.edn" cfg
                        "spec/a.medl" "[:req [#r1]]\n    It MUST hold.\n"
                        "index.txt" "[:test [#t1] [:digest \"sha256:aaa\"] [:satisfy @a/r1]]\n"}
                       ["initial"])]
    (sh/with-sh-dir dir
      (testing "stamp without :tests stays current (backwards compatibility)"
        (let [sinfo (wf/spec-info {"spec/a.medl" (slurp (io/file dir "spec/a.medl"))})
              fp    (:fingerprint (get sinfo ["spec/a.medl" :r1]))]
          (io/make-parents (io/file dir "test/state/a.edn"))
          (spit (io/file dir "test/state/a.edn")
                (wf/format-state-map {["spec/a.medl" :r1] {:digest fp}}))
          (is (= [] (read-string (with-out-str (wf/open-cmd "--edn")))))
          (testing "any change adding a stamp without satisfying tests fails @workflow/unfold-stamp-tests"
            (sh/sh "git" "add" "-A" "--" ".")
            (let [{:keys [exit err]} (check-change-err "stamp without tests")]
              (is (= 1 exit))
              (is (str/includes? err "@workflow/unfold-stamp-tests")))
            (let [{:keys [exit err]} (check-staged-err)]
              (is (= 1 exit))
              (is (str/includes? err "@workflow/unfold-stamp-tests"))))))
      (testing "bb stamp writes :tests for every satisfying test and passes check-change and check-staged"
        (is (= 0 (wf/stamp-cmd "@a/r1")))
        (let [m (read-string (slurp (io/file dir "test/state/a.edn")))]
          (is (= {["test/index.medl" :t1] "sha256:aaa"}
                 (get-in m [["spec/a.medl" :r1] :tests]))))
        (is (= [] (read-string (with-out-str (wf/open-cmd "--edn")))))
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 0 (check-change "stamp with tests")))
        (is (= 0 (check-staged)))
        (sh/sh "git" "commit" "-q" "--no-verify" "-m" "stamp with tests"))
      (testing "adding a second test later opens nothing (uc-add-test)"
        (spit (io/file dir "index.txt")
              (str "[:test [#t1] [:digest \"sha256:aaa\"] [:satisfy @a/r1]]\n"
                   "[:test [#t2] [:digest \"sha256:bbb\"] [:satisfy @a/r1]]\n"))
        (is (= [] (read-string (with-out-str (wf/open-cmd "--edn"))))))
      (testing "changing a recorded test's digest opens the requirement via that test"
        (spit (io/file dir "index.txt")
              (str "[:test [#t1] [:digest \"sha256:ccc\"] [:satisfy @a/r1]]\n"
                   "[:test [#t2] [:digest \"sha256:bbb\"] [:satisfy @a/r1]]\n"))
        (let [open (read-string (with-out-str (wf/open-cmd "--edn")))]
          (is (= 1 (count open)))
          (is (= :test (:status (first open))))
          (is (= ["test/index.medl" :t1] (:via-endpoint (first open))))))
      (testing "removing a recorded test or dropping its :satisfy opens the requirement via that test"
        (spit (io/file dir "index.txt")
              "[:test [#t2] [:digest \"sha256:bbb\"] [:satisfy @a/r1]]\n")
        (let [open (read-string (with-out-str (wf/open-cmd "--edn")))]
          (is (= 1 (count open)))
          (is (= :test (:status (first open))))
          (is (= ["test/index.medl" :t1] (:via-endpoint (first open))))))
      (testing "malformed :tests value reports :changed"
        (let [sinfo (wf/spec-info {"spec/a.medl" (slurp (io/file dir "spec/a.medl"))})
              fp    (:fingerprint (get sinfo ["spec/a.medl" :r1]))]
          (spit (io/file dir "test/state/a.edn")
                (pr-str {["spec/a.medl" :r1] {:digest fp :tests "not-a-map"}}))
          (is (= #{[:a/r1 :changed]} (open-edn))))))))

(deftest test-change-named-enforced-unless-spec-touched
  (let [cfg "{:areas {:spec [\"spec/*.medl\"] :test [\"test/golden/**\"] :state [\"test/state/**/*.edn\"] :impl [\"src/**\"]} :indexer \"cat index.txt\"}"
        dir (temp-repo {"workflow.edn" cfg
                        "spec/a.medl" "[:req [#r1]]\n    It MUST hold.\n\n[:req [#r2]]\n    It MUST pass.\n"
                        "test/golden/t.edn" "v1\n"
                        "index.txt" (str "[:test [#p+c1] [:digest \"sha256:aaa\"] [:satisfy @a/r1]]\n"
                                         "[:test [#t1] [:digest \"sha256:bbb\"] [:satisfy @a/r1]]\n")}
                       ["initial"])]
    (sh/with-sh-dir dir
      (testing "adding a test does not trigger test-change-named"
        (spit (io/file dir "test/golden/t.edn") "v2\n")
        (spit (io/file dir "index.txt")
              (str "[:test [#p+c1] [:digest \"sha256:aaa\"] [:satisfy @a/r1]]\n"
                   "[:test [#t1] [:digest \"sha256:bbb\"] [:satisfy @a/r1]]\n"
                   "[:test [#t2] [:digest \"sha256:ccc\"] [:satisfy @a/r2]]\n"))
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 0 (check-change "add new case"))))
      (testing "changing only :satisfy without changing digest does not trigger test-change-named"
        (spit (io/file dir "index.txt")
              (str "[:test [#p+c1] [:digest \"sha256:aaa\"] [:satisfy @a/r1] [:satisfy @a/r2]]\n"
                   "[:test [#t1] [:digest \"sha256:bbb\"] [:satisfy @a/r1]]\n"))
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 0 (check-change "add satisfy link"))))
      (testing "changing a test's digest without touching spec requires test id and a satisfied @doc/id"
        (spit (io/file dir "index.txt")
              (str "[:test [#p+c1] [:digest \"sha256:zzz\"] [:satisfy @a/r1]]\n"
                   "[:test [#t1] [:digest \"sha256:bbb\"] [:satisfy @a/r1]]\n"))
        (sh/sh "git" "add" "-A" "--" ".")
        (let [{:keys [exit err]} (check-change-err "tweak case")]
          (is (= 1 exit))
          (is (str/includes? err "@workflow/test-change-named")))
        (is (= 1 (check-change "tweak p+c1")))
        (is (= 1 (check-change "tweak @a/r1")))
        (is (= 1 (check-change "tweak p+c10 for @a/r1")))
        (is (= 1 (check-change "tweak p+c1 for @a/r2")))
        (is (= 0 (check-change "fix p+c1 for @a/r1")))
        (testing "pre-commit (check-staged) skips test-change-named on drafts"
          (is (= 0 (check-staged))))
        (testing "touching spec exempts the change from test-change-named"
          (spit (io/file dir "spec/a.medl") "[:req [#r1]]\n    It MUST still hold.\n\n[:req [#r2]]\n    It MUST pass.\n")
          (sh/sh "git" "add" "spec/a.medl")
          (is (= 0 (check-change "update contract")))
          (spit (io/file dir "spec/a.medl") "[:req [#r1]]\n    It MUST hold.\n\n[:req [#r2]]\n    It MUST pass.\n")
          (sh/sh "git" "add" "spec/a.medl")))
      (testing "removing a test of a remaining requirement requires naming it unless spec is touched"
        (spit (io/file dir "index.txt")
              "[:test [#p+c1] [:digest \"sha256:aaa\"] [:satisfy @a/r1]]\n")
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 1 (check-change "drop old case")))
        (is (= 1 (check-change "drop t10 for @a/r1")))
        (is (= 0 (check-change "drop t1 (@a/r1)")))
        (spit (io/file dir "spec/a.medl") "[:req [#r1]]\n    It MUST still hold.\n\n[:req [#r2]]\n    It MUST pass.\n")
        (sh/sh "git" "add" "spec/a.medl")
        (is (= 0 (check-change "update contract and drop case"))))
      (testing "removing a test whose requirement was already removed from spec does not trigger"
        (spit (io/file dir "spec/a.medl") "[:req [#r1]]\n    It MUST hold.\n")
        (spit (io/file dir "index.txt")
              (str "[:test [#p+c1] [:digest \"sha256:aaa\"] [:satisfy @a/r1]]\n"
                   "[:test [#t1] [:digest \"sha256:bbb\"] [:satisfy @a/r1]]\n"
                   "[:test [#t-old] [:digest \"sha256:old\"] [:satisfy @a/r2]]\n"))
        (sh/sh "git" "add" "-A" "--" ".")
        (sh/sh "git" "commit" "-q" "--no-verify" "-m" "remove r2")
        (spit (io/file dir "test/golden/t.edn") "v3\n")
        (spit (io/file dir "index.txt")
              (str "[:test [#p+c1] [:digest \"sha256:aaa\"] [:satisfy @a/r1]]\n"
                   "[:test [#t1] [:digest \"sha256:bbb\"] [:satisfy @a/r1]]\n"))
        (sh/sh "git" "add" "-A" "--" ".")
        (is (= 0 (check-change "remove tests of removed requirement")))))))
