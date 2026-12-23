(ns medl.analyze-test
  "Implementation tests of medl.analyze: invariants over every input that the
  conformance corpus (test/corpus/lsp-*, analysis-*) cannot state case by case."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [medl.analyze :as a]))

(defn- text-at [lines {:keys [start end]}]
  (when (= (:line start) (:line end))
    (let [l (nth lines (:line start) "")]
      (subs l (min (count l) (:character start)) (min (count l) (:character end))))))

(defn- spell [t] (if (namespace t) (str (namespace t) "/" (name t)) (name t)))

(def ^:private specs
  (for [f (.listFiles (io/file "spec")) :when (str/ends-with? (.getName f) ".medl")] f))

(deftest ranges-spell-what-they-name
  (testing "over every spec: a target's range spells `@target`, `target` in `@[…]`/`@t::target` or `:target`, an :id's `::id` or `:id`"
    (doseq [f specs
            :let [idx (a/index (str (.toURI f)) (slurp f))]]
      (doseq [{:keys [targets target-ranges]} (:refs idx)
              [t r] (map vector targets target-ranges)
              :let [s (text-at (:lines idx) r)]
              :when s]                                ; a target split over lines is not checked
        (is (or (= (str "@" (spell t)) s)
                (= (spell t) s)                         ; an item of @[…]
                (= (str t) s)                           ; a target written in medn
                (str/ends-with? s (str "/" (name t))))  ; @path/to/doc/id keeps doc/id
            (str (.getName f) ": target " t " at " r " spells " (pr-str s))))
      (doseq [{:keys [id range]} (:defs idx)]
        (is (contains? #{(str "::" (name id)) (str ":" (name id))} (text-at (:lines idx) range))
            (str (.getName f) ": id " id " at " range))))))

(deftest index-is-total
  (testing "no text makes the index or a request fail"
    (doseq [src ["" "[" "[:b" "{#" "@" "[@" "[@a" "`@a" "# \n## \n" "[:x {:a 1} {:a 2}]"
                 "```\n@a\n" "> @a\n> ::q" "- [@a @b]{:x" "{:title}" "@a|" "per-@" "@a/b/c/d"
                 "::a" "[:fig::a]" "@fig::a" "@fig::" "@[fig::a]" "::"
                 "@[" "@[a" "@[a b" "@[]" "@[ a|" "see @[a]|" "@https://" "@https://x.org|" "[@a \"t\"" "per-@["]]
      (let [idx (a/index "file:///t/x.medl" src)
            ws  {"x" [{:uri "file:///t/x.medl" :index idx}]}
            pos {:line 0 :character 1}]
        (is (map? idx) src)
        (is (vector? (a/diagnostics idx ws)) src)
        (doseq [f [#(a/definition idx ws pos) #(a/references idx ws pos true) #(a/hover idx ws pos)
                   #(a/completion idx ws pos) #(a/rename idx ws pos "z") #(a/folding-ranges idx)
                   #(a/document-symbols idx) #(a/code-actions idx ws (a/diagnostics idx ws))]]
          (is (any? (f)) src))))))

(deftest path-names-of-what-no-corpus-file-can-be-named
  (testing "a tab or a line break in a name, which not every file system allows (@analysis/path-name)"
    (is (= ["a-b" "c-d"] (a/path-segs "a\t b/c\r\nd.medl")))))
