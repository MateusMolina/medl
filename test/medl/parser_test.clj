(ns medl.parser-test
  "Implementation tests of medl.parser. The parser's behaviour is specified by
  @parser and checked by the conformance corpus (test/golden); these cover only
  this implementation's own API."
  (:require [clojure.test :refer [deftest is testing]]
            [medl.parser :as p]))

(deftest diagnostics-are-zero-based
  (testing "a diagnostic carries the 0-based line and column of its cause"
    (is (= [[1 5]] (map (juxt :line :col) (p/diagnostics "line one\nline *two")))))
  (testing "parse* returns the tree and its diagnostics together"
    (let [{:keys [tree diagnostics]} (p/parse* "an *open")]
      (is (= [:doc {} [:p "an *open"]] tree))
      (is (= 1 (count diagnostics))))))

(deftest read-map
  (is (= {:id :a :x 1} (p/read-map "{#a :x 1}")))
  (is (nil? (p/read-map "{:a}")))
  (is (nil? (p/read-map "[:x]"))))

(deftest frontmatter
  (is (= {:title "T"} (p/frontmatter "{:title \"T\"}\n# Other")))
  (is (= {} (p/frontmatter "# Title\ntext"))))

(deftest quote-positions
  (testing "a diagnostic inside a quote points into the source line"
    (is (= [[1 4]] (map (juxt :line :col) (p/diagnostics "> a\n> b *c"))))))
