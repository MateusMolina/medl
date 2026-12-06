(ns medl.parser-test
  "Implementation tests of medl.parser. The parser's behaviour is specified by
  @parser and checked by the conformance corpus (test/corpus); these cover only
  this implementation's own API."
  (:require [clojure.test :refer [deftest is testing]]
            [medl.parser :as p]))

(deftest diagnostics-are-zero-based
  (testing "a diagnostic carries the 0-based line and column of its cause"
    (is (= [[1 5]] (map (juxt :line :col) (p/diagnostics "line one\nline @a|:k")))))
  (testing "parse* returns the document, its diagnostics and its unclosed delimiters together"
    (let [{:keys [tree diagnostics unclosed]} (p/parse* "an **open")]
      (is (= [:doc [:p "an **open"]] tree))
      (is (empty? diagnostics))
      (is (= [{:line 0 :col 3 :delimiter "**"}] unclosed)))))

(deftest unclosed-delimiters
  (testing "an unclosed delimiter carries the 0-based line and column of its first character"
    (is (= [[1 5]] (map (juxt :line :col) (:unclosed (p/parse* "line one\nline **two"))))))
  (testing "an unclosed `{`, `[`, or `@[` in prose is noted"
    (is (= [{:line 0 :col 0 :delimiter "{"}] (:unclosed (p/parse* "{a"))))
    (is (= [{:line 0 :col 2 :delimiter "["}] (:unclosed (p/parse* "a [1"))))
    (is (= [{:line 0 :col 2 :delimiter "@["}] (:unclosed (p/parse* "a @[b")))))
  (testing "a delimiter that closes is not noted"
    (is (empty? (:unclosed (p/parse* "a **b** _c_ ~~d~~ {e} `f` $g$ [:x] @[h]"))))))

(deftest positions-ride-as-metadata
  (testing "an id read from `[#ab]` carries the range of `#ab` and the block range of `[#ab]`"
    (let [[_ [_ id]] (p/parse "[:x [#ab]]")]
      (is (= [[0 5] [0 8]] (:medl.parser/range (meta id))))
      (is (= [[0 4] [0 9]] (:medl.parser/block-range (meta id)))))))

(deftest continued-line-positions
  (testing "a diagnostic on a continued line points into the source line"
    (is (= [[1 2]] (map (juxt :line :col) (p/diagnostics "a\nb @a|:k")))))
  (testing "an unclosed delimiter on a continued line points into the source line"
    (is (= [[1 2]] (map (juxt :line :col) (:unclosed (p/parse* "a\nb _c")))))))
