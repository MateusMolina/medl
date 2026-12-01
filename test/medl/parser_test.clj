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
    (let [{:keys [tree diagnostics unclosed]} (p/parse* "an *open")]
      (is (= [:doc [:p "an *open"]] tree))
      (is (empty? diagnostics))
      (is (= [{:line 0 :col 3 :delimiter "*"}] unclosed)))))

(deftest unclosed-delimiters
  (testing "an unclosed delimiter carries the 0-based line and column of its first character"
    (is (= [[1 5]] (map (juxt :line :col) (:unclosed (p/parse* "line one\nline *two"))))))
  (testing "what one run is left with is noted once"
    (is (= [{:line 0 :col 0 :delimiter "***"}] (:unclosed (p/parse* "***a")))))
  (testing "a delimiter that closes is not noted"
    (is (empty? (:unclosed (p/parse* "a *b* c `d` $e$ [:x] @[f]")))))
  (testing "in medn, an unclosed `$` is noted, and a backtick beside the unreadable block"
    (is (= ["$"] (map :delimiter (:unclosed (p/parse* "[:x $set]")))))
    (is (= ["`"] (map :delimiter (:unclosed (p/parse* "[:x `a]")))))))

(deftest positions-ride-as-metadata
  (testing "an id read from `#x` carries the range of its token"
    (let [[_ [_ id]] (p/parse "[:x #ab]")]
      (is (= [[0 4] [0 7]] (:medl.parser/range (meta id)))))))

(deftest quote-positions
  (testing "a diagnostic inside a quote points into the source line"
    (is (= [[1 4]] (map (juxt :line :col) (p/diagnostics "> a\n> b @a|:k")))))
  (testing "an unclosed delimiter inside a quote points into the source line"
    (is (= [[1 4]] (map (juxt :line :col) (:unclosed (p/parse* "> a\n> b *c")))))))
