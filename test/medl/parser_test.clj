(ns medl.parser-test
  "Implementation tests of medl.parser. The parser's behaviour is specified by
  @parser and checked by the conformance corpus (test/corpus); these cover only
  this implementation's own API."
  (:require [clojure.test :refer [deftest is testing]]
            [medl.analyze :as a]
            [medl.parser :as p]))

(defn- error-starts
  "The 0-based [line col] each `:error` block of the document of `src` starts at."
  [src]
  (->> (a/lying (p/parse src) #{:error})
       (map (comp first :medl.parser/range meta))))

(deftest errors-carry-their-range
  (testing "an error block carries the 0-based range of what it keeps, in a line, a continued line or a map"
    (is (= [[1 5]] (error-starts "line one
line @a:::k")))
    (is (= [[1 2]] (error-starts "a\nb @a:::k")))
    (is (= [[0 8]] (error-starts "[:x {:k @a/b/c}]"))))
  (testing "parse* returns the document and its unclosed delimiters together"
    (let [{:keys [tree unclosed] :as r} (p/parse* "an **open")]
      (is (= [:doc [:p "an **open"]] tree))
      (is (= #{:tree :unclosed} (set (keys r))))
      (is (= [{:line 0 :col 3 :delimiter "**"}] unclosed)))))

(deftest unclosed-delimiters
  (testing "an unclosed delimiter carries the 0-based line and column of its first character"
    (is (= [[1 5]] (map (juxt :line :col) (:unclosed (p/parse* "line one\nline **two"))))))
  (testing "an unclosed `{` or `@[` in prose is noted"
    (is (= [{:line 0 :col 0 :delimiter "{"}] (:unclosed (p/parse* "{a"))))
    (is (= [{:line 0 :col 2 :delimiter "@["}] (:unclosed (p/parse* "a @[b")))))
  (testing "a `[` that no `]` balances is text, and is noted when it would begin a bracket had it one
            (escalations/esc-unbalanced-bracket-well-formed.medl)"
    (is (= [{:line 0 :col 2 :delimiter "["}] (:unclosed (p/parse* "a [:x 1"))))
    (is (= [{:line 0 :col 0 :delimiter "["}] (:unclosed (p/parse* "[:x 1"))))
    (is (= [{:line 0 :col 3 :delimiter "["}] (:unclosed (p/parse* "_a_[:k"))))
    (is (empty? (:unclosed (p/parse* "a [1 and [x"))))
    (is (empty? (:unclosed (p/parse* "a [:x\n1]")))))
  (testing "a delimiter that closes is not noted"
    (is (empty? (:unclosed (p/parse* "a **b** _c_ ~~d~~ {e} `f` $g$ [:x] @[h]"))))))

(deftest positions-ride-as-metadata
  (testing "an id read from `[::ab]` carries the range of `::ab` and the block range of `[::ab]`"
    (let [[_ id] (p/parse "[::ab]")]
      (is (= [[0 1] [0 5]] (:medl.parser/range (meta id))))
      (is (= [[0 0] [0 6]] (:medl.parser/block-range (meta id))))))
  (testing "an id glued to a tag carries the range of `::ab`"
    (let [[_ [_ id]] (p/parse "[:x::ab]")]
      (is (= [[0 3] [0 7]] (:medl.parser/range (meta id))))
      (is (= [[0 3] [0 7]] (:medl.parser/block-range (meta id)))))))

(deftest continued-line-positions
  (testing "an unclosed delimiter on a continued line points into the source line"
    (is (= [[1 2]] (map (juxt :line :col) (:unclosed (p/parse* "a\nb _c")))))))
