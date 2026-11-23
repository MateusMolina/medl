; Highlight queries for tree-sitter-medl (spec/highlight.medl): each capture
; is a part of @highlight/classes, mapped to its class in classes.json. A
; character takes the class of the smallest capture holding it; of captures of
; the same range, the later pattern's, so outer parts come first.

(head) @markup.heading

; a block of a classed tag: the block, with its glued attachment, or its whole line
((opener_line (block (tag) @_t)) @markup.strong (#match? @_t "^:b$"))
((inline_block (block (tag) @_t)) @markup.strong (#match? @_t "^:b$"))
((block (tag) @_t) @markup.strong (#match? @_t "^:b$"))
((opener_line (block (tag) @_t)) @markup.italic (#match? @_t "^:i$"))
((inline_block (block (tag) @_t)) @markup.italic (#match? @_t "^:i$"))
((block (tag) @_t) @markup.italic (#match? @_t "^:i$"))
((opener_line (block (tag) @_t)) @markup.strikethrough (#match? @_t "^:s$"))
((inline_block (block (tag) @_t)) @markup.strikethrough (#match? @_t "^:s$"))
((block (tag) @_t) @markup.strikethrough (#match? @_t "^:s$"))
((opener_line (block (tag) @_t)) @markup.raw (#match? @_t "^:code(-block)?$"))
((inline_block (block (tag) @_t)) @markup.raw (#match? @_t "^:code(-block)?$"))
((block (tag) @_t) @markup.raw (#match? @_t "^:code(-block)?$"))
((opener_line (block (tag) @_t)) @markup.link.url (#match? @_t "^:link$"))
((inline_block (block (tag) @_t)) @markup.link.url (#match? @_t "^:link$"))
((block (tag) @_t) @markup.link.url (#match? @_t "^:link$"))
((opener_line (block (tag) @_t)) @function.macro (#match? @_t "^:eval$"))
((inline_block (block (tag) @_t)) @function.macro (#match? @_t "^:eval$"))
((block (tag) @_t) @function.macro (#match? @_t "^:eval$"))
((opener_line (block (tag) @_t)) @comment (#match? @_t "^:comment$"))
((inline_block (block (tag) @_t)) @comment (#match? @_t "^:comment$"))
((block (tag) @_t) @comment (#match? @_t "^:comment$"))
((opener_line (block (tag) @_t)) @markup.heading (#match? @_t "^:h$"))
((inline_block (block (tag) @_t)) @markup.heading (#match? @_t "^:h$"))
((block (tag) @_t) @markup.heading (#match? @_t "^:h$"))
((opener_line (block (tag) @_t)) @markup.link (#match? @_t "^:refs?$"))
((inline_block (block (tag) @_t)) @markup.link (#match? @_t "^:refs?$"))
((block (tag) @_t) @markup.link (#match? @_t "^:refs?$"))
((block (tag) @_t (block (tag) @_l (datum) @_m)) @markup.math
  (#match? @_t "^:code(-block)?$") (#eq? @_l ":lang") (#eq? @_m ":math"))
((opener_line (block (tag) @_t (block (tag) @_l (datum) @_m))) @markup.math
  (#match? @_t "^:code(-block)?$") (#eq? @_l ":lang") (#eq? @_m ":math"))
((inline_block (block (tag) @_t (block (tag) @_l (datum) @_m))) @markup.math
  (#match? @_t "^:code(-block)?$") (#eq? @_l ":lang") (#eq? @_m ":math"))

; a block at the start of a line holds the lines below it that write its
; children (@parser/source-range), which take its class
(held_block (fence)) @markup.raw
(held_block (math_fence)) @markup.math
((held_block (opener_line (block (tag) @_t))) @markup.strong (#match? @_t "^:b$"))
((held_block (opener_line (block (tag) @_t))) @markup.italic (#match? @_t "^:i$"))
((held_block (opener_line (block (tag) @_t))) @markup.strikethrough (#match? @_t "^:s$"))
((held_block (opener_line (block (tag) @_t))) @markup.raw (#match? @_t "^:code(-block)?$"))
((held_block (opener_line (block (tag) @_t))) @markup.link.url (#match? @_t "^:link$"))
((held_block (opener_line (block (tag) @_t))) @function.macro (#match? @_t "^:eval$"))
((held_block (opener_line (block (tag) @_t))) @comment (#match? @_t "^:comment$"))
((held_block (opener_line (block (tag) @_t))) @markup.heading (#match? @_t "^:h$"))
((held_block (opener_line (block (tag) @_t))) @markup.link (#match? @_t "^:refs?$"))
((held_block (opener_line (block (tag) @_t (block (tag) @_l (datum) @_m)))) @markup.math
  (#match? @_t "^:code(-block)?$") (#eq? @_l ":lang") (#eq? @_m ":math"))

(strong) @markup.strong
(emphasis) @markup.italic
(strikethrough) @markup.strikethrough
(code) @markup.raw
(fence) @markup.raw
(math) @markup.math
(math_fence) @markup.math
(link) @markup.link.url
(eval) @function.macro
(reference) @markup.link
(group) @markup.link
(comment) @comment

(heading_marker) @punctuation.special
(list_marker) @punctuation.special
(task_box) @punctuation.special
(quote_marker) @punctuation.special
(separator_row) @punctuation.special
(table_row "|" @punctuation.special)

(data_vector) @constant
(data_map) @constant
(data_list) @constant
(data_set) @constant
(datum) @constant
(tagged) @constant
((block (tag) @_t (data_list) @function.macro) (#eq? @_t ":eval"))
((block (tag) @_t (datum) @label) (#eq? @_t ":id"))
(tag) @tag
(id) @label
(flag) @property
(key) @property
(string) @string
(escape) @string.escape
