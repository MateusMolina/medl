; Fold queries for tree-sitter-medl: a fence and a bracketed block over several
; lines fold. (Sections no longer nest in this grammar's tree: the language
; server's folding ranges fold them, @lsp/lsp-folding.)
[
  (fence)
  (math_fence)
  (block)
] @fold
