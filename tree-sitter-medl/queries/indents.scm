; Indentation queries for tree-sitter-medl (Neovim nvim-treesitter style).
;
; medl section bodies are NOT indented under their headings (sections are flat
; in the source), so a section does not open an indent level; headings sit at
; column zero. Block-child indentation — content nested under a `[:block]`
; opener — is a reader feature this shallow grammar does not model (it would
; need an external scanner), so no indent rule is emitted for it here.
[
  (h1) (h2) (h3) (h4) (h5) (h6)
] @indent.zero

; Keep fenced code contents from being auto-reindented.
(fenced_code) @indent.auto
