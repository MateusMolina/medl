/**
 * Tree-sitter grammar for medl.
 *
 * Portable grammar for editors that highlight via Tree-sitter (Neovim, Helix,
 * Zed, Emacs). VS Code highlights via the TextMate grammar in
 * editors/vscode/syntaxes/ instead — this grammar is not used there.
 *
 * Inline constructs are defined as whole `token(...)`s so the lexer (not the
 * parser) disambiguates them, which keeps the grammar conflict-free. Block
 * structure is intentionally shallow; precise list/table parsing would need an
 * external scanner (as tree-sitter-markdown uses).
 *
 * NOT yet validated locally — run `tree-sitter generate && tree-sitter test`.
 */
module.exports = grammar({
  name: "medl",

  extras: ($) => [/[ \t]/],

  rules: {
    document: ($) =>
      repeat(choice($.comment, $.heading, $.fenced_code, $._inline, $._newline)),

    _newline: ($) => token(/\r?\n/),

    // `;;` line comment in prose. A single `;` is literal text in prose;
    // inside an EDN island normal EDN applies (this shallow grammar does not
    // model islands separately).
    comment: ($) => token(prec(2, /;;[^\n]*/)),

    // whole-line heading: "## Title"
    heading: ($) => token(/#{1,6}[ \t]+[^\n]*/),

    // ```lang ... ``` — greedy; an external scanner would make this robust
    fenced_code: ($) =>
      token(prec(1, seq("```", /[^\n]*\n/, repeat(/[^\n]*\n/), "```"))),

    _inline: ($) =>
      choice(
        $.bold,
        $.strikethrough,
        $.italic,
        $.code,
        $.math,
        $.reference,
        $.link,
        $.eval,
        $.keyword,
        $.word
      ),

    bold: ($) => token(seq("**", /[^*\n]+/, "**")),
    italic: ($) => token(prec(-1, seq("*", /[^*\n]+/, "*"))),
    strikethrough: ($) => token(seq("~~", /[^~\n]+/, "~~")),
    code: ($) => token(choice(seq("``", /[^\n]*?/, "``"), seq("`", /[^`\n]+/, "`"))),
    math: ($) => token(seq("$", /[^$\n]+/, "$")),

    // [[targets|display]] reference shorthand
    reference: ($) => token(seq("[[", /[^\]\n]+/, "]]")),

    // [text](url) markdown link
    link: ($) => token(seq("[", /[^\]\n]+/, "](", /[^)\n]+/, ")")),

    // !(form) eval shorthand (one level of nesting)
    eval: ($) => token(seq("!(", repeat(choice(/[^()\n]+/, seq("(", /[^()\n]*/, ")"))), ")")),

    // EDN keyword
    keyword: ($) => token(/:[A-Za-z][A-Za-z0-9.*+!?/_-]*/),

    // any other non-space run
    word: ($) => token(prec(-2, /[^\s]+/)),
  },
});
