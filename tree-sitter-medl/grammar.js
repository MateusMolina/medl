/**
 * Tree-sitter grammar for medl.
 *
 * Portable grammar for editors that highlight, fold, and indent via Tree-sitter
 * (Neovim, Helix, Zed, Emacs). VS Code uses the TextMate grammar in
 * editors/vscode/syntaxes/ instead — this grammar is not used there.
 *
 * Sections nest by heading depth (an h1 section contains h2…h6 subsections and
 * blocks, an h2 section contains h3…h6, and so on), so an editor can fold a
 * whole section as one unit — see queries/folds.scm. Heading levels are
 * distinct `h1`…`h6` tokens, mutually exclusive by the run of `#` before the
 * space, so no external scanner is needed for section nesting.
 *
 * Inline constructs are whole `token(...)`s so the lexer (not the parser)
 * disambiguates them, which keeps the grammar conflict-free. Finer block
 * structure — EDN-island indentation children, precise list/table parsing —
 * would need an external scanner (as tree-sitter-markdown uses).
 *
 * Validate with `tree-sitter generate && tree-sitter test`.
 */
module.exports = grammar({
  name: "medl",

  extras: ($) => [/[ \t]/],

  rules: {
    document: ($) => repeat($._node),

    _node: ($) =>
      choice(
        $._block,
        $.section1,
        $.section2,
        $.section3,
        $.section4,
        $.section5,
        $.section6
      ),

    // Sections nest by heading depth so each folds as a unit. prec.right makes
    // a section greedily absorb following blocks/subsections until a heading of
    // the same-or-shallower level (which its choice does not include) ends it.
    section1: ($) =>
      prec.right(
        seq($.h1, repeat(choice($._block, $.section2, $.section3, $.section4, $.section5, $.section6)))
      ),
    section2: ($) =>
      prec.right(seq($.h2, repeat(choice($._block, $.section3, $.section4, $.section5, $.section6)))),
    section3: ($) =>
      prec.right(seq($.h3, repeat(choice($._block, $.section4, $.section5, $.section6)))),
    section4: ($) => prec.right(seq($.h4, repeat(choice($._block, $.section5, $.section6)))),
    section5: ($) => prec.right(seq($.h5, repeat(choice($._block, $.section6)))),
    section6: ($) => prec.right(seq($.h6, repeat($._block))),

    // Heading tokens, mutually exclusive by the run of `#` before the space.
    h1: ($) => token(prec(6, /#[ \t]+[^\n]*/)),
    h2: ($) => token(prec(6, /##[ \t]+[^\n]*/)),
    h3: ($) => token(prec(6, /###[ \t]+[^\n]*/)),
    h4: ($) => token(prec(6, /####[ \t]+[^\n]*/)),
    h5: ($) => token(prec(6, /#####[ \t]+[^\n]*/)),
    h6: ($) => token(prec(6, /######[ \t]+[^\n]*/)),

    _block: ($) => choice($.comment, $.fenced_code, $.math_block, $.blockquote, $.opener_title, $._inline, $._newline),

    _newline: ($) => token(/\r?\n/),

    // `;;` note to end of line — at line start or trailing (@disc010/iss-trailing-comment).
    // It opens only where a token starts: `a;;b` lexes as one longer `word`,
    // matching the parser's "line start or after whitespace" rule. A single `;`
    // is literal text in prose; inside an EDN island normal EDN applies (this
    // shallow grammar does not model islands separately).
    comment: ($) => token(prec(2, /;;[^\n]*/)),

    // ```lang ... ``` — greedy; an external scanner would make this robust
    fenced_code: ($) =>
      token(prec(1, seq("```", /[^\n]*\n/, repeat(/[^\n]*\n/), "```"))),

    // $$ ... $$ display math; the body spans lines (LaTeX rarely nests a bare
    // `$`), mirroring the fenced_code block. Inline `$…$` is the `math` token.
    math_block: ($) => token(prec(2, seq("$$", /[^$]*/, "$$"))),

    // Trailing-title sugar: an opener `[:tag]` / `[:tag {…}]` followed by text,
    // which is the block's :title (@disc009/iss-titlesugar), accented like a
    // heading (@disc010/iss-title-accent). Shallow like `blockquote`: the opener
    // and title are one token, so refs inside a title are not highlighted
    // separately here (the TextMate grammar does that). A content-complete form
    // (`[:b "x"] more`) does not match: `]` must follow the tag or the map. The
    // title stops before a `;;` note, which lexes as a `comment`.
    opener_title: ($) =>
      token(prec(4, seq("[:", /[A-Za-z][^\s\]{]*/,
                        optional(seq(/[ \t]*\{/, /[^}\n]*/, "}")),
                        "]", /[ \t]+/, /([^\n;]|;[^;\n])+/))),

    // `>`-prefixed blockquote line. Shallow, like the other block tokens: the
    // whole line is one token (the TextMate grammar splits marker vs. inline
    // content). Requires `> ` (marker + space) to avoid matching `>` used as
    // prose text without a space.
    blockquote: ($) => token(prec(2, seq(">", /[ \t]/, /[^\n]*/))),

    _inline: ($) =>
      choice(
        $.bold,
        $.strikethrough,
        $.italic,
        $.code,
        $.math,
        $.ref_group,
        $.reference,
        $.id_shorthand,
        $.link,
        $.eval,
        $.keyword,
        $.word
      ),

    bold: ($) => token(choice(seq("**", /[^*\n]+/, "**"), seq("__", /[^_\n]+/, "__"))),
    italic: ($) =>
      token(prec(-1, choice(seq("*", /[^*\n]+/, "*"), seq("_", /[^_\n]+/, "_")))),
    strikethrough: ($) => token(seq("~~", /[^~\n]+/, "~~")),
    code: ($) => token(choice(seq("``", /[^\n]*?/, "``"), seq("`", /[^`\n]+/, "`"))),
    math: ($) => token(seq("$", /[^$\n]+/, "$")),

    // bare `@name` reference shorthand (the `@` replaces the leading `:`; a
    // mid-word `@`, e.g. an email, is not matched thanks to the preceding token
    // boundary the lexer already enforces). An optional display selector follows
    // (@disc009/iss-refdisplay): `:attr` an attribute, `|"alias"` a string alias,
    // `|command` a renderer command.
    reference: ($) =>
      token(prec(1, seq("@", /[A-Za-z][A-Za-z0-9/_-]*(\.[A-Za-z0-9/_-]+)*/,
                        optional(choice(/:[A-Za-z][A-Za-z0-9*+!?_-]*/,
                                        seq("|", /"[^"\n]*"/),
                                        seq("|", /[^\s\]|]+/)))))),

    // `[@a @b]` / `[@id|spaced display]` bracketed reference group
    ref_group: ($) => token(prec(2, seq("[@", /[^\]\n]*/, "]"))),

    // `{#id}` attribute shorthand for `{:id :id}` (id-only common case; a
    // multi-key `{#id …}` falls back to plain tokens in this shallow grammar)
    id_shorthand: ($) => token(prec(3, seq("{#", /[A-Za-z][A-Za-z0-9._*+!?-]*/, "}"))),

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
