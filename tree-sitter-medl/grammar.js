/**
 * Tree-sitter grammar for medl: a highlighter (spec/highlight.medl) for the
 * editors that highlight through tree-sitter (Neovim, Helix, Zed, Emacs).
 *
 * It reads a text as the parser does (spec/parser.medl) only as far as
 * highlighting needs: each part of @highlight/classes is a node, nested as the
 * parts nest, and queries/highlights.scm captures it; queries/classes.json maps
 * each capture to its class. Lines are not joined into paragraphs or lists: a
 * line's marker is enough, except that a fence, or a line that starts with a
 * block, holds the lines below it that write its children (held_block), as the
 * external scanner (src/scanner.c) decides.
 *
 * The external scanner decides held blocks, line continuation for restart
 * (@highlight/highlight-restart), fixed emphasis delimiters (**, _, ~~), and
 * code/math spans.
 *
 * Validate with `tree-sitter generate`; the conformance corpus runs it
 * (test/corpus/highlight-*, bb test).
 */

// a bare reference's name, ending in no @parser/ref-punctuation (@parser/ref-at)
const NAME = /[A-Za-z0-9]([A-Za-z0-9\/_.:*-]*[A-Za-z0-9\/-])?/;
// a URL after an `@`: to whitespace, `|` or `[`, ending in no
// @parser/ref-punctuation but a `)` that closes a `(` in it (@parser/ref-url)
const SCHEME = '([A-Za-z][A-Za-z0-9+.-]*://|mailto:)';
const URL = '@' + SCHEME + '([^\\s|\\[()]|\\([^\\s|\\[()]*\\))*([^\\s|\\[().,;:!?\\]}"\'_*~]|\\([^\\s|\\[()]*\\))';
const TOK = '[^\\s,;()\\[\\]{}"]';
// a word swallows a glued `@` and the name after it (@parser/ref-glued), and
// intraword underscores (@parser/partner-emphasis), but not `@[`
const WORD = '[\\p{L}\\p{N}]+([_\\/.\\-]+[\\p{L}\\p{N}]+|[_\\/.\\-]*@[\\p{L}\\p{N}_\\/.\\-]+)*';
// a line of a code fence's body: any except `^[ \t]*```([ \t]*$|\[...)`
const LINE = '[ \\t]*([^ \\t`\\n][^\\n]*|`([^`\\n][^\\n]*)?|``([^`\\n][^\\n]*)?|```[^ \\t\\[\\r\\n][^\\n]*|```[ \\t]+[^ \\t\\r\\n][^\\n]*)?\\r?\\n';
// a line of a math fence's body: any except `^[ \t]*\$\$([ \t]*$|\[...)`
const DLINE = '[ \\t]*([^ \\t$\\n][^\\n]*|\\$([^$\\n][^\\n]*)?|\\$\\$[^ \\t\\[\\r\\n][^\\n]*|\\$\\$[ \\t]+[^ \\t\\r\\n][^\\n]*)?\\r?\\n';

const sep1 = (rule, by) => seq(rule, repeat(seq(by, rule)));

// a reference's display word (@parser/ref-display): it runs to whitespace or
// `]` and does not end in punctuation. In an emphasis span it stops before the
// span's closer, as the parser finds the closer before it reads what the span
// holds.
const DCHAR = '[^\\s\\]}{\\[("|';
const display_word = (no, keep) => {
  const w = DCHAR + no + ']', l = DCHAR + no + '.,;:!?)\']';
  return keep
    ? new RegExp('\\|(' + w + '|' + keep + ')*(' + l + '|' + keep + ')')
    : new RegExp('\\|' + w + '*' + l);
};
const QUOTED = /\|"([^"\\]|\\.)*"/;
const display = (no, keep) => () => token.immediate(prec(2, choice(QUOTED, display_word(no, keep))));

// what a span holds, its references' and links' displays stopping before its closer;
// a `[…]` that is no block, no `[#name]` and glued to nothing is text (@parser/bracket)
const atoms = ($, ref, link, group) => choice(
  $.word, $._punct, $.escape,
  $.code, $.math, $.id_bracket, $.inline_block, $.span, group, link, ref,
  $.strong, $.emphasis, $.strikethrough,
  // a delimiter that opens nothing stays text
  '*', '**', '_', '~~', '[', ']', '{', '}', '(', ')', '|', '!', '@', '#', '-', ',');
const inner = ($, atom) => seq(atom, repeat(seq(repeat(choice($._ws, $._text_nl)), atom)));
const ref = ($, disp) => glued($, $.ref_name, optional(alias(disp, $.display)));
const link = ($, disp) => choice(
  glued($, $.url, optional(alias(disp, $.display))),
  glued($, '@[', optional($._mws), $.url_item, optional($._mws), ']', optional(alias(disp, $.display))));
// `@[…]` of references (@parser/ref-bracket), a display after its `]`
const group = ($, disp) => prec.dynamic(2, glued($, '@[', optional($._mws), sep1($._bracket_ref, $._mws),
                                                  optional($._mws), ']', optional(alias(disp, $.display))));

// an inline block, and zero or more brackets glued to it (@parser/bracket-glued):
// each glued bracket absorbed into the chain adds dynamic precedence so the
// parse that keeps the full chain together always wins
const glued = ($, ...items) => choice(
  seq(...items),
  prec.dynamic(3, seq(...items, $._glued_chain)));

const conflicts = $ => [
  [$._atom, $.span],
  [$._medn_seq_item],
  [$._medn_map_item],
  [$.group],
  [$.link],
  [$.reference],
  [$.strikethrough],
  [$.strong],
  [$.emphasis],
  [$.inline_block],
  [$.math],
  [$.code],
  [$._inner],
  [$.head],
  [$._block_rest, $._medn_seq_item],
];

module.exports = grammar({
  name: 'medl',

  extras: () => [],

  // line structure, restart continuation, emphasis delimiters, code/math spans
  externals: $ => [
    $._held_start, $._held_line, $._held_end,
    $._star_o, $._star_c,
    $._us_o, $._us_c,
    $._tilde_o, $._tilde_c,
    $._heading_alone,
    $._line_start, $._text_nl,
    $._code_whole, $._code_first, $._code_mid, $._code_last,
    $._math_whole, $._math_first, $._math_mid, $._math_last,
    $._comment, $._comment_nested,
    $._error_sentinel,
  ],

  // each span's atoms and references conflict as the plain ones do
  conflicts: $ => {
    const base = conflicts($);
    const variants = [
      ['_atom', ['_atom_us', '_atom_star', '_atom_tilde']],
      ['reference', ['_reference_us', '_reference_star', '_reference_tilde']],
      ['link', ['_link_us', '_link_star', '_link_tilde']],
      ['group', ['_group_us', '_group_star', '_group_tilde']],
    ];
    const extra = [];
    for (const c of base)
      for (const [from, tos] of variants)
        if (c.some(r => r.name === from))
          for (const to of tos) extra.push(c.map(r => (r.name === from ? $[to] : r)));
    return base.concat(extra);
  },

  rules: {
    document: $ => seq(optional($._line), repeat(seq($._nl, optional($._line)))),

    _nl: () => /\r?\n/,
    _ws: () => /[ \t]+/,

    // --- lines: a line's marker decides what it is ----------------------------
    _line: $ => seq($._line_start, choice($.held_block, seq(optional($._ws), $._line_body))),
    _line_body: $ => choice($.heading_line, $.list_item_line, $._prose),

    // a heading marker may end its line (@parser/markers)
    heading_line: $ => choice(
      seq($.heading_marker, optional($.head)),
      alias($._heading_alone, $.heading_marker)),
    heading_marker: () => token(prec(5, /#+[ \t]+/)),

    head: $ => seq(choice($._atom, $.comment), repeat(choice(seq(optional($._ws), $._atom), seq($._ws, $.comment))), optional($._ws)),

    list_item_line: $ => seq($.list_marker, optional($._prose)),
    list_marker: () => token(prec(5, /(-|[0-9]+\.)[ \t]+/)),

    fence: $ => seq(
      $.fence_open,
      repeat(seq(optional($._ws), $._bracket)),
      $.fence_body,
      optional(seq($.fence_close, repeat($._bracket), optional($._ws)))),
    fence_open: () => token(prec(6, /```[^\s`\[]*/)),
    fence_body: () => token(seq(/[ \t]*\r?\n/, repeat(new RegExp(LINE)))),
    fence_close: () => token(prec(7, /[ \t]*```/)),

    math_fence: $ => seq(
      $.math_open,
      repeat(seq(optional($._ws), $._bracket)),
      $.math_body,
      optional(seq($.math_close, repeat($._bracket), optional($._ws)))),
    math_open: () => token(prec(6, /\$\$/)),
    math_body: () => token(seq(/[ \t]*\r?\n/, repeat(new RegExp(DLINE)))),
    math_close: () => token(prec(7, /[ \t]*\$\$/)),

    // a line that starts with a bracketed block: the block (with glued brackets) and its head
    opener_line: $ => seq($.inline_block, optional(seq($._ws, $.head)), optional($._ws)),

    // A fence, or a line that starts with a block, and the more indented lines
    // below it that write its children (@parser/source-range)
    held_block: $ => seq(
      $._held_start, optional($._ws), choice($.fence, $.math_fence, $.opener_line),
      repeat(seq($._held_line, $._nl, repeat(seq(optional($._ws), $._nl)), $._held_child)),
      $._held_end),
    _held_child: $ => seq($._line_start, choice($.held_block, seq(optional($._ws), $._line_body))),

    _prose: $ => seq(choice($._atom, $.comment), repeat(choice(seq(optional($._ws), $._atom), seq($._ws, $.comment))), optional($._ws)),

    // a `;;…` comment (@parser/comment-open, @parser/comment-end): the scanner reads
    // it where the grammar allows one, at the start of a line or part, or after whitespace;
    // in a `{…}` or `{{…}}` it stops before the closing brace
    comment: $ => $._comment,
    _nested_comment: $ => alias($._comment_nested, $.comment),

    // --- prose ------------------------------------------------------------------
    _atom: $ => atoms($, $.reference, $.link, $.group),
    _atom_us: $ => atoms($, alias($._reference_us, $.reference), alias($._link_us, $.link), alias($._group_us, $.group)),
    _atom_star: $ => atoms($, alias($._reference_star, $.reference), alias($._link_star, $.link), alias($._group_star, $.group)),
    _atom_tilde: $ => atoms($, alias($._reference_tilde, $.reference), alias($._link_tilde, $.link), alias($._group_tilde, $.group)),

    word: () => token(new RegExp(WORD)),
    _punct: () => token(prec(-1, /[^\s\p{L}\p{N}]/)),
    escape: () => token(prec(3, /\\[!-\/:-@\[-`{-~]/)),

    // a run of backticks to the next run of as many, and a `$` to the next `$`
    code: $ => glued($, choice($._code_whole,
      seq($._code_first, repeat(seq($._text_nl, $._code_mid)), $._text_nl, $._code_last))),
    math: $ => glued($, choice($._math_whole,
      seq($._math_first, repeat(seq($._text_nl, $._math_mid)), $._text_nl, $._math_last))),

    // content of an emphasis span: starts and ends with something that is not whitespace
    _inner: $ => inner($, $._atom),
    _inner_us: $ => inner($, $._atom_us),
    _inner_star: $ => inner($, $._atom_star),
    _inner_tilde: $ => inner($, $._atom_tilde),

    strong: $ => glued($, $._star_o, $._inner_star, $._star_c),
    emphasis: $ => glued($, $._us_o, $._inner_us, $._us_c),
    strikethrough: $ => glued($, $._tilde_o, $._inner_tilde, $._tilde_c),

    // `{…}` inline span (@parser/inline-pairs): braces unclassed, supports glued brackets
    span: $ => glued($, '{', optional($._nested_comment), repeat(choice(seq($._ws, optional($._nested_comment)), seq($._text_nl, optional($._nested_comment)), $._atom)), '}'),

    // a link (@parser/ref-url), bare or in `@[…]`
    link: $ => link($, $.display),
    _link_us: $ => link($, $._display_us),
    _link_star: $ => link($, $._display_star),
    _link_tilde: $ => link($, $._display_tilde),
    url: () => token(prec(3, new RegExp(URL))),
    url_item: () => token(prec(4, new RegExp(SCHEME + '[^\\s\\]|]*'))),

    reference: $ => ref($, $.display),
    _reference_us: $ => ref($, $._display_us),
    _reference_star: $ => ref($, $._display_star),
    _reference_tilde: $ => ref($, $._display_tilde),
    ref_name: () => token(prec(2, seq('@', NAME))),
    display: display(''),
    _display_us: display('_', '_+[\\p{L}\\p{N}]'),
    _display_star: display('*'),
    _display_tilde: display('~'),

    group: $ => group($, $.display),
    _group_us: $ => group($, $._display_us),
    _group_star: $ => group($, $._display_star),
    _group_tilde: $ => group($, $._display_tilde),
    _bracket_ref: $ => seq(alias($.bracket_name, $.ref_name), optional($.display)),
    bracket_name: () => token(prec(2, /[A-Za-z0-9][A-Za-z0-9\/_.:*-]*/)),

    _bracket: $ => choice($.id_bracket, $.block, $.data_vector),
    _glued_chain: $ => choice(
      prec.dynamic(3, $._bracket),
      prec.left(1, prec.dynamic(3, seq($._glued_chain, $._bracket)))),
    inline_block: $ => glued($, $.block),

    // --- medn: inside a bracket -------------------------------------------------
    // `[#name]` (@parser/medn-id): a block `[:id :name]`, its `[` and `]` unclassed
    id_bracket: $ => prec(2, seq('[', optional($._mws), $.id, optional($._mws), ']')),

    block: $ => prec(1, seq('[', optional($._mws), $.tag, $._block_rest)),
    _block_rest: $ => seq(repeat($._medn_seq_item), optional($._mws), ']'),
    tag: () => token(prec(1, new RegExp(':[A-Za-z]' + TOK + '*'))),

    edn_comment: () => token(prec(2, /;[^\n]*/)),
    _mws: $ => repeat1(choice($._ws, ',', $._text_nl, $.edn_comment)),

    // `{{…}}` prose escape directly inside a block, vector or list (@parser/medn-prose)
    medn_prose: $ => prec(2, seq('{{', optional($._nested_comment), repeat(choice(seq($._ws, optional($._nested_comment)), seq($._text_nl, optional($._nested_comment)), $._atom)), '}}')),

    _medn_seq_item: $ => choice(
      $._mws, $.string, $.id_bracket, $.block, $.medn_prose,
      $.group, $.link, $.reference,
      $.data_vector, $.data_map, $.data_list, $.data_set,
      $.datum, alias($.word, $.datum), alias($.tag, $.datum), alias($.id, $.datum)),

    _medn_map_item: $ => choice(
      $._mws, $.string, $.id_bracket, $.block,
      $.group, $.link, $.reference,
      $.data_vector, $.data_map, $.data_list, $.data_set,
      $.datum, alias($.word, $.datum), alias($.tag, $.datum), alias($.id, $.datum)),

    string: () => token(prec(2, /"([^"\\]|\\.)*"/)),
    id: () => token(prec(3, /#([^_\s,;()\[\]{}"/#][^\s,;()\[\]{}"/]*|_[^\s,;()\[\]{}"/]+)/)),
    datum: () => token(prec(0, new RegExp('[^\\s,;()\\[\\]{}"@]' + TOK + '*'))),

    data_vector: $ => prec.dynamic(1, seq('[', repeat($._medn_seq_item), ']')),
    data_list: $ => seq('(', repeat($._medn_seq_item), ')'),
    data_map: $ => seq('{', repeat($._medn_map_item), '}'),
    data_set: $ => seq('#{', repeat($._medn_map_item), '}'),
  },
});
