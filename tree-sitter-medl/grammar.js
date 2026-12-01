/**
 * Tree-sitter grammar for medl: a highlighter (spec/highlight.medl) for the
 * editors that highlight through tree-sitter (Neovim, Helix, Zed, Emacs).
 *
 * It reads a text as the parser does (spec/parser.medl) only as far as
 * highlighting needs: each part of @highlight/classes is a node, nested as the
 * parts nest, and queries/highlights.scm captures it; queries/classes.json maps
 * each capture to its class. Lines are not joined into paragraphs, lists or
 * tables: a line's marker is enough, except that a fence, or a line that
 * starts with a block, holds the lines below it that write its children
 * (held_block), as the external scanner (src/scanner.c) decides.
 *
 * The external scanner decides held blocks, where a head ends, and how each
 * delimiter run pairs (@parser/closing-partner): it reads each character of a
 * run as the first or second character of an opening or closing delimiter, or
 * as text, so a span opens and closes where the parser's does. Otherwise
 * whitespace and line breaks are tokens, so a marker is only valid at the
 * start of a line and a span's content can neither start nor end with
 * whitespace, and a word swallows its intraword underscores and a glued `@`.
 *
 * Validate with `tree-sitter generate`; the conformance corpus runs it
 * (test/corpus/highlight-*, bb test).
 */

// a bare reference's name, ending in no @parser/ref-punctuation (@parser/ref-at)
const NAME = /[A-Za-z]([A-Za-z0-9\/_.:*-]*[A-Za-z0-9\/-])?/;
// a URL after an `@`: to whitespace, `|` or `[`, ending in no
// @parser/ref-punctuation but a `)` that closes a `(` in it (@parser/ref-url)
const SCHEME = '([A-Za-z][A-Za-z0-9+.-]*://|mailto:)';
const URL = '@' + SCHEME + '([^\\s|\\[()]|\\([^\\s|\\[()]*\\))*([^\\s|\\[().,;:!?\\]}"\'_*~]|\\([^\\s|\\[()]*\\))';
const TOK = '[^\\s,;()\\[\\]{}"]';
// a word swallows a glued `@` and the name after it (@parser/ref-glued), but
// not an `@[`, which is a reference wherever it stands
const WORD = '[\\p{L}\\p{N}]+([_\\/.\\-]+[\\p{L}\\p{N}]+|[_\\/.\\-]*@[\\p{L}\\p{N}_\\/.\\-]+)*';
// a line of a fence's body: any but one of its three backticks alone
const LINE = '[ \\t]*([^ \\t`\\n][^\\n]*|`([^`\\n][^\\n]*)?|``([^`\\n][^\\n]*)?|```[ \\t]*[^ \\t\\r\\n][^\\n]*)?\\r?\\n';
// the same, on a line of a quote, after its marker: never empty, no line break
const QLINE = '[ \\t]*([^ \\t`\\n][^\\n]*|`([^`\\n][^\\n]*)?|``([^`\\n][^\\n]*)?|```[ \\t]*[^ \\t\\r\\n][^\\n]*)|[ \\t]+';
const QDLINE = '[ \\t]*([^ \\t$\\n][^\\n]*|\\$([^$\\n][^\\n]*)?)|[ \\t]+';
const DLINE = '[ \\t]*([^ \\t$\\n][^\\n]*|\\$([^$\\n][^\\n]*)?)?\\r?\\n';

const sep1 = (rule, by) => seq(rule, repeat(seq(by, rule)));

// a reference's display word (@parser/ref-display): it runs to whitespace or
// `]` and does not end in punctuation. In an emphasis span it stops before the
// span's closer, as the parser finds the closer before it reads what the span
// holds: `_` closes unless a letter or digit follows it, `*` and `~` always.
const DCHAR = '[^\\s\\]}{\\[("|';
const display_word = (no, keep) => {
  const w = DCHAR + no + ']', l = DCHAR + no + '.,;:!?)\']';
  return keep
    ? new RegExp('\\|(' + w + '|' + keep + ')*(' + l + '|' + keep + ')')
    : new RegExp('\\|' + w + '*' + l);
};
const QUOTED = /\|"([^"\\]|\\.)*"/;
const display = (no, keep) => () => token.immediate(prec(2, choice(QUOTED, display_word(no, keep))));

// what a span holds, its references' and links' displays stopping before its closer
const atoms = ($, ref, link, group) => choice(
  $.word, $._punct, $.escape,
  $.code, $.math, $.inline_block, group, link, ref,
  $.strong, $.emphasis, $.strikethrough,
  // a delimiter that opens nothing stays text
  $._delim_text, '*', '**', '_', '__', '~~', '[', ']', '{', '}', '(', ')', '|', '!', '@', '>', '#', '-', ',');
const inner = ($, atom) => seq(atom, repeat(seq(repeat(choice($._ws, $._soft_nl, $.attachment)), atom)));
const ref = ($, disp) => glued($, $.ref_name, optional(alias(disp, $.display)));
const link = ($, disp) => choice(
  glued($, $.url, optional(alias(disp, $.display))),
  glued($, '@[', optional($._mws), $.url_item, optional($._mws), ']', optional(alias(disp, $.display))));
// `@[…]` of references (@parser/ref-bracket), a display after its `]`
const group = ($, disp) => prec.dynamic(2, glued($, '@[', optional($._mws), sep1($._bracket_ref, $._mws),
                                                  optional($._mws), ']', optional(alias(disp, $.display))));

// an inline block, and the attachment glued to it, which is the block's
// (@parser/attach-glued): the parse that keeps them together wins
const glued = ($, ...items) => choice(seq(...items), prec.dynamic(3, seq(...items, $.attachment)));

const conflicts = $ => [
    [$._atom, $.attachment, $.block],
    [$._data],
    [$.block, $._data],
    [$.attachment, $._medn_item],
    [$.group],
    [$.link],
    [$._medn_item],
    [$.strikethrough],
    [$.strong],
    [$.emphasis],
    [$._soft_nl],
    [$.inline_block],
    [$.opener_line, $.inline_block],
    [$.math],
    [$.code],
    [$._atom, $.attachment], [$._atom, $.table_row],
    [$._inner], [$.reference],
    [$._block_rest, $._medn_item],
    [$._atom, $.block],
    [$.quoted_fence], [$.quoted_math_fence],
];

module.exports = grammar({
  name: 'medl',

  extras: () => [],

  // the line structure of held blocks, decided by src/scanner.c
  externals: $ => [$._held_start, $._held_line, $._held_end, $._head_end,
                   $._star_o1, $._star_o2a, $._star_o2b, $._star_c1, $._star_c2a, $._star_c2b,
                   $._us_o1, $._us_o2a, $._us_o2b, $._us_c1, $._us_c2a, $._us_c2b,
                   $._tilde_o2a, $._tilde_o2b, $._tilde_c2a, $._tilde_c2b,
                   $._delim_text, $._heading_alone, $._quote_alone,
                   $._line_start, $._text_nl,
                   $._code_whole, $._code_first, $._code_mid, $._code_last,
                   $._math_whole, $._math_first, $._math_mid, $._math_last,
                   $._error_sentinel],

  // each span's atoms and references conflict as the plain ones do
  conflicts: $ => {
    const base = conflicts($);
    const variants = [['_atom', ['_atom_us', '_atom_star', '_atom_tilde']],
                      ['reference', ['_reference_us', '_reference_star', '_reference_tilde']],
                      ['link', ['_link_us', '_link_star', '_link_tilde']],
                      ['group', ['_group_us', '_group_star', '_group_tilde']]];
    // those a span's atoms or references never need (tree-sitter generate says which)
    const unneeded = new Set(['_atom table_row']);
    const skip = c => unneeded.has(c.map(r => r.name).join(' '));
    const extra = [];
    for (const c of base.filter(c => !skip(c)))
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
    // the scanner notes at the start of every line what text it holds
    // (_line_start), so that a span or a bracket goes on over a line break only
    // into a line that goes on with that text (_text_nl, @highlight/highlight-restart)
    _line: $ => seq($._line_start, choice($.held_block, seq(optional($._ws), $._line_body))),
    _line_body: $ => choice(
      $.heading_line, $.list_item_line, $.quote_line, $.table_row, $.separator_row, $._prose),

    // a marker may end its line (@parser/markers): the scanner sees that end
    heading_line: $ => choice(seq($.heading_marker, optional($.head), optional($._trailing)),
                              alias($._heading_alone, $.heading_marker)),
    heading_marker: () => token(prec(5, /#+[ \t]+/)),

    // what follows a head on its line, outside it: attachments and a comment.
    // The scanner says where it starts (_head_end), so that a space in a head
    // never leaves the parser two ways to read the rest of the line.
    _trailing: $ => seq($._head_end, repeat(choice($._ws, $.attachment)), optional($.comment)),

    head: $ => seq($._atom, repeat(seq(repeat(choice($._ws, $.attachment)), $._atom))),

    list_item_line: $ => seq($.list_marker, optional(seq($.task_box, optional($._ws))), optional($._prose)),
    list_marker: () => token(prec(5, /([-*]|[0-9]+\.)[ \t]+/)),
    task_box: () => token(prec(5, /\[[ xX]\]/)),

    quote_line: $ => choice(seq($.quote_marker, optional(choice($._line_body,
                              alias($.quoted_fence, $.fence), alias($.quoted_math_fence, $.math_fence), $.opener_line))),
                            alias($._quote_alone, $.quote_marker)),

    // a fence in a quote: each line after its first starts with the quote's
    // marker, which stays a marker (@highlight/highlight-class)
    // each line it holds weighs on the parse that keeps it, over the one that
    // reads the lines as quote lines of their own
    quoted_fence: $ => seq($.fence_open, optional(seq(optional($._ws), $.attachment)), optional($._ws),
      repeat(prec.dynamic(2, seq($._nl, $._quoted, optional(alias($._fence_line, $.fence_body))))),
      optional(prec.dynamic(2, seq($._nl, $._quoted, alias($._fence_close, $.fence_body))))),
    quoted_math_fence: $ => seq(alias($._math_open, $.fence_body),
      repeat(prec.dynamic(2, seq($._nl, $._quoted, optional(alias($._math_line, $.fence_body))))),
      optional(prec.dynamic(2, seq($._nl, $._quoted, alias($._math_close, $.fence_body))))),
    _quoted: $ => choice($.quote_marker, alias($._quote_alone, $.quote_marker)),
    _fence_line: () => token(prec(6, new RegExp(QLINE))),
    _fence_close: () => token(prec(7, /[ \t]*```[ \t]*/)),
    _math_open: () => token(prec(6, /\$\$[ \t]*/)),
    _math_line: () => token(prec(6, new RegExp(QDLINE))),
    _math_close: () => token(prec(7, /[ \t]*\$\$[ \t]*/)),
    quote_marker: () => token(prec(5, '> ')),

    table_row: $ => prec.dynamic(1, seq('|', repeat1(seq(repeat(choice($._atom, $._ws, $.attachment)), '|')), optional($._ws))),
    separator_row: () => token(prec(6, /\|([ \t]*:?-+:?[ \t]*\|)+[ \t]*/)),

    fence: $ => seq($.fence_open, optional(seq(optional($._ws), $.attachment)), $.fence_rest),
    fence_open: () => token(prec(6, /```[^\s`\[]*/)),
    fence_rest: () => token(seq(/[ \t]*\r?\n/, repeat(new RegExp(LINE)), /[ \t]*(```[ \t]*)?/)),
    math_fence: () => token(prec(6, seq(/\$\$[ \t]*\r?\n/, repeat(new RegExp(DLINE)), /[ \t]*(\$\$[ \t]*)?/))),

    // a line that starts with a bracketed block: the block, its head, and what follows
    opener_line: $ => seq($.block, optional(seq($._ws, $.head)), optional($._trailing)),

    // A fence, or a line that starts with a block, and the lines below it that
    // write its children (@parser/source-range): the scanner decides where it
    // starts, which lines it holds and where it ends, so that the grammar
    // reads a line that starts with a block one way only.
    held_block: $ => seq(
      $._held_start, optional($._ws), choice($.fence, $.math_fence, $.opener_line),
      repeat(seq($._held_line, $._nl, repeat(seq(optional($._ws), $._nl)), $._held_child)),
      $._held_end),
    _held_child: $ => seq($._line_start, choice($.held_block, seq(optional($._ws), $._line_body))),

    _prose: $ => choice($._items, $.comment),
    _items: $ => seq($._pitem, repeat(seq(optional($._ws), $._pitem)), optional(seq($._ws, optional($.comment)))),
    _pitem: $ => choice($._atom, $.attachment),

    // --- prose ------------------------------------------------------------------
    _atom: $ => atoms($, $.reference, $.link, $.group),
    _atom_us: $ => atoms($, alias($._reference_us, $.reference), alias($._link_us, $.link), alias($._group_us, $.group)),
    _atom_star: $ => atoms($, alias($._reference_star, $.reference), alias($._link_star, $.link), alias($._group_star, $.group)),
    _atom_tilde: $ => atoms($, alias($._reference_tilde, $.reference), alias($._link_tilde, $.link), alias($._group_tilde, $.group)),


    word: () => token(new RegExp(WORD)),
    _punct: () => token(prec(-1, /[^\s\p{L}\p{N}]/)),
    escape: () => token(prec(3, /\\[!-\/:-@\[-`{-~]/)),
    comment: () => token(prec(3, /;;[^\n]*/)),

    // a run of backticks to the next run of as many, and a `$` to the next
    // `$` (@parser/inline-pairs), in the span's own text: the scanner gives the
    // span whole, or its part on each line, a quote's marker between them
    code: $ => glued($, choice($._code_whole,
      seq($._code_first, repeat(seq($._soft_nl, $._code_mid)), $._soft_nl, $._code_last))),
    math: $ => glued($, choice($._math_whole,
      seq($._math_first, repeat(seq($._soft_nl, $._math_mid)), $._soft_nl, $._math_last))),

    // content of a span: starts and ends with something that is not whitespace
    _inner: $ => inner($, $._atom),
    _inner_us: $ => inner($, $._atom_us),
    _inner_star: $ => inner($, $._atom_star),
    _inner_tilde: $ => inner($, $._atom_tilde),
    _soft_nl: $ => seq($._text_nl, optional($._ws), optional($.quote_marker)),

    // each delimiter character a token of the scanner's
    strong: $ => choice(
      glued($, $._star_o2a, $._star_o2b, $._inner_star, $._star_c2a, $._star_c2b),
      glued($, $._us_o2a, $._us_o2b, $._inner_us, $._us_c2a, $._us_c2b)),
    emphasis: $ => choice(
      glued($, $._star_o1, $._inner_star, $._star_c1),
      glued($, $._us_o1, $._inner_us, $._us_c1)),
    strikethrough: $ => glued($, $._tilde_o2a, $._tilde_o2b, $._inner_tilde, $._tilde_c2a, $._tilde_c2b),

    // a link (@parser/ref-url), bare or in `@[…]`
    link: $ => link($, $.display),
    _link_us: $ => link($, $._display_us),
    _link_star: $ => link($, $._display_star),
    _link_tilde: $ => link($, $._display_tilde),
    url: () => token(prec(3, new RegExp(URL))),
    url_item: () => token(prec(4, new RegExp(SCHEME + '[^\\s\\]|]*'))),

    // a name may end in underscores only where they close no span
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
    bracket_name: () => token(prec(2, /[A-Za-z][A-Za-z0-9\/_.:*-]*/)),

    // its first item a `#name`, a block or an `@` (@parser/attachment)
    attachment: $ => prec.dynamic(1, seq('[', optional($._mws), choice($.id, $.block, $.reference, $.link, $.group),
                                         repeat($._medn), optional($._mws), ']')),

    inline_block: $ => glued($, $.block),

    // --- medn: inside a bracketed block and an attachment ------------------------
    block: $ => seq('[', optional($._mws), $.tag, $._block_rest),
    _block_rest: $ => seq(repeat(choice($._medn_item, $.data_list)), optional($._mws), ']'),
    tag: () => token(prec(1, new RegExp(':[A-Za-z]' + TOK + '*'))),

    _mws: $ => repeat1(choice(seq($._ws, optional($.comment)), ',', $._text_nl)),
    _medn: $ => choice($._medn_item, $.data_list),
    _medn_item: $ => choice(
      $._mws, $.string, $.block, $.group, $.link, $.data_vector, $.data_map, $.data_set,
      $.id, $.reference, $.code, $.math, $.tagged, $.datum),

    string: () => token(prec(2, /"([^"\\]|\\.)*"/)),
    id: () => token(prec(3, new RegExp('#[A-Za-z][^\\s,;()\\[\\]{}"/]*'))),
    tagged: () => token(prec(4, new RegExp('#(inst|uuid)|#[A-Za-z]' + TOK + '*/' + TOK + '+'))),
    datum: () => token(prec(0, new RegExp('[^\\s,;()\\[\\]{}"#@`$]' + TOK + '*|#_|##' + TOK + '+'))),

    data_vector: $ => seq('[', repeat($._data), ']'),
    data_map: $ => seq('{', repeat($._data), '}'),
    data_list: $ => seq('(', repeat($._data), ')'),
    data_set: $ => seq('#{', repeat($._data), '}'),
    _data: $ => choice($._mws, $.string, $.data_vector, $.data_map, $.data_list, $.data_set,
                       $.reference, $.link, $.group,
                       $.tagged, $.datum, alias($.tag, $.datum), alias($.id, $.datum)),
  },
});
