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
 * The external scanner decides held blocks and where a head ends; otherwise
 * whitespace and line breaks are tokens, so a marker is
 * only valid at the start of a line and an emphasis span can neither start nor
 * end with whitespace; a word swallows its intraword underscores and a glued
 * `@`, and a word followed by `_` is its own token, so an underscore that
 * follows a letter can close a span and never open one. Where a delimiter could
 * open a span or stay text, both are tried (conflicts) and the span wins
 * (dynamic precedence), as the parser opens a span whenever it can close it.
 *
 * Validate with `tree-sitter generate`; the conformance corpus runs it
 * (test/golden/highlight-*, bb test).
 */

const NAME = /[A-Za-z]([A-Za-z0-9\/_-]*[A-Za-z0-9\/-])?(\.([A-Za-z0-9\/_-]*[A-Za-z0-9\/-]))*/;
const TOK = '[^\\s,;()\\[\\]{}"]';
const WORD = '[\\p{L}\\p{N}]+([_\\/.\\-]+[\\p{L}\\p{N}]+|[_\\/.\\-]*@[\\p{L}\\p{N}_\\/.\\-]*)*';
// a line of a fence's body: any but one of its three backticks alone
const LINE = '[ \\t]*([^ \\t`\\n][^\\n]*|`([^`\\n][^\\n]*)?|``([^`\\n][^\\n]*)?|```[ \\t]*[^ \\t\\r\\n][^\\n]*)?\\r?\\n';
const DLINE = '[ \\t]*([^ \\t$\\n][^\\n]*|\\$([^$\\n][^\\n]*)?)?\\r?\\n';

const sep1 = (rule, by) => seq(rule, repeat(seq(by, rule)));

// an inline block, and the attachment glued to it, which is the block's
// (@parser/attach-glued): the parse that keeps them together wins
const glued = ($, ...items) => choice(seq(...items), prec.dynamic(3, seq(...items, $.attachment)));

module.exports = grammar({
  name: 'medl',

  extras: () => [],

  // the line structure of held blocks, decided by src/scanner.c
  externals: $ => [$._held_start, $._held_line, $._held_end, $._head_end, $._error_sentinel],

  conflicts: $ => [
    [$._atom, $.group, $.block, $._eval_block],
    [$.link, $.group, $.block, $._eval_block],
    [$._soft_nl, $.group, $.block, $._eval_block],
    [$._atom, $.link, $.group, $.block, $._eval_block],
    [$._data],
    [$.block, $._data],
    [$.attachment, $._medn_item],
    [$.group],
    [$.block, $._medn_item],
    [$._medn_item],
    [$.link],
    [$.strikethrough],
    [$.strong],
    [$.emphasis],
    [$._soft_nl],
    [$._trailing, $.inline_block],
    [$._trailing, $.opener_line],
    [$.eval],
    [$.reference, $._group_ref],
    [$._atom, $.group, $.block],
    [$.link, $.group, $.block],
    [$._soft_nl, $.group, $.block],
    [$.inline_block],
    [$.opener_line, $.inline_block],
    [$.math],
    [$.code],
    [$._atom, $.link, $.group],
    [$._atom, $.link, $.group, $.block],
    [$._atom, $.strong], [$._atom, $.emphasis], [$._atom, $.strikethrough],
    [$._atom, $.link], [$._atom, $.attachment], [$._atom, $.table_row],
    [$._items], [$.head], [$._inner], [$.reference], [$._prose],
    [$.heading_line], [$.opener_line], [$.list_item_line],
    [$._block_rest, $._medn_item],
    [$._eval_block, $._medn_item],
  ],

  rules: {
    document: $ => seq(optional($._line), repeat(seq($._nl, optional($._line)))),

    _nl: () => /\r?\n/,
    _ws: () => /[ \t]+/,

    // --- lines: a line's marker decides what it is ----------------------------
    _line: $ => choice($.held_block, seq(optional($._ws), $._line_body)),
    _line_body: $ => choice(
      $.heading_line, $.list_item_line, $.quote_line, $.table_row, $.separator_row, $._prose),

    heading_line: $ => seq($.heading_marker, optional($.head), optional($._trailing)),
    heading_marker: () => token(prec(5, /#+[ \t]+/)),

    // what follows a head on its line, outside it: attachments and a comment.
    // The scanner says where it starts (_head_end), so that a space in a head
    // never leaves the parser two ways to read the rest of the line.
    _trailing: $ => seq($._head_end, repeat(choice($._ws, $.attachment)), optional($.comment)),

    head: $ => seq($._atom, repeat(seq(repeat(choice($._ws, $.attachment)), $._atom))),

    list_item_line: $ => seq($.list_marker, optional(seq($.task_box, optional($._ws))), optional($._prose)),
    list_marker: () => token(prec(5, /([-*]|[0-9]+\.)[ \t]+/)),
    task_box: () => token(prec(5, /\[[ xX]\]/)),

    quote_line: $ => seq($.quote_marker, optional(choice($._line_body, $.fence, $.math_fence, $.opener_line))),
    quote_marker: () => token(prec(5, '> ')),

    table_row: $ => prec.dynamic(1, seq('|', repeat1(seq(repeat(choice($._atom, $._ws, $.attachment)), '|')), optional($._ws))),
    separator_row: () => token(prec(6, /\|([ \t]*:?-+:?[ \t]*\|)+[ \t]*/)),

    fence: $ => seq($.fence_open, optional(seq(optional($._ws), $.attachment)), $.fence_rest),
    fence_open: () => token(prec(6, /```[^\s`{]*/)),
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
    _held_child: $ => choice($.held_block, seq(optional($._ws), $._line_body)),

    _prose: $ => choice($._items, $.comment),
    _items: $ => seq($._pitem, repeat(seq(optional($._ws), $._pitem)), optional(seq($._ws, optional($.comment)))),
    _pitem: $ => choice($._atom, $.attachment),

    // --- prose ------------------------------------------------------------------
    _atom: $ => choice(
      $.word, $.word_us, $.word_us2, $._punct, $.escape,
      $.code, $.math, $.eval, $.inline_block, $.group, $.link, $.reference,
      $.strong, $.emphasis, $.strikethrough,
      // a delimiter that opens nothing stays text
      '*', '**', '_', '__', '~~', '[', ']', '{', '}', '(', ')', '|', '!', '@', '>', '#', '-', ','),


    word: () => token(new RegExp(WORD)),
    word_us: () => token(new RegExp(WORD + '_')),
    word_us2: () => token(new RegExp(WORD + '__')),
    _punct: () => token(prec(-1, /[^\s\p{L}\p{N}]/)),
    escape: () => token(prec(3, /\\[!-\/:-@\[-`{-~]/)),
    comment: () => token(prec(3, /;;[^\n]*/)),

    // a run of one, two or three backticks to the next run of as many
    // (@parser/inline-pairs): the text of two or three starts with no
    // backtick, so that it never opens inside a longer run, and three, which a
    // fence's line would start, stay on their line
    code: $ => glued($, choice(
      token(prec(2, /`[^`]+`/)),
      token(prec(2, /``[^`]([^`]|`[^`])*``/)),
      token(prec(2, /```[^`\n]([^`\n]|`[^`\n]|``[^`\n])*```/)))),
    math: $ => glued($, token(prec(2, /\$([^$\\]|\\.)*\$/))),

    eval: $ => glued($, '!(', repeat($._clj), ')'),
    _clj: $ => choice(/[^()"\\]+/, /\\./, /"([^"\\]|\\.)*"/, seq('(', repeat($._clj), ')')),

    // content of a span: starts and ends with something that is not whitespace
    _inner: $ => seq($._atom, repeat(seq(repeat(choice($._ws, $._soft_nl, $.attachment)), $._atom))),
    _soft_nl: $ => seq(optional($._held_line), $._nl, optional($._ws)),

    strong: $ => prec.dynamic(2, choice(
      glued($, '**', $._inner, '**'),
      glued($, '__', choice(seq($._inner, choice('__', $.word_us2)), $.word_us2)))),
    emphasis: $ => prec.dynamic(2, choice(
      glued($, '*', $._inner, '*'),
      glued($, '_', choice(seq($._inner, choice('_', $.word_us)), $.word_us)))),
    strikethrough: $ => prec.dynamic(2, glued($, '~~', $._inner, '~~')),

    link: $ => prec.dynamic(1, glued($, '[', repeat(choice($._atom, $._ws, $._soft_nl)), '](', optional($.url), ')')),
    url: () => /[^)]+/,

    // a name may end in underscores only where they close no span
    reference: $ => choice(
      glued($, $.ref_name, optional($.display)),
      prec.dynamic(1, glued($, $.ref_name, token.immediate(/_+/), optional($.display)))),
    ref_name: () => token(prec(2, seq('@', NAME))),
    display: () => token.immediate(prec(2, choice(/\|"([^"\\]|\\.)*"/, /\|[^\s\]}{\[("|]*[^\s\]}{\[("|.,;:!?)']/))),

    group: $ => prec.dynamic(2, glued($, '[', optional($._mws), sep1($._group_ref, $._mws), optional($._mws),
                    optional($.group_display), ']')),
    _group_ref: $ => seq($.ref_name, optional($.display), optional($.string)),
    group_display: () => token(prec(3, /\|[^\]@"\s][^\]@]*\s[^\]@]*|\|[ \t]+[^\]@]*/)),

    attachment: $ => prec.dynamic(1, seq('{', optional($._mws), choice($.id, $.flag, $.key), repeat($._medn), optional($._mws), '}')),

    inline_block: $ => glued($, $.block),

    // --- medn: inside a bracketed block and an attachment ------------------------
    block: $ => choice($._eval_block, seq('[', optional($._mws), $.tag, $._block_rest)),
    _eval_block: $ => seq('[', optional($._mws), alias($.eval_tag, $.tag), repeat(choice($._medn_item, $.clj_list)), optional($._mws), ']'),
    _block_rest: $ => seq(repeat(choice($._medn_item, $.data_list)), optional($._mws), ']'),
    tag: () => token(prec(1, new RegExp(':[A-Za-z]' + TOK + '*'))),
    eval_tag: () => token(prec(1, ':eval')),
    clj_list: $ => seq('(', repeat($._clj), ')'),

    _mws: $ => repeat1(choice(seq($._ws, optional($.comment)), ',', $._nl)),
    _medn: $ => choice($._medn_item, $.data_list),
    _medn_item: $ => choice(
      $._mws, $.string, $.block, $.group, $.data_vector, $.data_map, $.data_set,
      $.id, $.flag, $.key, $.reference, $.code, $.math, $.tagged, $.datum),

    string: () => token(prec(2, /"([^"\\]|\\.)*"/)),
    id: () => token(prec(3, new RegExp('#[A-Za-z][^\\s,;()\\[\\]{}"/]*'))),
    tagged: () => token(prec(4, new RegExp('#(inst|uuid)|#[A-Za-z]' + TOK + '*/' + TOK + '+'))),
    flag: () => token(prec(3, new RegExp('\\.[A-Za-z]' + TOK + '*'))),
    key: () => token(prec(4, new RegExp(':[A-Za-z]' + TOK + '*:'))),
    datum: () => token(prec(0, new RegExp('[^\\s,;()\\[\\]{}"#.@`$]' + TOK + '*|#_|##' + TOK + '+'))),

    data_vector: $ => seq('[', repeat($._data), ']'),
    data_map: $ => seq('{', repeat($._data), '}'),
    data_list: $ => seq('(', repeat($._data), ')'),
    data_set: $ => seq('#{', repeat($._data), '}'),
    _data: $ => choice($._mws, $.string, $.data_vector, $.data_map, $.data_list, $.data_set,
                       $.tagged, $.datum, alias($.tag, $.datum), alias($.key, $.datum), alias($.id, $.datum), alias($.flag, $.datum)),
  },
});
