/**
 * Tree-sitter grammar for medl: a highlighter (spec/highlight.medl) for the
 * editors that highlight through tree-sitter (Neovim, Helix, Zed, Emacs).
 *
 * It reads a text as the parser does (spec/parser.medl) only as far as
 * highlighting needs: each part of @highlight/classes is a node, nested as the
 * parts nest, and queries/highlights.scm captures it; queries/classes.json maps
 * each capture to its class. Lines are not joined into paragraphs, lists or
 * tables: a line's marker is enough, except that a fence or a block of a
 * classed tag at column 0 holds the lines below it that write its children.
 *
 * No external scanner: whitespace and line breaks are tokens, so a marker is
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
const LINE = '[ \\t]*([^ \\t`\\n][^\\n]*|`([^`\\n][^\\n]*)?|``([^`\\n][^\\n]*)?)?\\r?\\n';
const DLINE = '[ \\t]*([^ \\t$\\n][^\\n]*|\\$([^$\\n][^\\n]*)?)?\\r?\\n';

const sep1 = (rule, by) => seq(rule, repeat(seq(by, rule)));

// an inline block, and the attachment glued to it, which is the block's
// (@parser/attach-glued): the parse that keeps them together wins
const glued = ($, ...items) => choice(seq(...items), prec.dynamic(3, seq(...items, $.attachment)));

module.exports = grammar({
  name: 'medl',

  extras: () => [],

  conflicts: $ => [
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
    [$.held_math_fence],
    [$.held_fence],
    [$.held_opener],
    [$._atom, $.link, $.group, $.block, $._eval_block, $._classed_block],
    [$.block, $.classed_block],
    [$._soft_nl, $.group, $.block, $._eval_block, $._classed_block],
    [$.link, $.group, $.block, $._eval_block, $._classed_block],
    [$._atom, $.group, $.block, $._eval_block, $._classed_block],
    [$._trailing, $.classed_opener_line],
    [$._block_rest, $._medn_item],
    [$._eval_block, $._medn_item],
    [$._line_body, $.held_fence], [$._line_body, $.held_math_fence], [$._line_body, $.held_opener],
  ],

  rules: {
    document: $ => seq(optional($._line), repeat(choice(
      seq($._nl, optional($._line)), seq($._nl_ws, optional($._line_body))))),

    // a line break, and a line break with the indentation of the next line,
    // one token so that a line below a block decides at once whether it is
    // more indented (held_opener)
    _nl: () => /\r?\n/,
    _nl_ws: () => token(/\r?\n[ \t]+/),
    _ws: () => /[ \t]+/,

    // --- lines: a line's marker decides what it is ----------------------------
    _line: $ => choice(seq(optional($._ws), $._line_body), $.held_fence, $.held_math_fence, $.held_opener),
    _line_body: $ => choice(
      $.heading_line, $.list_item_line, $.quote_line, $.table_row, $.separator_row,
      $.fence, $.math_fence, $.opener_line, $._prose),

    heading_line: $ => seq($.heading_marker, optional($.head), optional($._trailing)),
    heading_marker: () => token(prec(5, /#+[ \t]+/)),

    // what follows a head on its line: attachments and a comment, outside it
    _trailing: $ => choice(
      seq(repeat1(choice($._ws, $.attachment)), optional($.comment)),
      $.comment),

    // a comment after a space may follow wherever text may, so that both are
    // valid in one state and the longer token wins
    head: $ => seq($._atom, repeat(seq(repeat(choice($._ws, $.attachment)), $._atom)), optional(seq($._ws, $.comment))),

    list_item_line: $ => seq($.list_marker, optional(seq($.task_box, optional($._ws))), optional($._prose)),
    list_marker: () => token(prec(5, /([-*]|[0-9]+\.)[ \t]+/)),
    task_box: () => token(prec(5, /\[[ xX]\]/)),

    quote_line: $ => seq($.quote_marker, optional($._line_body)),
    quote_marker: () => token(prec(5, '> ')),

    table_row: $ => prec.dynamic(1, seq('|', repeat1(seq(repeat(choice($._atom, $._ws, $.attachment)), '|')), optional($._ws))),
    separator_row: () => token(prec(6, /\|([ \t]*:?-+:?[ \t]*\|)+[ \t]*/)),

    fence: $ => seq($.fence_open, optional(seq(optional($._ws), $.attachment)), $.fence_rest),
    fence_open: () => token(prec(6, /```[^\s`{]*/)),
    fence_rest: () => token(seq(/[ \t]*\r?\n/, repeat(new RegExp(LINE)), /[ \t]*(```[ \t]*)?/)),
    math_fence: () => token(prec(6, seq(/\$\$[ \t]*\r?\n/, repeat(new RegExp(DLINE)), /[ \t]*(\$\$[ \t]*)?/))),

    // a line that starts with a bracketed block: the block, its head, and what follows
    opener_line: $ => seq($.block, optional(seq($._ws, $.head)), optional($._trailing)),

    // A block at the start of a line, with the lines below it that write its
    // children (@parser/source-range): the attached lines right after it, and
    // the more indented lines, with the blank lines between them. Without an
    // external scanner the grammar cannot compare indentations, so it holds
    // them only for a block at column 0.
    // each line held adds to the parse's dynamic precedence, so that the block
    // holds every line it can
    _attached_line: $ => prec.dynamic(1, seq($._nl, choice(seq($.attachment, optional($._ws)), $.comment))),
    _child_line: $ => prec(2, prec.dynamic(1, seq($._nl_ws, $._line_body))),
    _blank_line: $ => choice($._nl, $._nl_ws),
    held_fence: $ => prec.dynamic(4, seq($.fence, $._held_lines)),
    held_math_fence: $ => prec.dynamic(4, seq($.math_fence, $._held_lines)),
    _held_lines: $ => repeat1(choice($._attached_line, $._child_line, seq(repeat1($._blank_line), $._child_line))),
    // only a block of a classed tag: the lines it holds take its class, and an
    // unclassed one gives them none
    classed_opener_line: $ => seq(alias($.classed_block, $.block), optional(seq($._ws, $.head)), optional($._trailing)),
    held_opener: $ => prec.dynamic(4, seq(alias($.classed_opener_line, $.opener_line), $._held_lines)),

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

    code: $ => glued($, choice(
      token(prec(2, /`[^`]+`/)),
      token(prec(2, /``([^`]|`[^`])+``/)))),
    math: $ => glued($, token(prec(2, /\$([^$\\]|\\.)*\$/))),

    eval: $ => glued($, '!(', repeat($._clj), ')'),
    _clj: $ => choice(/[^()"\\]+/, /\\./, /"([^"\\]|\\.)*"/, seq('(', repeat($._clj), ')')),

    // content of a span: starts and ends with something that is not whitespace
    _inner: $ => seq($._atom, repeat(seq(repeat(choice($._ws, $._soft_nl, $.attachment)), $._atom))),
    _soft_nl: $ => choice(seq($._nl, optional($._ws)), $._nl_ws),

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
    block: $ => choice($._eval_block, $._classed_block, seq('[', optional($._mws), $.tag, $._block_rest)),
    _eval_block: $ => seq('[', optional($._mws), alias($.eval_tag, $.tag), repeat(choice($._medn_item, $.clj_list)), optional($._mws), ']'),
    _classed_block: $ => seq('[', optional($._mws), alias($.classed_tag, $.tag), $._block_rest),
    _block_rest: $ => seq(repeat(choice($._medn_item, $.data_list)), optional($._mws), ']'),
    // a block whose tag @highlight/classes gives a class
    classed_block: $ => choice($._eval_block, $._classed_block),
    classed_tag: () => token(prec(1, /:(b|i|s|code|code-block|link|comment|h|refs?)/)),
    tag: () => token(prec(1, new RegExp(':[A-Za-z]' + TOK + '*'))),
    eval_tag: () => token(prec(1, ':eval')),
    clj_list: $ => seq('(', repeat($._clj), ')'),

    _mws: $ => repeat1(choice(seq($._ws, optional($.comment)), ',', $._nl, $._nl_ws)),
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
