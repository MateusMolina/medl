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
 * (@highlight/highlight-restart), fixed emphasis delimiters (**, _, ~~),
 * code/math spans, and the braces of a `{…}` span.
 *
 * Validate with `tree-sitter generate`; the conformance corpus runs it
 * (test/corpus/highlight-*, bb test).
 */

// a bare name (@parser/bare-name), ending in no @parser/ref-punctuation (`. : ! ? _ *`)
const NAME_CHAR = '[\\p{L}\\p{N}.*+!\\-_?$%&=<>:#/]';
const NAME_END  = '[\\p{L}\\p{N}+\\-$%&=<>#/]';
const REF_NAME  = new RegExp('@[\\p{L}\\p{N}](' + NAME_CHAR + '*' + NAME_END + ')?');
const ID_CHAR   = '[\\p{L}\\p{N}.*+!\\-_?$%&=<>:#]';
const ID_END    = '[\\p{L}\\p{N}+\\-$%&=<>#]';
const ID_NAME   = new RegExp('::[\\p{L}\\p{N}](' + ID_CHAR + '*' + ID_END + ')?');

// a URI scheme for `@[…]` links (@parser/ref-url)
const SCHEME = '([A-Za-z][A-Za-z0-9+.-]*://|mailto:)';
const TOK = '[^\\s,;()\\[\\]{}"]';
// a keyword token stopping before `::` (@parser/medn-content)
const KW_REST = '(?:[^\\s,;()\\[\\]{}":]|:[^\\s,;()\\[\\]{}":])*';
// a word swallows glued `@` (@parser/ref-glued), glued `::` (@parser/id-glued),
// and intraword underscores (@parser/partner-emphasis), but not `@[` or a
// closing `_` before `@` or `::`
const WORD = '([\\p{L}\\p{N}]+|:::+|[_\\/.\\-]+::|_@[\\p{L}\\p{N}_\\/.\\-:]+)([_\\/.\\-]+[\\p{L}\\p{N}]+|[\\/.\\-]*@[\\p{L}\\p{N}_\\/.\\-:]+|[\\/.\\-:]*::[\\p{L}\\p{N}_\\/.\\-:]+)*';
// a line of a code fence's body: any except `^[ \t]*```([ \t]*$|\[|::)`
const LINE = '[ \\t]*([^ \\t`\\n][^\\n]*|`([^`\\n][^\\n]*)?|``([^`\\n][^\\n]*)?|```([^ \\t\\[:\\r\\n][^\\n]*|:([^:\\n][^\\n]*)?|[ \\t]+[^ \\t\\r\\n][^\\n]*))?\\r?\\n';
// a line of a math fence's body: any except `^[ \t]*\$\$([ \t]*$|\[|::)`
const DLINE = '[ \\t]*([^ \\t$\\n][^\\n]*|\\$([^$\\n][^\\n]*)?|\\$\\$([^ \\t\\[:\\r\\n][^\\n]*|:([^:\\n][^\\n]*)?|[ \\t]+[^ \\t\\r\\n][^\\n]*))?\\r?\\n';

const sep1 = (rule, by) => seq(rule, repeat(seq(by, rule)));

// an inline block, and zero or more brackets, `{…}` spans or `::name` ids glued
// to it (@parser/glued): dynamic precedence keeps the full chain together
const glued = ($, ...items) => choice(
  seq(...items),
  prec.dynamic(3, seq(...items, $._glued_chain)));

module.exports = grammar({
  name: 'medl',

  extras: () => [],

  // line structure, restart continuation, emphasis delimiters, code/math spans,
  // the braces of a `{…}` span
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
    $._brace_o, $._brace_glued, $._brace_c,
    $._error_sentinel,
  ],

  conflicts: $ => [
    [$._atom, $.block_row],
    [$._medn_seq_item],
    [$._medn_map_item],
    [$.group],
    [$.link],
    [$.reference],
    [$.bare_id],
    [$.span],
    [$.strikethrough],
    [$.strong],
    [$.emphasis],
    [$.inline_block],
    [$.math],
    [$.code],
    [$.head],
    [$._block_rest, $._medn_seq_item],
    [$._id_head_rest, $._medn_seq_item],
    [$._ref_head_rest, $._medn_seq_item],
    [$._link_head_rest, $._medn_seq_item],
  ],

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

    _fence_item: $ => choice($._prose_bracket, $.id),

    fence: $ => seq(
      $.fence_open,
      repeat(seq(optional($._ws), $._fence_item)),
      $.fence_body,
      optional(seq($.fence_close, repeat($._fence_item), optional($._ws)))),
    fence_open: () => token(prec(6, /```(?:[^\s`\[:]|(:[^\s`\[:]))*/)),
    fence_body: () => token(seq(/[ \t]*\r?\n/, repeat(new RegExp(LINE)))),
    fence_close: () => token(prec(7, /[ \t]*```/)),

    math_fence: $ => seq(
      $.math_open,
      repeat(seq(optional($._ws), $._fence_item)),
      $.math_body,
      optional(seq($.math_close, repeat($._fence_item), optional($._ws)))),
    math_open: () => token(prec(6, /\$\$/)),
    math_body: () => token(seq(/[ \t]*\r?\n/, repeat(new RegExp(DLINE)))),
    math_close: () => token(prec(7, /[ \t]*\$\$/)),

    // a line that starts with a bracketed block: the block (with glued items) and its head
    opener_line: $ => seq($.inline_block, optional(seq($._ws, $.head)), optional($._ws)),

    // A fence, or a line that starts with a block, and the more indented lines
    // below it that write its children (@parser/source-range)
    held_block: $ => seq(
      $._held_start, optional($._ws), choice($.fence, $.math_fence, $.opener_line),
      repeat(seq($._held_line, $._nl, repeat(seq(optional($._ws), $._nl)), $._held_child)),
      $._held_end),
    _held_child: $ => seq($._line_start, choice($.held_block, seq(optional($._ws), $._line_body))),

    _prose: $ => seq(choice($._atom, $.comment), repeat(choice(seq(optional($._ws), $._atom), seq($._ws, $.comment))), optional($._ws)),

    // a `;;…` comment (@parser/comment-open, @parser/comment-end)
    comment: $ => $._comment,
    _nested_comment: $ => alias($._comment_nested, $.comment),

    // --- prose ------------------------------------------------------------------
    _atom: $ => choice(
      $.word, $._punct, $.escape,
      $.code, $.math, $.bare_id, $.inline_block, $.block_row, $.span, $.group, $.link, $.reference,
      $.strong, $.emphasis, $.strikethrough,
      // a delimiter that opens nothing stays text
      '*', '**', '_', '~~', '[', ']', '{', '}', '(', ')', '|', '!', '@', '#', '-', ',', ':'),

    word: () => token(new RegExp(WORD)),
    _punct: () => token(prec(-1, /[^\s\p{L}\p{N}]/)),
    escape: () => token(prec(3, /\\[!-\/:-@\[-`{-~]/)),

    // a run of backticks to the next run of as many, and a `$` to the next `$`
    code: $ => glued($, choice($._code_whole,
      seq($._code_first, repeat(seq($._text_nl, $._code_mid)), $._text_nl, $._code_last))),
    math: $ => glued($, choice($._math_whole,
      seq($._math_first, repeat(seq($._text_nl, $._math_mid)), $._text_nl, $._math_last))),

    // content of an emphasis span: starts and ends with something that is not whitespace
    _inner: $ => seq($._atom, repeat(seq(repeat(choice($._ws, $._text_nl)), $._atom))),

    strong: $ => glued($, $._star_o, $._inner, $._star_c),
    emphasis: $ => glued($, $._us_o, $._inner, $._us_c),
    strikethrough: $ => glued($, $._tilde_o, $._inner, $._tilde_c),

    // `{…}` inline span (@parser/inline-pairs): braces unclassed, supports glued items. The
    // scanner says which `{` opens one and which `}` ends it (@parser/partner-braces)
    span: $ => glued($, $._brace_o, $._span_rest),
    glued_span: $ => seq($._brace_glued, $._span_rest),
    _span_rest: $ => seq(optional($._nested_comment), repeat(choice(seq($._ws, optional($._nested_comment)), seq($._text_nl, optional($._nested_comment)), $._atom)), $._brace_c),

    // a link (@parser/ref-url), in `@[…]`
    _link_raw: $ => seq('@[', optional($._mws), $.url_item, optional($._mws), ']'),
    link: $ => glued($, $._link_raw),
    url_item: () => token(prec(4, new RegExp(SCHEME + '[^\\s\\]]*'))),

    reference: $ => glued($, $.ref_name),
    ref_name: () => token(prec(2, REF_NAME)),

    // `@[…]` of references (@parser/ref-bracket)
    _group_raw: $ => seq('@[', optional($._mws), sep1($.bracket_name, $._mws), optional($._mws), ']'),
    group: $ => prec.dynamic(2, glued($, $._group_raw)),
    bracket_name: () => token(prec(2, new RegExp('[\\p{L}\\p{N}]' + NAME_CHAR + '*'))),

    _medn_link: $ => alias($._link_raw, $.link),
    _medn_group: $ => prec.dynamic(2, alias($._group_raw, $.group)),
    _medn_reference: $ => alias($.ref_name, $.reference),

    // `::name` (@parser/id-at)
    bare_id: $ => glued($, $.id),
    id: () => token(prec(3, ID_NAME)),

    _prose_bracket: $ => choice($.block, $.id_head_block, $.ref_head_block, $.link_head_block, $.block_row),
    _glued_item: $ => choice($._prose_bracket, $.id, $.glued_span),
    _glued_chain: $ => choice(
      prec.dynamic(3, $._glued_item),
      prec.left(1, prec.dynamic(3, seq($._glued_chain, $._glued_item)))),
    inline_block: $ => glued($, choice($.block, $.id_head_block, $.ref_head_block, $.link_head_block)),

    // a row of blocks in prose (`[[:a] [:b]]`, `[[:a] , #_ 1]`)
    block_row: $ => prec.dynamic(2, seq('[', optional($._mws), repeat1(seq($._row_item, optional($._mws))), ']')),
    _row_item: $ => choice($.block, $.id_head_block, $.ref_head_block, $.link_head_block, $._medn_reference, $._medn_group, $._medn_link, $.id, $.discard),

    // --- medn: inside a bracket -------------------------------------------------
    block: $ => prec(1, seq('[', optional($._mws), $.tag, $._block_rest)),
    _block_rest: $ => seq(repeat($._medn_seq_item), optional($._mws), ']'),

    id_head_block: $ => prec(2, seq('[', optional($._mws), $.id, $._id_head_rest)),
    _id_head_rest: $ => seq(repeat($._medn_seq_item), optional($._mws), ']'),

    ref_head_block: $ => prec(2, seq('[', optional($._mws), choice($.ref_name, $._medn_group), $._ref_head_rest)),
    _ref_head_rest: $ => seq(repeat($._medn_seq_item), optional($._mws), ']'),

    link_head_block: $ => prec(2, seq('[', optional($._mws), $._medn_link, $._link_head_rest)),
    _link_head_rest: $ => seq(repeat($._medn_seq_item), optional($._mws), ']'),

    tag: () => token(prec(1, new RegExp(':[^\\s,;()\\[\\]{}":]' + KW_REST))),

    edn_comment: () => token(prec(2, /;[^\n]*/)),
    _mws: $ => repeat1(choice($._ws, ',', $._text_nl, $.edn_comment)),

    discard: $ => prec(2, seq('#_', optional($._mws), $._discard_form)),
    _discard_form: $ => choice(
      alias($.string, $._d_atom),
      seq('[', repeat(choice($._ws, ',', $._text_nl, $.edn_comment, $._discard_form)), ']'),
      seq('(', repeat(choice($._ws, ',', $._text_nl, $.edn_comment, $._discard_form)), ')'),
      seq('{', repeat(choice($._ws, ',', $._text_nl, $.edn_comment, $._discard_form)), '}'),
      seq('#{', repeat(choice($._ws, ',', $._text_nl, $.edn_comment, $._discard_form)), '}'),
      alias($.datum, $._d_atom), alias($.word, $._d_atom),
      alias($.tag, $._d_atom), alias($.id, $._d_atom), alias($.ref_name, $._d_atom)),

    // `{{…}}` prose escape directly inside a block, vector or list (@parser/medn-prose)
    medn_prose: $ => prec(2, seq('{{', optional($._nested_comment), repeat(choice(seq($._ws, optional($._nested_comment)), seq($._text_nl, optional($._nested_comment)), $._atom)), '}}')),

    _medn_seq_item: $ => choice(
      $._mws, $.string, $.block, $.id_head_block, $.ref_head_block, $.link_head_block,
      $.medn_prose, $.discard,
      $._medn_group, $._medn_link, $._medn_reference, $.id,
      $.data_vector, $.data_map, $.data_list, $.data_set,
      $.datum, alias($.word, $.datum), alias($.tag, $.datum)),

    _medn_map_item: $ => choice(
      $._mws, $.string, $.block, $.id_head_block, $.ref_head_block, $.link_head_block,
      $.discard,
      $._medn_group, $._medn_link, $._medn_reference, $.id,
      $.data_vector, $.data_map, $.data_list, $.data_set,
      $.datum, alias($.word, $.datum), alias($.tag, $.datum)),

    // no blank line stands in a string, as none stands in its bracket (@parser/partner-break)
    string: () => token(prec(2, /"([^"\\\n]|\\[^\n]|\\?\n[ \t\r]*([^"\\\s]|\\[^\n]))*(\\?\n[ \t\r]*)?"/)),
    datum: () => token(prec(0, new RegExp('[^\\s,;()\\[\\]{}"@:]' + TOK + '*'))),

    data_vector: $ => prec.dynamic(1, seq('[', repeat($._medn_seq_item), ']')),
    data_list: $ => seq('(', repeat($._medn_seq_item), ')'),
    data_map: $ => seq('{', repeat($._medn_map_item), '}'),
    data_set: $ => seq('#{', repeat($._medn_map_item), '}'),
  },
});
