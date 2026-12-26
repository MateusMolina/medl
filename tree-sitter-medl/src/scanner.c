// External scanner for tree-sitter-medl: held blocks, restart continuation,
// fixed emphasis delimiters (**, _, ~~), code/math spans, and the braces of a
// `{…}` span.

#include "tree_sitter/parser.h"

#include <stdbool.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
#include <wctype.h>

enum TokenType {
  HELD_START, HELD_LINE, HELD_END,
  STAR_O, STAR_C,
  US_O, US_C,
  TILDE_O, TILDE_C,
  HEADING_ALONE,
  LINE_START, TEXT_NL,
  CODE_WHOLE, CODE_FIRST, CODE_MID, CODE_LAST,
  MATH_WHOLE, MATH_FIRST, MATH_MID, MATH_LAST,
  COMMENT, COMMENT_NESTED,
  BRACE_O, BRACE_GLUED, BRACE_C,
  ERROR_SENTINEL
};

// the kind of text a line holds (LINE_START)
enum TextKind { TEXT_PARA, TEXT_LINE, TEXT_BLOCK };

#define MAX_DEPTH 256
#define MAX_SCAN 100000
#define BUF_MAX 8192
#define RUNS_MAX 128
#define LINE_MAX 4096

typedef struct {
  uint32_t depth;
  uint16_t indents[MAX_DEPTH];
  // the indentations of the current line and of the lines it is nested in
  uint32_t ldepth;
  uint16_t lines[MAX_DEPTH];
  // the indentation of the text's last line, its kind, and any open code/math span
  uint16_t text_ind;
  uint8_t kind;
  uint8_t code_run;
  uint8_t in_math;
  uint16_t fence_col;
  int32_t buf[BUF_MAX];
  int32_t line[LINE_MAX];
} Scanner;

static inline void advance(TSLexer *lexer) { lexer->advance(lexer, false); }

static inline bool at_eol(TSLexer *lexer) {
  return lexer->eof(lexer) || lexer->lookahead == '\n' || lexer->lookahead == '\r';
}

static inline bool is_letter(int32_t c) {
  return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z');
}

static inline bool blank_char(int32_t c) { return c == ' ' || c == '\t' || c == '\r'; }

static uint32_t skip_indent(TSLexer *lexer, uint32_t col) {
  for (;;) {
    if (lexer->lookahead == ' ') {
      col += 1;
    } else if (lexer->lookahead == '\t') {
      col += 4 - col % 4;
    } else {
      return col;
    }
    advance(lexer);
  }
}

static void skip_eol(TSLexer *lexer) {
  if (lexer->lookahead == '\r') advance(lexer);
  if (lexer->lookahead == '\n') advance(lexer);
}

static inline bool is_name_char(int32_t c) {
  return iswalnum((wint_t)c) || c == '.' || c == '*' || c == '+' || c == '!' || c == '-' ||
         c == '_' || c == '?' || c == '$' || c == '%' || c == '&' || c == '=' || c == '<' ||
         c == '>' || c == ':' || c == '#' || c == '/';
}

static inline bool is_trailing_punct(int32_t c) {
  return c == '.' || c == ':' || c == '!' || c == '?' || c == '_' || c == '*';
}

// Skip zero or more balanced `[…]` brackets and `::name` ids on the current
// line (skipping strings inside brackets), separated by horizontal whitespace,
// up to EOL (@parser/fence).
static bool skip_fence_brackets_eol(TSLexer *lexer) {
  uint32_t n = 0;
  for (;;) {
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t') advance(lexer);
    if (at_eol(lexer)) return true;
    if (lexer->lookahead == ':') {
      advance(lexer);
      if (lexer->lookahead != ':') return false;
      advance(lexer);
      if (!iswalnum((wint_t)lexer->lookahead)) return false;
      int32_t last = 0;
      while (!at_eol(lexer) && is_name_char(lexer->lookahead) && n++ < MAX_SCAN) {
        last = lexer->lookahead;
        advance(lexer);
      }
      if (is_trailing_punct(last)) return false;
      continue;
    }
    if (lexer->lookahead != '[') return false;
    uint32_t depth = 1;
    advance(lexer);
    while (!at_eol(lexer) && depth > 0 && n++ < MAX_SCAN) {
      int32_t d = lexer->lookahead;
      if (d == '"') {
        advance(lexer);
        while (!at_eol(lexer) && lexer->lookahead != '"' && n++ < MAX_SCAN) {
          if (lexer->lookahead == '\\') advance(lexer);
          if (!at_eol(lexer)) advance(lexer);
        }
        if (at_eol(lexer)) return false;
      } else if (d == '[') {
        depth++;
      } else if (d == ']') {
        depth--;
      }
      advance(lexer);
    }
    if (depth != 0) return false;
  }
}

// Does a line that opens a held block start at the lexer: a code fence, a `$$`
// fence, or a balanced opener whose first item is a keyword, `::name` or `@…`?
static bool opens_held(TSLexer *lexer) {
  int32_t c = lexer->lookahead;
  if (c == '`') {
    for (int i = 0; i < 3; i++) {
      if (lexer->lookahead != '`') return false;
      advance(lexer);
    }
    while (!at_eol(lexer) && lexer->lookahead != ' ' && lexer->lookahead != '\t' &&
           lexer->lookahead != '`' && lexer->lookahead != '[') {
      if (lexer->lookahead == ':') {
        advance(lexer);
        if (lexer->lookahead == ':') {
          // `::` starts an id on the fence line: validate the id right here
          advance(lexer);
          if (!iswalnum((wint_t)lexer->lookahead)) return false;
          int32_t last = 0;
          uint32_t n = 0;
          while (!at_eol(lexer) && is_name_char(lexer->lookahead) && n++ < MAX_SCAN) {
            last = lexer->lookahead;
            advance(lexer);
          }
          if (is_trailing_punct(last)) return false;
          break;
        }
        continue;
      }
      advance(lexer);
    }
    return skip_fence_brackets_eol(lexer);
  }
  if (c == '$') {
    advance(lexer);
    if (lexer->lookahead != '$') return false;
    advance(lexer);
    return skip_fence_brackets_eol(lexer);
  }
  if (c == '[') {
    advance(lexer);
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' || lexer->lookahead == ',' ||
           lexer->lookahead == '\n' || lexer->lookahead == '\r') {
      advance(lexer);
    }
    if (lexer->lookahead == ':') {
      advance(lexer);
      if (lexer->lookahead == ':') {
        advance(lexer);
        if (!iswalnum((wint_t)lexer->lookahead)) return false;
      } else if (lexer->lookahead == 0 || iswspace((wint_t)lexer->lookahead) ||
                 lexer->lookahead == ']' || lexer->lookahead == '[') {
        return false;
      }
    } else if (lexer->lookahead == '@') {
      advance(lexer);
      if (lexer->lookahead != '[' && !iswalnum((wint_t)lexer->lookahead)) return false;
    } else {
      return false;
    }
    uint32_t depth = 1, n = 0;
    while (!lexer->eof(lexer) && n++ < MAX_SCAN) {
      int32_t d = lexer->lookahead;
      if (d == '"') {
        advance(lexer);
        while (!lexer->eof(lexer) && lexer->lookahead != '"' && n++ < MAX_SCAN) {
          if (lexer->lookahead == '\\') advance(lexer);
          advance(lexer);
        }
        if (lexer->eof(lexer)) return false;
      } else if (d == ';') {
        while (!at_eol(lexer)) advance(lexer);
        continue;
      } else if (d == '[') {
        depth++;
      } else if (d == ']') {
        if (--depth == 0) return true;
      }
      advance(lexer);
    }
    return false;
  }
  return false;
}

// --- texts ---------------------------------------------------------------------

static int read_line(TSLexer *lexer, int32_t *ln, int max) {
  int n = 0;
  while (!at_eol(lexer)) {
    if (n < max) ln[n++] = lexer->lookahead;
    advance(lexer);
  }
  return n;
}

static uint32_t indent_of(const int32_t *ln, int len, int *p) {
  uint32_t col = 0;
  int i = 0;
  for (; i < len; i++) {
    if (ln[i] == ' ') col += 1;
    else if (ln[i] == '\t') col += 4 - col % 4;
    else if (ln[i] != '\r') break;
  }
  *p = i;
  return col;
}

static bool skip_brackets_buf(const int32_t *ln, int len, int j) {
  for (;;) {
    while (j < len && blank_char(ln[j])) j++;
    if (j >= len) return true;
    if (ln[j] == ':' && j + 1 < len && ln[j + 1] == ':') {
      j += 2;
      if (j >= len || !iswalnum((wint_t)ln[j])) return false;
      int start = j;
      while (j < len && is_name_char(ln[j])) j++;
      if (j > start && is_trailing_punct(ln[j - 1])) return false;
      continue;
    }
    if (ln[j] != '[') return false;
    int depth = 1;
    j++;
    while (j < len && depth > 0) {
      if (ln[j] == '"') {
        j++;
        while (j < len && ln[j] != '"') j += ln[j] == '\\' ? 2 : 1;
        if (j >= len) return false;
      } else if (ln[j] == '[') {
        depth++;
      } else if (ln[j] == ']') {
        depth--;
      }
      j++;
    }
    if (depth != 0) return false;
  }
}

static bool fence_at(const int32_t *ln, int len, int p) {
  if (p + 2 >= len || ln[p] != '`' || ln[p + 1] != '`' || ln[p + 2] != '`') return false;
  int j = p + 3;
  while (j < len && !blank_char(ln[j]) && ln[j] != '`' && ln[j] != '[') {
    if (ln[j] == ':' && j + 1 < len && ln[j + 1] == ':') break;
    j++;
  }
  return skip_brackets_buf(ln, len, j);
}

static bool dollar_fence_at(const int32_t *ln, int len, int p) {
  if (p + 1 >= len || ln[p] != '$' || ln[p + 1] != '$') return false;
  return skip_brackets_buf(ln, len, p + 2);
}

static bool block_at(const int32_t *ln, int len, int p) {
  if (p >= len || ln[p] != '[') return false;
  int j = p + 1;
  while (j < len && (blank_char(ln[j]) || ln[j] == ',')) j++;
  if (j + 1 >= len) return false;
  if (ln[j] == ':') {
    if (ln[j + 1] == ':') return j + 2 < len && iswalnum((wint_t)ln[j + 2]);
    return !blank_char(ln[j + 1]) && ln[j + 1] != ']' && ln[j + 1] != '[';
  }
  if (ln[j] == '@') return ln[j + 1] == '[' || iswalnum((wint_t)ln[j + 1]);
  return false;
}

static bool list_marker_at(const int32_t *ln, int len, int p) {
  if (p >= len) return false;
  int32_t c = ln[p];
  if (c == '-') return p + 1 < len && (ln[p + 1] == ' ' || ln[p + 1] == '\t');
  if (c >= '0' && c <= '9') {
    int j = p;
    while (j < len && ln[j] >= '0' && ln[j] <= '9') j++;
    return j + 1 < len && ln[j] == '.' && (ln[j + 1] == ' ' || ln[j + 1] == '\t');
  }
  return false;
}

static bool heading_at(const int32_t *ln, int len, int p) {
  if (p >= len || ln[p] != '#') return false;
  int j = p;
  while (j < len && ln[j] == '#') j++;
  return j >= len || blank_char(ln[j]);
}

// Does the text at `p` of a line begin a text of its own, by its marker
// (@parser/markers), or start an opener or a fence?
static bool marker_at(const int32_t *ln, int len, int p) {
  if (p >= len) return false;
  return heading_at(ln, len, p) || list_marker_at(ln, len, p) ||
         fence_at(ln, len, p) || dollar_fence_at(ln, len, p) || block_at(ln, len, p);
}

// The kind of text a line holds that starts at `p`.
// Both plain prose lines and list item lines may continue onto sibling lines
// (@parser/continue), so both have TEXT_PARA.
static uint8_t kind_at(const int32_t *ln, int len, int p) {
  if (block_at(ln, len, p) || fence_at(ln, len, p) || dollar_fence_at(ln, len, p)) return TEXT_BLOCK;
  if (heading_at(ln, len, p)) return TEXT_LINE;
  return TEXT_PARA;
}

// Does a line go on with the text before it, whose last line is indented
// `prev`? A block's EDN goes on over any line when `medn`; an opener's head
// and a heading's text end with their line.
static bool continues(const Scanner *s, const int32_t *ln, int len, uint32_t prev, bool medn) {
  int p;
  uint32_t ind = indent_of(ln, len, &p);
  switch (s->kind) {
    case TEXT_BLOCK:
      return medn;
    case TEXT_LINE:
      return false;
    default: {
      if (p >= len || marker_at(ln, len, p) || ind > prev) return false;
      int parent = s->ldepth >= 2 ? (int)s->lines[s->ldepth - 2] : -1;
      return (int)ind > parent;
    }
  }
}

// The text from the lexer on, in `s->buf` from `n`; `over` the lines that a
// glued brace reads as one with it, up to a blank line or a fence.
static int read_text(Scanner *s, TSLexer *lexer, int n, bool over) {
  uint32_t prev = s->text_ind;
  while (!lexer->eof(lexer) && n < BUF_MAX) {
    int32_t d = lexer->lookahead;
    if (d == '\n' || d == '\r') {
      skip_eol(lexer);
      int len = read_line(lexer, s->line, LINE_MAX);
      int p;
      uint32_t ind = indent_of(s->line, len, &p);
      if (!continues(s, s->line, len, prev, over)) break;
      if (over && (p >= len || fence_at(s->line, len, p) || dollar_fence_at(s->line, len, p))) break;
      prev = ind;
      s->buf[n++] = '\n';
      for (int i = 0; i < len && n < BUF_MAX; i++) s->buf[n++] = s->line[i];
      continue;
    }
    s->buf[n++] = d;
    advance(lexer);
  }
  return n;
}

// --- delimiter pairing ---------------------------------------------------------

typedef struct {
  const int32_t *b;
  int n;
} Text;

static inline int32_t at(const Text *t, int i) { return i >= 0 && i < t->n ? t->b[i] : 0; }
static inline bool ws(int32_t c) { return c == 0 || iswspace((wint_t)c); }
static inline bool word_char(int32_t c) { return c != 0 && iswalnum((wint_t)c); }
static inline bool ascii_punct(int32_t c) {
  return (c >= '!' && c <= '/') || (c >= ':' && c <= '@') || (c >= '[' && c <= '`') || (c >= '{' && c <= '~');
}
static inline bool ascii_letter(int32_t c) { return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z'); }
static inline bool ref_punct(int32_t c) {
  return c == '.' || c == ',' || c == ';' || c == ':' || c == '!' || c == '?' || c == ')' || c == ']' ||
         c == '}' || c == '"' || c == '\'' || c == '_' || c == '*' || c == '~';
}

static int run_length(const Text *t, int i, int32_t c) {
  int j = i;
  while (j < t->n && t->b[j] == c) j++;
  return j - i;
}

static int string_end(const Text *t, int i) {
  for (int j = i + 1; j < t->n; j++) {
    if (t->b[j] == '\\') j++;
    else if (t->b[j] == '"') return j + 1;
  }
  return -1;
}

static int code_span_end(const Text *t, int i) {
  int m = run_length(t, i, '`');
  for (int k = i + m; k < t->n;) {
    if (t->b[k] == '`') {
      int r = run_length(t, k, '`');
      if (r == m) return k + m;
      k += r;
    } else {
      k++;
    }
  }
  return -1;
}

static int math_close(const Text *t, int i) {
  for (int k = i + 1; k < t->n; k++) {
    if (t->b[k] == '\\' && ascii_punct(at(t, k + 1))) k++;
    else if (t->b[k] == '$') return k;
  }
  return -1;
}

static int balanced_end(const Text *t, int i) {
  int32_t stack[RUNS_MAX];
  int sp = 0;
  for (int j = i; j < t->n;) {
    int32_t c = t->b[j];
    if (c == '"') {
      int e = string_end(t, j);
      if (e < 0) return -1;
      j = e;
    } else if (c == '\\') {
      j += 2;
    } else if (c == ';') {
      while (j < t->n && t->b[j] != '\n') j++;
    } else if (c == '(' || c == '[' || c == '{') {
      if (sp == RUNS_MAX) return -1;
      stack[sp++] = c == '(' ? ')' : c == '[' ? ']' : '}';
      j++;
    } else if (c == ')' || c == ']' || c == '}') {
      if (sp == 0 || stack[sp - 1] != c) return -1;
      if (--sp == 0) return j + 1;
      j++;
    } else {
      j++;
    }
  }
  return -1;
}

static int ref_end(const Text *t, int i) {
  if (at(t, i + 1) == '[') {
    return balanced_end(t, i + 1);
  }
  int32_t p = at(t, i - 1);
  if (i > 0 && (word_char(p) || p == '/' || p == '.' || p == '_' || p == '-')) return -1;
  int j = i + 1;
  if (!word_char(at(t, j))) return -1;
  while (j < t->n && is_name_char(t->b[j])) j++;
  while (j > i + 1 && is_trailing_punct(t->b[j - 1])) j--;
  return j > i + 1 ? j : -1;
}

static int id_end(const Text *t, int i, bool glued) {
  if (at(t, i) != ':' || at(t, i + 1) != ':') return -1;
  int32_t p = at(t, i - 1);
  if (i > 0 && !glued && (word_char(p) || p == '/' || p == '.' || p == '_' || p == '-' || p == ':')) return -1;
  int j = i + 2;
  if (!word_char(at(t, j))) return -1;
  while (j < t->n && is_name_char(t->b[j])) j++;
  while (j > i + 2 && is_trailing_punct(t->b[j - 1])) j--;
  return j > i + 2 ? j : -1;
}

static inline bool terminator(int32_t c) {
  return c == '(' || c == ')' || c == '[' || c == ']' || c == '{' || c == '}' || c == '"' || c == ';';
}

// after the `]` of the `[…]` at `i` when it is a bracket of prose
// (@parser/bracket): its first item written as a keyword, `::name`, `@…`, or a
// row of blocks; else -1. `*block` tells whether an item right after it is glued.
static int bracket_end(const Text *t, int i, bool *block) {
  int e = balanced_end(t, i);
  if (e < 0) return -1;
  int j = i + 1;
  while (j < e && (ws(t->b[j]) || t->b[j] == ',')) j++;
  int32_t c = at(t, j), d = at(t, j + 1);
  if (c == ':' && j + 1 < e && !ws(d) && !terminator(d)) {
    if (d != ':' || word_char(at(t, j + 2))) {
      *block = true;
      return e;
    }
  }
  if (c == '@' && (d == '[' || word_char(d))) {
    *block = true;
    return e;
  }
  if (c == '[') {
    // a row of blocks starts with a nested bracket
    *block = false;
    return e;
  }
  *block = false;
  return -1;
}

static int brace_end(const Text *t, int i) {
  int depth = 0;
  for (int j = i + 1; j < t->n; j++) {
    if (t->b[j] == '\\' && ascii_punct(at(t, j + 1))) { j++; continue; }
    if (t->b[j] == '{') depth++;
    else if (t->b[j] == '}') {
      if (depth == 0) return j + 1;
      depth--;
    }
  }
  return -1;
}

// after an opaque prose unit at `i`, or -1; `*block` tells whether it is an
// inline block that a bracket, span or `::name` right after it is glued to
static int unit_end(const Text *t, int i, bool glued, bool *block) {
  int32_t c = t->b[i];
  *block = false;
  switch (c) {
    case '\\':
      return ascii_punct(at(t, i + 1)) ? i + 2 : -1;
    case '`': {
      int e = code_span_end(t, i);
      *block = e >= 0;
      return e < 0 ? i + run_length(t, i, '`') : e;
    }
    case '$': {
      int k = math_close(t, i);
      *block = k >= 0;
      return k < 0 ? i + 1 : k + 1;
    }
    case '{': {
      int e = brace_end(t, i);
      *block = e >= 0;
      return e;
    }
    case '[':
      return bracket_end(t, i, block);
    case '@': {
      int e = ref_end(t, i);
      if (e >= 0) { *block = true; return e; }
      return at(t, i + 1) == '[' ? i + 2 : -1;
    }
    case ':': {
      int e = id_end(t, i, glued);
      if (e >= 0) { *block = true; return e; }
      return -1;
    }
    default:
      return -1;
  }
}

// Does the fixed delimiter (`**`, `~~`, or `_`) at index 0 of `t` (width `w`)
// have a matching closing partner in `t` (@parser/partner-emphasis)?
static bool has_closer(const Text *t, int32_t ch, int w) {
  if (ws(at(t, w))) return false;
  int depth = 1, glue = -1;
  for (int i = w; i < t->n;) {
    bool block;
    int e = unit_end(t, i, glue == i, &block);
    if (e >= 0) { glue = block ? e : -1; i = e; continue; }
    // stop at `}}` if inside medn-prose
    if (t->b[i] == '}' && at(t, i + 1) == '}') return false;
    bool match = w == 2 ? (t->b[i] == ch && at(t, i + 1) == ch) : (t->b[i] == ch);
    if (!match) { i++; continue; }
    int32_t prv = at(t, i - 1), nxt = at(t, i + w);
    bool intraword = ch == '_' && word_char(prv) && word_char(nxt);
    bool can_close = !intraword && !ws(prv);
    bool can_open  = !intraword && !ws(nxt);
    if (can_close && depth > 0) {
      if (--depth == 0) return true;
      i += w;
      glue = i;
    } else if (can_open) {
      depth++;
      i += w;
    } else {
      i++;
    }
  }
  return false;
}

static bool emit(TSLexer *lexer, int symbol) {
  lexer->result_symbol = symbol;
  return true;
}

// A `{` opens a span when a `}` balances it (@parser/partner-braces) in its
// text or, glued to a block, on a later line that no blank line or fence comes
// before (@parser/bracket-lines, @parser/partner-break).
static bool scan_brace(Scanner *s, TSLexer *lexer, bool glued) {
  advance(lexer);
  lexer->mark_end(lexer);
  s->buf[0] = '{';
  int n = read_text(s, lexer, 1, glued);
  Text t = {s->buf, n};
  return brace_end(&t, 0) >= 0 && emit(lexer, glued ? BRACE_GLUED : BRACE_O);
}

static bool scan_delimiter(Scanner *s, TSLexer *lexer, const bool *valid_symbols, int32_t c) {
  int w = (c == '_') ? 1 : 2;
  int open_sym  = (c == '*') ? STAR_O : (c == '_') ? US_O : TILDE_O;
  int close_sym = (c == '*') ? STAR_C : (c == '_') ? US_C : TILDE_C;

  advance(lexer);
  if (w == 2) {
    if (lexer->lookahead != c) return false;
    advance(lexer);
  }
  lexer->mark_end(lexer);

  if (valid_symbols[close_sym]) {
    return emit(lexer, close_sym);
  }
  if (!valid_symbols[open_sym]) return false;

  s->buf[0] = c;
  if (w == 2) s->buf[1] = c;
  int n = read_text(s, lexer, w, false);
  Text t = {s->buf, n};
  if (has_closer(&t, c, w)) return emit(lexer, open_sym);
  return false;
}

// --- code and math spans -------------------------------------------------------

static bool span_line(TSLexer *lexer, int m) {
  while (!at_eol(lexer)) {
    int32_t c = lexer->lookahead;
    if (m > 0) {
      if (c == '`') {
        int r = 0;
        while (lexer->lookahead == '`') { advance(lexer); r++; }
        if (r == m) return true;
      } else {
        advance(lexer);
      }
    } else if (c == '\\') {
      advance(lexer);
      if (!at_eol(lexer) && ascii_punct(lexer->lookahead)) advance(lexer);
    } else if (c == '$') {
      advance(lexer);
      return true;
    } else {
      advance(lexer);
    }
  }
  return false;
}

static int span_close(const int32_t *b, int n, int i, int m) {
  for (int k = i; k < n;) {
    int32_t c = b[k];
    if (m > 0) {
      if (c == '`') {
        int r = 0;
        while (k < n && b[k] == '`') { k++; r++; }
        if (r == m) return k;
      } else {
        k++;
      }
    } else if (c == '\\') {
      k += (k + 1 < n && ascii_punct(b[k + 1])) ? 2 : 1;
    } else if (c == '$') {
      return k + 1;
    } else {
      k++;
    }
  }
  return -1;
}

static bool scan_span(Scanner *s, TSLexer *lexer, const bool *valid_symbols, bool math) {
  int m = 0;
  if (math) advance(lexer);
  else while (lexer->lookahead == '`') { advance(lexer); m++; }
  if (m > 255) return false;
  if (span_line(lexer, m)) {
    lexer->mark_end(lexer);
    return emit(lexer, math ? MATH_WHOLE : CODE_WHOLE);
  }
  if (!valid_symbols[math ? MATH_FIRST : CODE_FIRST]) return false;
  lexer->mark_end(lexer);
  uint32_t prev = s->text_ind;
  while (!lexer->eof(lexer)) {
    skip_eol(lexer);
    int len = read_line(lexer, s->line, LINE_MAX);
    int p;
    uint32_t ind = indent_of(s->line, len, &p);
    if (!continues(s, s->line, len, prev, false)) return false;
    prev = ind;
    if (span_close(s->line, len, p, m) >= 0) {
      if (math) s->in_math = 1;
      else s->code_run = (uint8_t)m;
      return emit(lexer, math ? MATH_FIRST : CODE_FIRST);
    }
  }
  return false;
}

static bool scan_span_part(Scanner *s, TSLexer *lexer, const bool *valid_symbols) {
  bool math = s->in_math;
  if (span_line(lexer, math ? 0 : s->code_run)) {
    lexer->mark_end(lexer);
    s->in_math = 0;
    s->code_run = 0;
    return valid_symbols[math ? MATH_LAST : CODE_LAST] && emit(lexer, math ? MATH_LAST : CODE_LAST);
  }
  lexer->mark_end(lexer);
  return valid_symbols[math ? MATH_MID : CODE_MID] && emit(lexer, math ? MATH_MID : CODE_MID);
}

static bool delimiter_valid(const bool *valid_symbols, int32_t c) {
  if (c == '*') return valid_symbols[STAR_O] || valid_symbols[STAR_C];
  if (c == '_') return valid_symbols[US_O] || valid_symbols[US_C];
  if (c == '~') return valid_symbols[TILDE_O] || valid_symbols[TILDE_C];
  return false;
}

// --- lifecycle & serialization -------------------------------------------------

void *tree_sitter_medl_external_scanner_create(void) {
  Scanner *s = calloc(1, sizeof(Scanner));
  return s;
}

void tree_sitter_medl_external_scanner_destroy(void *payload) { free(payload); }

#define HEAD_BYTES (2 * sizeof(uint16_t) + 3)
#define STACK_MAX ((TREE_SITTER_SERIALIZATION_BUFFER_SIZE - HEAD_BYTES - 2 * sizeof(uint32_t)) / (2 * sizeof(uint16_t)))

static unsigned put_stack(char *buffer, uint32_t depth, const uint16_t *v) {
  if (depth > STACK_MAX) depth = STACK_MAX;
  memcpy(buffer, &depth, sizeof(uint32_t));
  memcpy(buffer + sizeof(uint32_t), v, depth * sizeof(uint16_t));
  return sizeof(uint32_t) + depth * sizeof(uint16_t);
}

static unsigned get_stack(const char *buffer, unsigned length, uint32_t *depth, uint16_t *v) {
  *depth = 0;
  if (length < sizeof(uint32_t)) return length;
  uint32_t d;
  memcpy(&d, buffer, sizeof(uint32_t));
  if (d > MAX_DEPTH || sizeof(uint32_t) + d * sizeof(uint16_t) > length) return length;
  memcpy(v, buffer + sizeof(uint32_t), d * sizeof(uint16_t));
  *depth = d;
  return sizeof(uint32_t) + d * sizeof(uint16_t);
}

unsigned tree_sitter_medl_external_scanner_serialize(void *payload, char *buffer) {
  Scanner *s = payload;
  unsigned n = put_stack(buffer, s->depth, s->indents);
  n += put_stack(buffer + n, s->ldepth, s->lines);
  memcpy(buffer + n, &s->text_ind, sizeof(uint16_t));
  n += sizeof(uint16_t);
  buffer[n++] = (char)s->kind;
  buffer[n++] = (char)s->code_run;
  buffer[n++] = (char)s->in_math;
  memcpy(buffer + n, &s->fence_col, sizeof(uint16_t));
  n += sizeof(uint16_t);
  return n;
}

void tree_sitter_medl_external_scanner_deserialize(void *payload, const char *buffer, unsigned length) {
  Scanner *s = payload;
  s->depth = s->ldepth = 0;
  s->text_ind = 0;
  s->kind = TEXT_PARA;
  s->code_run = s->in_math = 0;
  s->fence_col = 0xFFFF;
  unsigned n = get_stack(buffer, length, &s->depth, s->indents);
  n += get_stack(buffer + n, length - n, &s->ldepth, s->lines);
  if (n + HEAD_BYTES <= length) {
    memcpy(&s->text_ind, buffer + n, sizeof(uint16_t));
    n += sizeof(uint16_t);
    s->kind = (uint8_t)buffer[n++];
    s->code_run = (uint8_t)buffer[n++];
    s->in_math = (uint8_t)buffer[n++];
    memcpy(&s->fence_col, buffer + n, sizeof(uint16_t));
  }
}

bool tree_sitter_medl_external_scanner_scan(void *payload, TSLexer *lexer, const bool *valid_symbols) {
  Scanner *s = payload;

  if (valid_symbols[ERROR_SENTINEL]) return false;

  if (valid_symbols[LINE_START] && lexer->get_column(lexer) == 0 && !lexer->eof(lexer)) {
    lexer->mark_end(lexer);
    int len = read_line(lexer, s->line, LINE_MAX);
    int p;
    uint32_t ind = indent_of(s->line, len, &p);
    if (p >= len) return false;
    while (s->ldepth > 0 && s->lines[s->ldepth - 1] >= ind) s->ldepth--;
    if (s->ldepth < MAX_DEPTH) s->lines[s->ldepth++] = (uint16_t)ind;
    s->text_ind = (uint16_t)ind;
    s->kind = kind_at(s->line, len, p);
    s->code_run = s->in_math = 0;
    s->fence_col = (fence_at(s->line, len, p) || dollar_fence_at(s->line, len, p)) ? (uint16_t)p : 0xFFFF;
    return emit(lexer, LINE_START);
  }

  if ((s->code_run || s->in_math) &&
      (valid_symbols[CODE_MID] || valid_symbols[CODE_LAST] || valid_symbols[MATH_MID] || valid_symbols[MATH_LAST]) &&
      !at_eol(lexer)) {
    return scan_span_part(s, lexer, valid_symbols);
  }

  bool fence_line = (s->kind == TEXT_BLOCK && valid_symbols[HELD_START]) ||
                    (s->fence_col != 0xFFFF && lexer->get_column(lexer) == s->fence_col);
  if (!fence_line && lexer->lookahead == '`' && (valid_symbols[CODE_WHOLE] || valid_symbols[CODE_FIRST])) {
    return scan_span(s, lexer, valid_symbols, false);
  }
  if (!fence_line && lexer->lookahead == '$' && (valid_symbols[MATH_WHOLE] || valid_symbols[MATH_FIRST])) {
    return scan_span(s, lexer, valid_symbols, true);
  }

  // a run of two or more `;` followed by whitespace, the end of the text or, in a
  // `{…}`, its closing brace, to the end of the line (@parser/comment-open)
  if (lexer->lookahead == ';' && (valid_symbols[COMMENT] || valid_symbols[COMMENT_NESTED])) {
    bool nested = valid_symbols[COMMENT_NESTED];
    lexer->mark_end(lexer);
    int n = 0;
    while (lexer->lookahead == ';') { advance(lexer); n++; }
    if (n < 2) return false;
    int32_t c = lexer->lookahead;
    if (!(lexer->eof(lexer) || iswspace((wint_t)c) || (nested && c == '}'))) return false;
    while (!lexer->eof(lexer) && lexer->lookahead != '\n' && lexer->lookahead != '\r' &&
           !(nested && lexer->lookahead == '}')) advance(lexer);
    lexer->mark_end(lexer);
    return emit(lexer, nested ? COMMENT_NESTED : COMMENT);
  }

  if (lexer->lookahead == '{' && (valid_symbols[BRACE_O] || valid_symbols[BRACE_GLUED])) {
    return scan_brace(s, lexer, valid_symbols[BRACE_GLUED]);
  }
  // between the braces of a span every other brace is a span's too
  if (lexer->lookahead == '}' && valid_symbols[BRACE_C]) {
    advance(lexer);
    lexer->mark_end(lexer);
    return emit(lexer, BRACE_C);
  }

  if (delimiter_valid(valid_symbols, lexer->lookahead)) {
    return scan_delimiter(s, lexer, valid_symbols, lexer->lookahead);
  }

  if (valid_symbols[HEADING_ALONE] && lexer->lookahead == '#') {
    do advance(lexer); while (lexer->lookahead == '#');
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t') advance(lexer);
    if (!at_eol(lexer)) return false;
    lexer->mark_end(lexer);
    return emit(lexer, HEADING_ALONE);
  }

  if ((valid_symbols[HELD_LINE] || valid_symbols[HELD_END]) && s->depth > 0 && at_eol(lexer)) {
    lexer->mark_end(lexer);
    uint16_t top = s->indents[s->depth - 1];
    bool held = false;
    if (!lexer->eof(lexer)) {
      skip_eol(lexer);
      uint32_t ind = 0;
      for (;;) {
        if (lexer->eof(lexer)) break;
        ind = skip_indent(lexer, 0);
        if (lexer->eof(lexer)) break;
        if (lexer->lookahead == '\n' || lexer->lookahead == '\r') {
          skip_eol(lexer);
          continue;
        }
        held = ind > top;
        break;
      }
    }
    if (held && valid_symbols[HELD_LINE]) return emit(lexer, HELD_LINE);
    if (!held && valid_symbols[HELD_END]) {
      s->depth--;
      return emit(lexer, HELD_END);
    }
    return false;
  }

  if (valid_symbols[TEXT_NL] && (lexer->lookahead == '\n' || lexer->lookahead == '\r')) {
    skip_eol(lexer);
    lexer->mark_end(lexer);
    int len = read_line(lexer, s->line, LINE_MAX);
    int p;
    uint32_t ind = indent_of(s->line, len, &p);
    if (!continues(s, s->line, len, s->text_ind, true)) return false;
    if (s->kind != TEXT_BLOCK && p < len) s->text_ind = (uint16_t)ind;
    return emit(lexer, TEXT_NL);
  }

  if (valid_symbols[HELD_START] && lexer->get_column(lexer) == 0 && !lexer->eof(lexer)) {
    lexer->mark_end(lexer);
    uint32_t ind = skip_indent(lexer, 0);
    if (s->depth < MAX_DEPTH && opens_held(lexer)) {
      s->indents[s->depth++] = (uint16_t)ind;
      return emit(lexer, HELD_START);
    }
    return false;
  }

  return false;
}
