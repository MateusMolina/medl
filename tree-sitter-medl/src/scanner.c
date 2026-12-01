// External scanner for tree-sitter-medl: the line structure of held blocks.
//
// A fence, a `$$` fence or a line that starts with a balanced bracketed block
// holds the lines below it that write its children (@parser/source-range):
// the more indented lines (@parser/nest-parent), blank lines between them
// included, and the attached lines right after it at its indentation
// (@parser/attached). Deciding that takes comparing indentations, which a
// grammar alone cannot do, so this scanner decides it and tells the parser
// with three zero-width tokens:
//
//   HELD_START  at the start of a line that opens a held block; pushes the
//               line's indentation
//   HELD_LINE   at the end of a held line, when the next line that is not
//               blank is held too
//   HELD_END    at the end of a held line otherwise, or at the end of the
//               text; pops
//
// and a fourth, zero-width too:
//
//   HEAD_END    where a head's line goes on with only attachments, spaces and
//               a comment, which follow the head outside it (@parser/head)
//   HEADING_ALONE, QUOTE_ALONE
//               a heading's `#` characters or a quote's `>` with nothing but
//               spaces after them on their line (@parser/markers): a marker may
//               end its line, which no token of the grammar can look ahead to
//
// The tokens are zero-width so that the grammar's own tokens read the line
// breaks and the indentation. Indentation counts columns, a tab advancing to
// the next multiple of 4 (@parser/nest-columns).
//
// It also reads each character of a delimiter run (*, _, ~) of prose, one
// token per character: the first or second character of an opening or closing
// delimiter, or text. How a run pairs (@parser/closing-partner) depends on the
// runs after it, which a grammar cannot look ahead to, and on the characters
// before it, which a scanner cannot look back at. So a run that closes is told
// by the parser's state, as the closing token the innermost open span expects
// (a run that can close follows something other than whitespace, as a span's
// content ends), and a run that opens is paired here by reading on to the end
// of its paragraph and pairing the runs there as the parser does.

#include "tree_sitter/parser.h"

#include <stdbool.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>
#include <wctype.h>

enum TokenType {
  HELD_START, HELD_LINE, HELD_END, HEAD_END,
  // per character of a delimiter: open 1, open 2 (first, second), close 1, close 2 (first, second)
  STAR_O1, STAR_O2A, STAR_O2B, STAR_C1, STAR_C2A, STAR_C2B,
  US_O1, US_O2A, US_O2B, US_C1, US_C2A, US_C2B,
  TILDE_O2A, TILDE_O2B, TILDE_C2A, TILDE_C2B,
  DELIM_TEXT,
  HEADING_ALONE, QUOTE_ALONE,
  ERROR_SENTINEL
};

#define MAX_DEPTH 256
#define MAX_SCAN 100000
// how much of a paragraph a delimiter run is paired over
#define BUF_MAX 8192
#define RUNS_MAX 128

typedef struct {
  uint32_t depth;
  uint16_t indents[MAX_DEPTH];
  int32_t buf[BUF_MAX];
} Scanner;

static inline void advance(TSLexer *lexer) { lexer->advance(lexer, false); }

static inline bool at_eol(TSLexer *lexer) {
  return lexer->eof(lexer) || lexer->lookahead == '\n' || lexer->lookahead == '\r';
}

static inline bool is_letter(int32_t c) {
  return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z');
}

// a character that ends an EDN token
static inline bool is_terminator(int32_t c) {
  return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == ',' || c == ';' ||
         c == '(' || c == ')' || c == '[' || c == ']' || c == '{' || c == '}' || c == '"' || c == 0;
}

// Skip the spaces and tabs at the lexer, returning the indentation they reach
// from column `col`.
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

// Skip a line break.
static void skip_eol(TSLexer *lexer) {
  if (lexer->lookahead == '\r') advance(lexer);
  if (lexer->lookahead == '\n') advance(lexer);
}

static bool skip_attachment(TSLexer *lexer);

// Does a line that opens a held block start at the lexer: a fence (three
// backticks, a language holding no space, backtick or bracket, and an optional
// attachment, alone), a `$$` fence alone, or a balanced block whose first item
// is a keyword?
static bool opens_held(TSLexer *lexer) {
  int32_t c = lexer->lookahead;
  if (c == '`') {
    for (int i = 0; i < 3; i++) {
      if (lexer->lookahead != '`') return false;
      advance(lexer);
    }
    while (!at_eol(lexer) && lexer->lookahead != ' ' && lexer->lookahead != '\t' &&
           lexer->lookahead != '`' && lexer->lookahead != '[') {
      advance(lexer);
    }
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t') advance(lexer);
    if (lexer->lookahead == '[' && !skip_attachment(lexer)) return false;
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t') advance(lexer);
    return at_eol(lexer);
  }
  if (c == '$') {
    advance(lexer);
    if (lexer->lookahead != '$') return false;
    advance(lexer);
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t') advance(lexer);
    return at_eol(lexer);
  }
  if (c == '[') {
    // the block's first item, after optional whitespace, is a keyword
    advance(lexer);
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' || lexer->lookahead == ',' ||
           lexer->lookahead == '\n' || lexer->lookahead == '\r') {
      advance(lexer);
    }
    if (lexer->lookahead != ':') return false;
    advance(lexer);
    if (!is_letter(lexer->lookahead)) return false;
    // and the block closes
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

// Skip an attachment at the lexer, on one line: a balanced `[…]` whose first
// item is a `#name`, a block (a `[` whose first item is a keyword) or an `@`
// (@parser/attachment).
static bool skip_attachment(TSLexer *lexer) {
  if (lexer->lookahead != '[') return false;
  advance(lexer);
  while (lexer->lookahead == ' ' || lexer->lookahead == '\t' || lexer->lookahead == ',') advance(lexer);
  int32_t c = lexer->lookahead;
  uint32_t depth = 1;
  if (c == '#') {
    advance(lexer);
    if (!is_letter(lexer->lookahead)) return false;
  } else if (c == '[') {
    advance(lexer);
    depth = 2;
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t' || lexer->lookahead == ',') advance(lexer);
    if (lexer->lookahead != ':') return false;
    advance(lexer);
    if (!is_letter(lexer->lookahead)) return false;
  } else if (c != '@') {
    return false;
  }
  // the rest of the attachment, to its closing bracket
  uint32_t n = 0;
  while (!lexer->eof(lexer) && n++ < MAX_SCAN) {
    int32_t d = lexer->lookahead;
    if (d == '"') {
      advance(lexer);
      while (!lexer->eof(lexer) && lexer->lookahead != '"' && n++ < MAX_SCAN) {
        if (lexer->lookahead == '\\') advance(lexer);
        advance(lexer);
      }
      if (lexer->eof(lexer)) return false;
    } else if (d == '[') {
      depth++;
    } else if (d == ']') {
      if (--depth == 0) {
        advance(lexer);
        break;
      }
    } else if (d == '\n' || d == '\r') {
      return false;
    }
    advance(lexer);
  }
  return depth == 0;
}

// Is the line at the lexer an attached line (@parser/attached-line): a whole
// comment, or an attachment alone?
static bool attached_line(TSLexer *lexer) {
  if (lexer->lookahead == ';') {
    advance(lexer);
    return lexer->lookahead == ';';
  }
  if (!skip_attachment(lexer)) return false;
  while (lexer->lookahead == ' ' || lexer->lookahead == '\t') advance(lexer);
  return at_eol(lexer);
}

// Does the rest of the line at the lexer hold only attachments, spaces and a
// comment after a space, and something at all?
static bool only_trailing(TSLexer *lexer) {
  bool any = false;
  for (;;) {
    bool space = false;
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t') {
      advance(lexer);
      space = any = true;
    }
    if (at_eol(lexer)) return any;
    if (lexer->lookahead == '[') {
      if (!skip_attachment(lexer)) return false;
      any = true;
      continue;
    }
    if (lexer->lookahead == ';' && space) {
      advance(lexer);
      return lexer->lookahead == ';';
    }
    return false;
  }
}

// --- delimiter runs ------------------------------------------------------------
//
// The functions below read a paragraph held in `b` (n characters), as the
// parser's own functions of the same names read prose.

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

// the `$` closing a prose math span opening at `i`, escapes read in pairs
static int math_close(const Text *t, int i) {
  for (int k = i + 1; k < t->n; k++) {
    if (t->b[k] == '\\' && ascii_punct(at(t, k + 1))) k++;
    else if (t->b[k] == '$') return k;
  }
  return -1;
}

// after a medn `$…$`: the next `$` outside escapes and strings
static int math_span_end(const Text *t, int i) {
  for (int k = i + 1; k < t->n; k++) {
    int32_t c = t->b[k];
    if (c == '\\' && ascii_punct(at(t, k + 1))) k++;
    else if (c == '"') { int e = string_end(t, k); if (e < 0) return -1; k = e - 1; }
    else if (c == '$') return k + 1;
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
    } else if (c == '`') {
      int e = code_span_end(t, j);
      j = e < 0 ? j + 1 : e;
    } else if (c == '$' && (j == 0 || ws(t->b[j - 1]) || t->b[j - 1] == '(' || t->b[j - 1] == '[' || t->b[j - 1] == '{')) {
      int e = math_span_end(t, j);
      j = e < 0 ? j + 1 : e;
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

static bool block_bracket(const Text *t, int i) {
  int j = i + 1;
  while (at(t, j) == ' ') j++;
  return at(t, j) == ':' && ascii_letter(at(t, j + 1));
}

static bool attachment_start(const Text *t, int i) {
  int j = i + 1;
  while (j < t->n && iswspace((wint_t)t->b[j])) j++;
  int32_t c = at(t, j);
  if (c == '#') return ascii_letter(at(t, j + 1));
  if (c == '@') return true;
  if (c == '[') {
    j++;
    while (j < t->n && iswspace((wint_t)t->b[j])) j++;
    int32_t d = at(t, j + 1);
    return at(t, j) == ':' && d != 0 && !iswspace((wint_t)d) &&
           d != '[' && d != ']' && d != '{' && d != '}' && d != '(' && d != ')' && d != '"';
  }
  return false;
}

// after a display selector at `k`, or `k` when there is none (@parser/ref-display)
static int after_display(const Text *t, int k) {
  if (at(t, k) != '|') return k;
  if (at(t, k + 1) == '"') {
    int e = string_end(t, k + 1);
    return e < 0 ? k : e;
  }
  int j = k + 1;
  for (int32_t c; (c = at(t, j)) != 0 && !iswspace((wint_t)c) && c != ']' && c != '}' && c != '{' &&
                  c != '[' && c != '(' && c != '"' && c != '|';) {
    j++;
  }
  while (j > k + 1 && ref_punct(t->b[j - 1])) j--;
  return j > k + 1 ? j : k;
}

static bool scheme_at(const Text *t, int i) {
  if (at(t, i) == 'm' && at(t, i + 1) == 'a' && at(t, i + 2) == 'i' && at(t, i + 3) == 'l' &&
      at(t, i + 4) == 't' && at(t, i + 5) == 'o' && at(t, i + 6) == ':') {
    return true;
  }
  if (!ascii_letter(at(t, i))) return false;
  int j = i + 1;
  for (int32_t c; (c = at(t, j)) != 0 && (ascii_letter(c) || (c >= '0' && c <= '9') || c == '+' || c == '.' || c == '-');) j++;
  return at(t, j) == ':' && at(t, j + 1) == '/' && at(t, j + 2) == '/';
}

// after the reference or link an `@` at `i` writes, or -1
static int ref_end(const Text *t, int i) {
  if (at(t, i + 1) == '[') {
    int e = balanced_end(t, i + 1);
    return e < 0 ? -1 : after_display(t, e);
  }
  int32_t p = at(t, i - 1);
  if (i > 0 && (word_char(p) || p == '/' || p == '.' || p == '_' || p == '-')) return -1;
  int j = i + 1;
  if (scheme_at(t, j)) {
    int opens = 0, closes = 0;
    for (int32_t c; (c = at(t, j)) != 0 && !iswspace((wint_t)c) && c != '|' && c != '[';) {
      if (c == '(') opens++;
      if (c == ')') closes++;
      j++;
    }
    // the trailing run of ref punctuation goes, but a `)` that closes a `(`
    while (j > i + 1) {
      int32_t c = t->b[j - 1];
      if (c == ')' && opens > closes - 1) break;
      if (!ref_punct(c)) break;
      if (c == ')') closes--;
      j--;
    }
    return after_display(t, j);
  }
  if (!ascii_letter(at(t, j))) return -1;
  for (int32_t c; (c = at(t, j)) != 0 && (ascii_letter(c) || (c >= '0' && c <= '9') || c == '/' || c == '_' ||
                                          c == '.' || c == ':' || c == '*' || c == '-');) {
    j++;
  }
  while (j > i + 1 && ref_punct(t->b[j - 1])) j--;
  return j > i + 1 ? after_display(t, j) : -1;
}

// after the part of prose at `i` that is read whole, so that no closing
// partner lies inside it, or -1 when `i` starts none
static int unit_end(const Text *t, int i) {
  int32_t c = t->b[i];
  switch (c) {
    case ';':
      if (at(t, i + 1) == ';' && (i == 0 || ws(t->b[i - 1]))) {
        int j = i;
        while (j < t->n && t->b[j] != '\n') j++;
        return j;
      }
      return -1;
    case '\\':
      return ascii_punct(at(t, i + 1)) ? i + 2 : -1;
    case '`': {
      int e = code_span_end(t, i);
      return e < 0 ? i + run_length(t, i, '`') : e;
    }
    case '$': {
      int k = math_close(t, i);
      return k < 0 ? i + 1 : k + 1;
    }
    case '[':
      if (block_bracket(t, i) || attachment_start(t, i)) {
        int e = balanced_end(t, i);
        return e < 0 ? i + 1 : e;
      }
      return -1;
    case '@': {
      int e = ref_end(t, i);
      if (e >= 0) return e;
      return at(t, i + 1) == '[' ? i + 2 : -1;
    }
    default:
      return -1;
  }
}

// the longest delimiter two runs of `c`, of `a` and `b` characters, both hold
static int pair_width(int32_t c, int a, int b) {
  if (a >= 2 && b >= 2) return 2;
  if (a >= 1 && b >= 1 && c != '~') return 1;
  return 0;
}

typedef struct {
  int32_t ch;
  int len;
} Run;

// How the run at the start of `t` pairs as an opener, reading the runs after
// it as the parser does: the width of each delimiter its characters pair by,
// from the innermost out, into `widths`; returns how many, and leaves in
// `*left` the characters it is left with.
static int pair_opener(const Text *t, int *widths, int *left) {
  Run stack[RUNS_MAX];
  int sp = 0, nw = 0;
  int32_t c0 = t->b[0];
  int rlen = run_length(t, 0, c0);
  stack[sp++] = (Run){c0, rlen};
  *left = rlen;
  for (int i = rlen; i < t->n;) {
    int e = unit_end(t, i);
    if (e >= 0) { i = e; continue; }
    int32_t c = t->b[i];
    if (c != '*' && c != '_' && c != '~') { i++; continue; }
    int len = run_length(t, i, c);
    int32_t prv = at(t, i - 1), nxt = at(t, i + len);
    bool intraword = c == '_' && word_char(prv) && word_char(nxt);
    bool open = !intraword && !ws(nxt), close = !intraword && !ws(prv);
    int rem = len;
    while (close && rem > 0) {
      int k = sp - 1;
      while (k >= 0 && stack[k].ch != c) k--;
      if (k < 0) break;
      int w = pair_width(c, stack[k].len, rem);
      if (w == 0) break;
      stack[k].len -= w;
      sp = stack[k].len > 0 ? k + 1 : k;
      rem -= w;
      if (k == 0) {
        if (nw == RUNS_MAX) return nw;
        widths[nw++] = w;
        *left = stack[0].len;
        if (*left == 0) return nw;
      }
    }
    if (sp == 0) return nw;
    if (open && rem > 0) {
      if (sp == RUNS_MAX) return nw;
      stack[sp++] = (Run){c, rem};
    }
    i += len;
  }
  return nw;
}

static int delim_kind(int32_t c, int k) {
  // k: 0 open 1, 1 open 2a, 2 open 2b, 3 close 1, 4 close 2a, 5 close 2b
  if (c == '*') return STAR_O1 + k;
  if (c == '_') return US_O1 + k;
  static const int tilde[6] = {-1, TILDE_O2A, TILDE_O2B, -1, TILDE_C2A, TILDE_C2B};
  return tilde[k];
}

static inline bool valid_kind(const bool *valid_symbols, int32_t c, int k) {
  int s = delim_kind(c, k);
  return s >= 0 && valid_symbols[s];
}

static bool emit(TSLexer *lexer, int symbol) {
  lexer->result_symbol = symbol;
  return true;
}

// One character of the delimiter run at the lexer, or false to leave it to
// the grammar's own tokens: a run that neither closes nor opens is text.
static bool scan_delimiter(Scanner *s, TSLexer *lexer, const bool *valid_symbols, int32_t c) {
  advance(lexer);
  lexer->mark_end(lexer);
  if (valid_kind(valid_symbols, c, 2)) return emit(lexer, delim_kind(c, 2));
  if (valid_kind(valid_symbols, c, 5)) return emit(lexer, delim_kind(c, 5));
  if (valid_kind(valid_symbols, c, 4) && lexer->lookahead == c) return emit(lexer, delim_kind(c, 4));
  if (valid_kind(valid_symbols, c, 3)) return emit(lexer, delim_kind(c, 3));

  // an opener: read the rest of the paragraph, to a blank line
  int n = 0;
  s->buf[n++] = c;
  while (!lexer->eof(lexer) && n < BUF_MAX) {
    int32_t d = lexer->lookahead;
    if (d == '\n') {
      s->buf[n++] = d;
      advance(lexer);
      while (n < BUF_MAX && (lexer->lookahead == ' ' || lexer->lookahead == '\t' || lexer->lookahead == '\r')) {
        s->buf[n++] = lexer->lookahead;
        advance(lexer);
      }
      if (lexer->eof(lexer) || lexer->lookahead == '\n') break;
      continue;
    }
    s->buf[n++] = d;
    advance(lexer);
  }
  Text t = {s->buf, n};
  int rlen = run_length(&t, 0, c);
  if (ws(at(&t, rlen))) return false;
  int widths[RUNS_MAX];
  int left;
  int nw = pair_opener(&t, widths, &left);
  if (nw == 0) return false;
  if (left > 0) return valid_symbols[DELIM_TEXT] ? emit(lexer, DELIM_TEXT) : false;
  int k = widths[nw - 1] == 2 ? 1 : 0;
  return valid_kind(valid_symbols, c, k) ? emit(lexer, delim_kind(c, k)) : false;
}

static bool delimiter_valid(const bool *valid_symbols, int32_t c) {
  if (c != '*' && c != '_' && c != '~') return false;
  if (valid_symbols[DELIM_TEXT]) return true;
  for (int k = 0; k < 6; k++) {
    if (valid_kind(valid_symbols, c, k)) return true;
  }
  return false;
}

void *tree_sitter_medl_external_scanner_create(void) {
  Scanner *s = calloc(1, sizeof(Scanner));
  return s;
}

void tree_sitter_medl_external_scanner_destroy(void *payload) { free(payload); }

unsigned tree_sitter_medl_external_scanner_serialize(void *payload, char *buffer) {
  Scanner *s = payload;
  uint32_t depth = s->depth;
  uint32_t max = (TREE_SITTER_SERIALIZATION_BUFFER_SIZE - sizeof(uint32_t)) / sizeof(uint16_t);
  if (depth > max) depth = max;
  memcpy(buffer, &depth, sizeof(uint32_t));
  memcpy(buffer + sizeof(uint32_t), s->indents, depth * sizeof(uint16_t));
  return sizeof(uint32_t) + depth * sizeof(uint16_t);
}

void tree_sitter_medl_external_scanner_deserialize(void *payload, const char *buffer, unsigned length) {
  Scanner *s = payload;
  s->depth = 0;
  if (length >= sizeof(uint32_t)) {
    uint32_t depth;
    memcpy(&depth, buffer, sizeof(uint32_t));
    if (depth > MAX_DEPTH) depth = MAX_DEPTH;
    if (sizeof(uint32_t) + depth * sizeof(uint16_t) <= length) {
      memcpy(s->indents, buffer + sizeof(uint32_t), depth * sizeof(uint16_t));
      s->depth = depth;
    }
  }
}

bool tree_sitter_medl_external_scanner_scan(void *payload, TSLexer *lexer, const bool *valid_symbols) {
  Scanner *s = payload;

  // error recovery offers every token: take none
  if (valid_symbols[ERROR_SENTINEL]) return false;

  if (delimiter_valid(valid_symbols, lexer->lookahead)) {
    return scan_delimiter(s, lexer, valid_symbols, lexer->lookahead);
  }

  if ((valid_symbols[HEADING_ALONE] && lexer->lookahead == '#') ||
      (valid_symbols[QUOTE_ALONE] && lexer->lookahead == '>')) {
    bool heading = lexer->lookahead == '#';
    do lexer->advance(lexer, false); while (heading && lexer->lookahead == '#');
    while (lexer->lookahead == ' ' || lexer->lookahead == '\t') lexer->advance(lexer, false);
    if (!at_eol(lexer)) return false;
    lexer->mark_end(lexer);
    lexer->result_symbol = heading ? HEADING_ALONE : QUOTE_ALONE;
    return true;
  }

  if ((valid_symbols[HELD_LINE] || valid_symbols[HELD_END]) && s->depth > 0 && at_eol(lexer)) {
    lexer->mark_end(lexer);
    uint16_t top = s->indents[s->depth - 1];
    bool held = false;
    if (!lexer->eof(lexer)) {
      skip_eol(lexer);
      uint32_t blank = 0, ind = 0;
      for (;;) {
        if (lexer->eof(lexer)) break;
        ind = skip_indent(lexer, 0);
        if (lexer->eof(lexer)) break;
        if (lexer->lookahead == '\n' || lexer->lookahead == '\r') {
          blank++;
          skip_eol(lexer);
          continue;
        }
        // a line that is not blank: more indented, or attached right after
        held = ind > top || (blank == 0 && ind == top && attached_line(lexer));
        break;
      }
    }
    if (held && valid_symbols[HELD_LINE]) {
      lexer->result_symbol = HELD_LINE;
      return true;
    }
    if (!held && valid_symbols[HELD_END]) {
      s->depth--;
      lexer->result_symbol = HELD_END;
      return true;
    }
    return false;
  }

  if (valid_symbols[HEAD_END] && !at_eol(lexer)) {
    lexer->mark_end(lexer);
    if (only_trailing(lexer)) {
      lexer->result_symbol = HEAD_END;
      return true;
    }
    return false;
  }

  if (valid_symbols[HELD_START] && lexer->get_column(lexer) == 0 && !lexer->eof(lexer)) {
    lexer->mark_end(lexer);
    uint32_t ind = skip_indent(lexer, 0);
    if (s->depth < MAX_DEPTH && opens_held(lexer)) {
      s->indents[s->depth++] = (uint16_t)ind;
      lexer->result_symbol = HELD_START;
      return true;
    }
    return false;
  }

  return false;
}
