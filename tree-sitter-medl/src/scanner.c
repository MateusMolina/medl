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
//
// The tokens are zero-width so that the grammar's own tokens read the line
// breaks and the indentation. Indentation counts columns, a tab advancing to
// the next multiple of 4 (@parser/nest-columns).

#include "tree_sitter/parser.h"

#include <stdbool.h>
#include <stdlib.h>
#include <stdint.h>
#include <string.h>

enum TokenType { HELD_START, HELD_LINE, HELD_END, HEAD_END, ERROR_SENTINEL };

#define MAX_DEPTH 256
#define MAX_SCAN 100000

typedef struct {
  uint32_t depth;
  uint16_t indents[MAX_DEPTH];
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
