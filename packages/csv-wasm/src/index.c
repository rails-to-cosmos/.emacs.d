#include <stdbool.h>
#include <stdint.h>

enum { kChunk = 16384, kRows = 1048576, kColumns = 1024 };
static uint8_t input[kChunk];
static uint32_t starts[kRows + 1];
static unsigned rows, columns, column, offset, start;
static bool quoted, pending_quote, nonempty;
static bool seen[kColumns], text[kColumns];

__attribute__((export_name("og_alloc"))) uint8_t* Allocate(unsigned length) {
  if (length > kChunk) __builtin_trap();
  return input;
}

__attribute__((export_name("og_free"))) void Release(uint8_t* data,
                                                     unsigned length) {
  if (data != input || length > kChunk) __builtin_trap();
}

// Match the viewer's trimmed decimal syntax, including optional exponents.
enum State {
  kEmpty,
  kSign,
  kInteger,
  kDot,
  kFraction,
  kE,
  kESign,
  kExponent,
  kSpace,
  kText
};
static enum State state;

static bool Number(void) {
  return state == kInteger || state == kFraction || state == kExponent ||
         state == kSpace;
}

static void Value(uint8_t c) {
  nonempty = true;
  if (state == kText) return;
  if (c == ' ' || c == '\t' || c == '\r' || c == '\n') {
    if (state != kEmpty) state = Number() ? kSpace : kText;
  } else if (c >= '0' && c <= '9') {
    if (state <= kInteger)
      state = kInteger;
    else if (state <= kFraction)
      state = kFraction;
    else
      state = state <= kExponent ? kExponent : kText;
  } else if (c == '+' || c == '-') {
    state = state == kEmpty ? kSign : state == kE ? kESign : kText;
  } else if (c == '.') {
    state = state == kInteger ? kFraction : state <= kSign ? kDot : kText;
  } else if ((c == 'e' || c == 'E') &&
             (state == kInteger || state == kFraction)) {
    state = kE;
  } else {
    state = kText;
  }
}

static void Field(bool header) {
  if (column >= kColumns) __builtin_trap();
  if ((!header || rows) && state != kEmpty) {
    seen[column] = true;
    if (!Number()) text[column] = true;
  }
  ++column;
  state = kEmpty;
}

static void Row(bool header) {
  if (column || nonempty) {
    if (rows >= kRows) __builtin_trap();
    Field(header);
    if (column > columns) columns = column;
    starts[rows++] = start;
  }
  column = 0;
  nonempty = false;
  start = offset + 1;
}

// A quote at the end of a chunk can be the first half of a doubled quote.
__attribute__((export_name("feed"))) unsigned Feed(const uint8_t* data,
                                                   unsigned length,
                                                   unsigned sep, bool header,
                                                   bool last) {
  if (data != input || length > kChunk || length > INT32_MAX - offset)
    __builtin_trap();
  for (unsigned i = 0; i < length; ++i, ++offset) {
    uint8_t c = data[i];
    if (pending_quote) {
      pending_quote = false;
      if (c == '"') {
        Value(c);
        continue;
      }
      quoted = false;
    }
    if (c == '"') {
      if (quoted)
        pending_quote = true;
      else
        quoted = true;
    } else if (quoted)
      Value(c);
    else if (c == sep)
      Field(header);
    else if (c == '\n')
      Row(header);
    else if (c != '\r')
      Value(c);
  }
  if (last) {
    if (quoted && !pending_quote) return -1;
    Row(header);
    starts[rows] = offset;
  }
  return rows;
}

__attribute__((export_name("at"))) unsigned At(unsigned i) {
  if (i > rows) __builtin_trap();
  return starts[i];
}

__attribute__((export_name("width"))) unsigned Width(void) { return columns; }

__attribute__((export_name("numeric"))) int Numeric(unsigned i) {
  if (i >= columns) __builtin_trap();
  return seen[i] && !text[i];
}
