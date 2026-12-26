/* Python operators on plain scalars (int, bool, float and str) and hash
 * lookup for dicts and sets.
 *
 * `ffi_scalar_op()` returns NULL for everything it does not cover: objects,
 * vectors, NA, integers that need more than 32 bits, and all errors. The R code
 * that calls it then takes the general route, which also raises the errors. */

#include <R.h>
#include <Rinternals.h>
#include <Rversion.h>
#include <limits.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

typedef enum { NOT_PLAIN, INT_VALUE, BOOL_VALUE, FLOAT_VALUE, STR_VALUE } kind_t;

typedef struct {
  kind_t kind;
  int64_t whole;
  double real;
  SEXP text;
} scalar_t;

static scalar_t read_scalar(SEXP x) {
  scalar_t s = {NOT_PLAIN, 0, 0.0, R_NilValue};
  if (Rf_isObject(x)) return s;
  switch (TYPEOF(x)) {
  case INTSXP:
    if (XLENGTH(x) != 1 || INTEGER_RO(x)[0] == NA_INTEGER) return s;
    s.kind = INT_VALUE;
    s.whole = INTEGER_RO(x)[0];
    s.real = (double) s.whole;
    break;
  case LGLSXP:
    if (XLENGTH(x) != 1 || LOGICAL_RO(x)[0] == NA_LOGICAL) return s;
    s.kind = BOOL_VALUE;
    s.whole = LOGICAL_RO(x)[0] != 0;
    s.real = (double) s.whole;
    break;
  case REALSXP:
    if (XLENGTH(x) != 1) return s;
    s.kind = FLOAT_VALUE;
    s.real = REAL_RO(x)[0];
    break;
  case STRSXP:
    if (XLENGTH(x) != 1) return s;
    s.text = STRING_ELT(x, 0);
    if (s.text == NA_STRING || Rf_getCharCE(s.text) == CE_BYTES) return s;
    s.kind = STR_VALUE;
    break;
  default:
    break;
  }
  return s;
}

/* `int` results outside of this range are big integers. */
static SEXP int_result(int64_t value) {
  if (value < -INT_MAX || value > INT_MAX) return R_NilValue;
  return Rf_ScalarInteger((int) value);
}

static int64_t floor_div(int64_t a, int64_t b) {
  int64_t q = a / b;
  return (a % b != 0 && (a < 0) != (b < 0)) ? q - 1 : q;
}

static SEXP int_power(int64_t base, int64_t exponent) {
  if (exponent < 0) return R_NilValue;
  if (base == 0 || base == 1) return Rf_ScalarInteger(exponent == 0 ? 1 : (int) base);
  if (base == -1) return Rf_ScalarInteger(exponent % 2 == 0 ? 1 : -1);
  int64_t value = 1;
  for (int64_t i = 0; i < exponent; ++i) {
    value *= base;
    if (value < -INT_MAX || value > INT_MAX) return R_NilValue;
  }
  return Rf_ScalarInteger((int) value);
}

/* Floor quotient and remainder as CPython computes them. */
static SEXP float_div(double x, double y, int want_quotient) {
  double rest = fmod(x, y);
  double quotient = (x - rest) / y;
  if (rest != 0) {
    if ((y < 0) != (rest < 0)) {
      rest += y;
      quotient -= 1.0;
    }
  } else {
    rest = copysign(0.0, y);
  }
  if (!want_quotient) return Rf_ScalarReal(rest);
  if (quotient == 0) return Rf_ScalarReal(copysign(0.0, x / y));
  double whole = floor(quotient);
  return Rf_ScalarReal(quotient - whole > 0.5 ? whole + 1.0 : whole);
}

static int is_comparison(const char *op) {
  return op[0] == '=' || op[0] == '!' || (op[0] == '<' && op[1] != '<') || (op[0] == '>' && op[1] != '>');
}

/* `order` is negative, zero or positive, as the result of `strcmp()`. */
static SEXP comparison(const char *op, int order) {
  int or_equal = op[1] == '=';
  switch (op[0]) {
  case '=': return Rf_ScalarLogical(order == 0);
  case '!': return Rf_ScalarLogical(order != 0);
  case '<': return Rf_ScalarLogical(or_equal ? order <= 0 : order < 0);
  default: return Rf_ScalarLogical(or_equal ? order >= 0 : order > 0);
  }
}

/* Text keeps surrogates as U+10D800 to U+10DFFF and a NUL as U+10D7FF
   (surrogates.R). */
static int is_held_nul(const unsigned char *p) { return p[0] == 0xf4 && p[1] == 0x8d && p[2] == 0x9f && p[3] == 0xbf; }
static int is_held(const unsigned char *p) { return p[0] == 0xf4 && p[1] == 0x8d && p[2] >= 0xa0; }

/* Compares UTF-8 text by code points, which its bytes are in the order of. */
static int text_order(const char *x, const char *y) {
  const unsigned char *a = (const unsigned char *) x, *b = (const unsigned char *) y;
  size_t i = 0;
  while (a[i] != 0 && a[i] == b[i]) i++;
  if (a[i] == b[i]) return 0;
  size_t start = i;
  while (start > 0 && (a[start] & 0xc0) == 0x80) start--;
  if (is_held_nul(a + start)) return b[start] == 0 ? 1 : -1;
  if (is_held_nul(b + start)) return a[start] == 0 ? -1 : 1;
  if (a[start] >= 0xee && b[start] >= 0xee) {
    int held_a = is_held(a + start), held_b = is_held(b + start);
    if (held_a != held_b) return held_a ? -1 : 1;
  }
  return a[i] < b[i] ? -1 : 1;
}

static SEXP str_op(const char *op, SEXP x, SEXP y) {
  if (op[0] == '+') {
    const char *a = Rf_translateCharUTF8(x);
    const char *b = Rf_translateCharUTF8(y);
    size_t na = strlen(a), nb = strlen(b);
    if (na + nb > INT_MAX) return R_NilValue;
    char *joined = R_alloc(na + nb + 1, 1);
    memcpy(joined, a, na);
    memcpy(joined + na, b, nb);
    return Rf_ScalarString(Rf_mkCharLenCE(joined, (int) (na + nb), CE_UTF8));
  }
  if (!is_comparison(op)) return R_NilValue;
  return comparison(op, x == y ? 0 : text_order(Rf_translateCharUTF8(x), Rf_translateCharUTF8(y)));
}

static SEXP int_op(const char *op, const scalar_t *x, const scalar_t *y) {
  int64_t a = x->whole, b = y->whole;
  if (is_comparison(op)) return comparison(op, a < b ? -1 : a > b);
  switch (op[0]) {
  case '+': return int_result(a + b);
  case '-': return int_result(a - b);
  case '*':
    return op[1] == '*' ? int_power(a, b) : int_result(a * b);
  case '/':
    if (b == 0) return R_NilValue;
    return op[1] == '/' ? int_result(floor_div(a, b)) : Rf_ScalarReal(x->real / y->real);
  case '%':
    return b == 0 ? R_NilValue : int_result(a - floor_div(a, b) * b);
  case '<':
    return b < 0 || b > 31 ? R_NilValue : int_result(a * ((int64_t) 1 << b));
  case '>':
    if (b < 0) return R_NilValue;
    return int_result(b > 31 ? (a < 0 ? -1 : 0) : floor_div(a, (int64_t) 1 << b));
  }
  int64_t bits;
  switch (op[0]) {
  case '&': bits = a & b; break;
  case '|': bits = a | b; break;
  case '^': bits = a ^ b; break;
  default: return R_NilValue;
  }
  if (x->kind == BOOL_VALUE && y->kind == BOOL_VALUE) return Rf_ScalarLogical(bits != 0);
  return int_result(bits);
}

static SEXP float_op(const char *op, double x, double y) {
  if (is_comparison(op)) {
    if (ISNAN(x) || ISNAN(y)) return Rf_ScalarLogical(op[0] == '!');
    return comparison(op, x < y ? -1 : x > y);
  }
  switch (op[0]) {
  case '+': return Rf_ScalarReal(x + y);
  case '-': return Rf_ScalarReal(x - y);
  case '*': return op[1] == '*' ? R_NilValue : Rf_ScalarReal(x * y);
  case '/':
    if (y == 0) return R_NilValue;
    if (op[1] != '/') return Rf_ScalarReal(x / y);
    return float_div(x, y, 1);
  case '%':
    return y == 0 ? R_NilValue : float_div(x, y, 0);
  default: return R_NilValue;
  }
}

SEXP ffi_scalar_op(SEXP op_name, SEXP lhs, SEXP rhs) {
  scalar_t x = read_scalar(lhs);
  if (x.kind == NOT_PLAIN) return R_NilValue;
  scalar_t y = read_scalar(rhs);
  if (y.kind == NOT_PLAIN) return R_NilValue;
  const char *op = CHAR(STRING_ELT(op_name, 0));
  if (x.kind == STR_VALUE || y.kind == STR_VALUE) {
    if (x.kind == y.kind) return str_op(op, x.text, y.text);
    if (op[0] == '=' || op[0] == '!') return Rf_ScalarLogical(op[0] == '!');
    return R_NilValue;
  }
  if (x.kind == FLOAT_VALUE || y.kind == FLOAT_VALUE) return float_op(op, x.real, y.real);
  return int_op(op, &x, &y);
}

SEXP ffi_scalar_neg(SEXP operand) {
  scalar_t x = read_scalar(operand);
  if (x.kind == FLOAT_VALUE) return Rf_ScalarReal(-x.real);
  if (x.kind == INT_VALUE || x.kind == BOOL_VALUE) return int_result(-x.whole);
  return R_NilValue;
}

/* ---- Lookup of hash keys ------------------------------------------------- */

/* The text that stands for the hash of a plain scalar; see `hash_key()` in R. */
SEXP ffi_scalar_hash_key(SEXP key) {
  scalar_t x = read_scalar(key);
  char number[32];
  switch (x.kind) {
  case FLOAT_VALUE:
    /* `hash(2.0) == hash(2)`. Other floats need the general route. */
    if (!(fabs(x.real) < 9007199254740992.0) || x.real != floor(x.real)) return R_NilValue;
    x.whole = (int64_t) x.real;
    /* fallthrough */
  case INT_VALUE:
  case BOOL_VALUE:
    snprintf(number, sizeof number, "num:%.0f", (double) x.whole);
    return Rf_mkString(number);
  case STR_VALUE: {
    const char *text = Rf_translateCharUTF8(x.text);
    size_t n = strlen(text);
    if (n > INT_MAX - 5) return R_NilValue;
    char *res = R_alloc(n + 5, 1);
    memcpy(res, "str:", 4);
    memcpy(res + 4, text, n + 1);
    return Rf_ScalarString(Rf_mkCharLenCE(res, (int) (n + 4), CE_UTF8));
  }
  default:
    return R_NilValue;
  }
}

static uint32_t text_hash(const char *text) {
  uint32_t h = 2166136261u;
  for (; *text; ++text) h = (h ^ (unsigned char) *text) * 16777619u;
  return h;
}

static int same_text(SEXP a, SEXP b) {
  return a == b || strcmp(Rf_translateCharUTF8(a), Rf_translateCharUTF8(b)) == 0;
}

/* The index of a character vector: element 0 is the number of entries, and the
 * others are an open-addressing table of 1-based positions, 0 where empty. */
static void index_insert(int *index, uint32_t mask, SEXP hashes, int position) {
  uint32_t slot = text_hash(Rf_translateCharUTF8(STRING_ELT(hashes, position - 1))) & mask;
  while (index[slot + 1] != 0) slot = (slot + 1) & mask;
  index[slot + 1] = position;
}

/* Bring `index` up to date after elements were added at the end of `hashes`.
 * It is changed in place, so nothing but one container may refer to it. */
SEXP ffi_index_sync(SEXP index, SEXP hashes) {
  int n = Rf_length(hashes);
  int known = 0;
  uint32_t size = 0;
  if (index != R_NilValue) {
    known = INTEGER(index)[0];
    size = (uint32_t) Rf_length(index) - 1;
  }
  if (index == R_NilValue || known > n || (uint32_t) n > size / 2) {
    if (n > (1 << 28)) Rf_error("too many keys.");
    size = 64;
    while (size / 4 < (uint32_t) n) size *= 2;
    index = Rf_allocVector(INTSXP, (R_xlen_t) size + 1);
    memset(INTEGER(index), 0, ((size_t) size + 1) * sizeof(int));
    known = 0;
  }
  PROTECT(index);
  const void *vmax = vmaxget();
  for (int i = known; i < n; ++i) {
    index_insert(INTEGER(index), size - 1, hashes, i + 1);
    vmaxset(vmax);
  }
  INTEGER(index)[0] = n;
  UNPROTECT(1);
  return index;
}

/* All positions of `key` in `hashes`, in order. `index` may be NULL. */
SEXP ffi_index_find(SEXP index, SEXP hashes, SEXP key) {
  SEXP text = STRING_ELT(key, 0);
  int found = 0;
  int first = 0;
  SEXP res = R_NilValue;
  /* The first pass counts and the second one fills in. Most keys occur once. */
  for (int pass = 0; pass < 2; ++pass) {
    int count = 0;
    if (index == R_NilValue) {
      int n = Rf_length(hashes);
      for (int i = 0; i < n; ++i) {
        if (!same_text(STRING_ELT(hashes, i), text)) continue;
        if (pass == 0) first = i + 1; else INTEGER(res)[count] = i + 1;
        ++count;
      }
    } else {
      const int *table = INTEGER_RO(index) + 1;
      uint32_t mask = (uint32_t) Rf_length(index) - 2;
      uint32_t slot = text_hash(Rf_translateCharUTF8(text)) & mask;
      for (; table[slot] != 0; slot = (slot + 1) & mask) {
        if (!same_text(STRING_ELT(hashes, table[slot] - 1), text)) continue;
        if (pass == 0) first = table[slot]; else INTEGER(res)[count] = table[slot];
        ++count;
      }
    }
    if (pass == 1) break;
    found = count;
    if (found == 0) return Rf_allocVector(INTSXP, 0);
    if (found == 1) return Rf_ScalarInteger(first);
    res = PROTECT(Rf_allocVector(INTSXP, found));
  }
  UNPROTECT(1);
  return res;
}

/* How the arguments of a call are written: 0 = by position, 1 = also `...`,
 * 2 = some have names. */
SEXP ffi_call_kind(SEXP call) {
  int kind = 0;
  if (TYPEOF(call) != LANGSXP) return ScalarInteger(kind);
  for (SEXP arg = CDR(call); arg != R_NilValue; arg = CDR(arg)) {
    if (TAG(arg) != R_NilValue) return ScalarInteger(2);
    if (CAR(arg) == R_DotsSymbol) kind = 1;
  }
  return ScalarInteger(kind);
}

static SEXP variable_of(SEXP env, SEXP symbol) {
#if R_VERSION >= R_Version(4, 5, 0)
  return R_getVarEx(symbol, env, FALSE, R_NilValue);
#else
  SEXP value = findVarInFrame(env, symbol);
  if (TYPEOF(value) == PROMSXP) value = eval(value, env);
  return value == R_UnboundValue ? R_NilValue : value;
#endif
}

/* R keeps one copy of each string per encoding, so most names are the same object. */
static int same_name(SEXP a, SEXP b) {
  if (a == b) return 1;
  if (a == NA_STRING || b == NA_STRING || getCharCE(a) == getCharCE(b)) return 0;
  const void *vmax = vmaxget();
  int same = strcmp(translateCharUTF8(a), translateCharUTF8(b)) == 0;
  vmaxset(vmax);
  return same;
}

/* The first class of `mro` that has the attribute `name` in its `dict`. */
SEXP ffi_find_in_mro(SEXP mro, SEXP name) {
  static SEXP dict_symbol = NULL;
  if (dict_symbol == NULL) dict_symbol = install("dict");
  if (TYPEOF(mro) != VECSXP || TYPEOF(name) != STRSXP || XLENGTH(name) != 1) error("invalid class or attribute name");
  const char *fields[] = {"found", "attr", "owner", ""};
  SEXP hit = PROTECT(mkNamed(VECSXP, fields));
  SET_VECTOR_ELT(hit, 0, ScalarLogical(FALSE));
  SEXP wanted = STRING_ELT(name, 0);
  for (R_xlen_t i = 0; i < XLENGTH(mro); i++) {
    SEXP cls = VECTOR_ELT(mro, i);
    if (TYPEOF(cls) != ENVSXP) error("invalid class");
    SEXP dict = PROTECT(variable_of(cls, dict_symbol));
    SEXP names = PROTECT(getAttrib(dict, R_NamesSymbol));
    if (TYPEOF(dict) == VECSXP && TYPEOF(names) == STRSXP) {
      for (R_xlen_t k = 0; k < XLENGTH(names); k++) {
        if (same_name(STRING_ELT(names, k), wanted)) {
          SET_VECTOR_ELT(hit, 0, ScalarLogical(TRUE));
          SET_VECTOR_ELT(hit, 1, VECTOR_ELT(dict, k));
          SET_VECTOR_ELT(hit, 2, cls);
          UNPROTECT(3);
          return hit;
        }
      }
    }
    UNPROTECT(2);
  }
  UNPROTECT(1);
  return hit;
}

typedef struct { double hi, lo; } double_length_t;

static double_length_t exact_sum(double a, double b) {
  double x = a + b;
  double z = x - a;
  double_length_t out = {x, (a - (x - z)) + (b - z)};
  return out;
}

/* `math.sumprod()` of floats: three doubles hold the sum, as in CPython. */
SEXP ffi_sumprod(SEXP p, SEXP q) {
  const double *x = REAL_RO(p), *y = REAL_RO(q);
  double hi = 0.0, lo = 0.0, tiny = 0.0;
  for (R_xlen_t i = 0; i < XLENGTH(p); i++) {
    /* `volatile`: some compilers would join this with the next addition. */
    volatile double product = x[i] * y[i];
    double_length_t sum = exact_sum(hi, product);
    double_length_t r1 = exact_sum(lo, fma(x[i], y[i], -product));
    double_length_t r2 = exact_sum(r1.hi, sum.lo);
    hi = sum.hi;
    lo = r2.hi;
    tiny += r1.lo + r2.lo;
  }
  double_length_t last = exact_sum(lo, hi);
  return Rf_ScalarReal(tiny + last.lo + last.hi);
}

/* Characters of strings. A string is UTF-8, where the bytes 10xxxxxx continue a
 * character. */

static int starts_character(char byte) { return ((unsigned char) byte & 0xC0) != 0x80; }

/* The byte where the character `n` after `at` starts, at most `end`. */
static const char *skip_characters(const char *at, const char *end, R_xlen_t n) {
  while (n > 0 && at < end) {
    at++;
    while (at < end && !starts_character(*at)) at++;
    n--;
  }
  return at;
}

static R_xlen_t count_characters(const char *at, const char *end) {
  R_xlen_t n = 0;
  for (; at < end; at++) n += starts_character(*at);
  return n;
}

/* `s[start:stop]`; `one` is TRUE for `s[start]`, which is NULL outside `s`. */
SEXP ffi_text_part(SEXP s, SEXP start, SEXP stop, SEXP one) {
  const char *text = Rf_translateCharUTF8(STRING_ELT(s, 0));
  const char *end = text + strlen(text);
  R_xlen_t from = Rf_asInteger(start), to = Rf_asInteger(stop);
  int single = Rf_asLogical(one);
  if (from < 0 || (to < 0 && !single)) {
    R_xlen_t n = count_characters(text, end);
    if (from < 0) from += n;
    if (to < 0) to += n;
    if (from < 0) {
      if (single) return R_NilValue;
      from = 0;
    }
  }
  const char *first = skip_characters(text, end, from);
  if (single && first == end) return R_NilValue;
  R_xlen_t n = single ? 1 : to - from;
  const char *last = n > 0 ? skip_characters(first, end, n) : first;
  return Rf_ScalarString(Rf_mkCharLenCE(first, (int) (last - first), CE_UTF8));
}

/* Which strings have a character from U+10D7FF to U+10DFFF, which stand for NUL
 * and the surrogates: the bytes F4 8D 9F BF and F4 8D A0..BF xx. */
SEXP ffi_has_held(SEXP texts) {
  R_xlen_t n = XLENGTH(texts);
  SEXP out = PROTECT(Rf_allocVector(LGLSXP, n));
  for (R_xlen_t i = 0; i < n; i++) {
    const unsigned char *at = (const unsigned char *) CHAR(STRING_ELT(texts, i));
    int held = 0;
    while (!held && (at = (const unsigned char *) strchr((const char *) at, 0xF4)) != NULL) {
      held = at[1] == 0x8D && ((at[2] == 0x9F && at[3] == 0xBF) || (at[2] >= 0xA0 && at[2] <= 0xBF));
      at++;
    }
    LOGICAL(out)[i] = held;
  }
  UNPROTECT(1);
  return out;
}

/* Whether a string has only characters below 128. */
SEXP ffi_text_is_plain(SEXP s) {
  const char *at = CHAR(STRING_ELT(s, 0));
  while (*at != '\0' && (unsigned char) *at < 0x80) at++;
  return Rf_ScalarLogical(*at == '\0');
}
