/* The order of the elements of a set, as in CPython (Objects/setobject.c).
 *
 * CPython iterates over a set in the order of its hash table, which depends on
 * the hashes of the elements and on what was added and removed before. This
 * file keeps a copy of that table next to the elements: a raw vector with a
 * header and one slot per entry. A slot holds the hash of an element and its
 * 1-based position in the R list with the elements.
 *
 * Only numbers, None, and tuples and frozensets of them have such hashes.
 * CPython makes the hashes of text different in each process and derives others
 * from memory addresses. `FALSE` in place of a table stands for a set with such
 * elements; its order is that of insertion.
 *
 * Hashes are 64-bit integers. In R they are doubles with the same bits. */

#include <R.h>
#include <Rinternals.h>
#include <math.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#define MODULUS (((uint64_t) 1 << 61) - 1)
#define LINEAR_PROBES 9
#define UNUSED 0
#define DUMMY (-1)

typedef struct { int64_t mask, fill, used, finger; } header_t;
typedef struct { int64_t hash, position; } slot_t;

static header_t *header(SEXP table) { return (header_t *) RAW(table); }
static slot_t *slots(SEXP table) { return (slot_t *) (RAW(table) + sizeof(header_t)); }

static SEXP new_table(int64_t size) {
  if (size > ((int64_t) 1 << 40)) Rf_error("the set is too large.");
  R_xlen_t bytes = (R_xlen_t) (sizeof(header_t) + (size_t) size * sizeof(slot_t));
  SEXP table = Rf_allocVector(RAWSXP, bytes);
  memset(RAW(table), 0, (size_t) bytes);
  header(table)->mask = size - 1;
  return table;
}

/* ---- Hashes ------------------------------------------------------------- */

static SEXP hash_to_r(int64_t hash) {
  double bits;
  memcpy(&bits, &hash, sizeof bits);
  return Rf_ScalarReal(bits);
}

static int64_t hash_from_r(double bits) {
  int64_t hash;
  memcpy(&hash, &bits, sizeof hash);
  return hash;
}

static int64_t signed_hash(uint64_t size, int negative) {
  int64_t hash = negative ? -(int64_t) size : (int64_t) size;
  return hash == -1 ? -2 : hash;
}

/* `_Py_HashDouble()`. The value is not NaN. */
static int64_t hash_double(double value) {
  if (isinf(value)) return value > 0 ? 314159 : -314159;
  int exponent;
  double m = frexp(value, &exponent);
  int negative = m < 0;
  if (negative) m = -m;
  uint64_t x = 0;
  while (m != 0) {
    x = ((x << 28) & MODULUS) | x >> 33;
    m *= 268435456.0;
    exponent -= 28;
    uint64_t y = (uint64_t) m;
    m -= (double) y;
    x += y;
    if (x >= MODULUS) x -= MODULUS;
  }
  exponent = exponent >= 0 ? exponent % 61 : 60 - ((-1 - exponent) % 61);
  if (exponent != 0) x = ((x << exponent) & MODULUS) | x >> (61 - exponent);
  return signed_hash(x, negative);
}

/* The hash of a plain number. Returns 0 if `x` is something else. */
static int hash_number(SEXP x, int64_t *hash) {
  if (x == R_NilValue || Rf_isObject(x) || !Rf_isVector(x) || XLENGTH(x) != 1) return 0;
  double value;
  switch (TYPEOF(x)) {
  case INTSXP:
    if (INTEGER_RO(x)[0] == NA_INTEGER) return 0;
    *hash = INTEGER_RO(x)[0] == -1 ? -2 : INTEGER_RO(x)[0];
    return 1;
  case LGLSXP:
    if (LOGICAL_RO(x)[0] == NA_LOGICAL) return 0;
    *hash = LOGICAL_RO(x)[0] != 0;
    return 1;
  case REALSXP:
    value = REAL_RO(x)[0];
    if (ISNAN(value)) return 0;
    *hash = hash_double(value);
    return 1;
  case CPLXSXP: {
    Rcomplex z = COMPLEX_RO(x)[0];
    if (ISNAN(z.r) || ISNAN(z.i)) return 0;
    uint64_t sum = (uint64_t) hash_double(z.r) + 1000003u * (uint64_t) hash_double(z.i);
    *hash = (int64_t) sum == -1 ? -2 : (int64_t) sum;
    return 1;
  }
  default:
    return 0;
  }
}

static uint64_t add_mod(uint64_t a, uint64_t b) { return (a + b) % MODULUS; }

/* The hash of an int that is written in decimal digits. */
static int64_t hash_digits(const char *text) {
  int negative = *text == '-';
  uint64_t rest = 0;
  for (text += negative; *text; ++text) {
    uint64_t twice = add_mod(rest, rest);
    uint64_t eight = add_mod(twice, twice);
    eight = add_mod(eight, eight);
    rest = add_mod(add_mod(eight, twice), (uint64_t) (*text - '0'));
  }
  return signed_hash(rest, negative);
}

/* `tuple_hash()`, which follows xxHash. */
static int64_t hash_tuple(const double *items, R_xlen_t n) {
  const uint64_t p1 = 11400714785074694791u, p2 = 14029467366897019727u, p5 = 2870177450012600261u;
  uint64_t acc = p5;
  for (R_xlen_t i = 0; i < n; ++i) {
    acc += (uint64_t) hash_from_r(items[i]) * p2;
    acc = (acc << 31) | (acc >> 33);
    acc *= p1;
  }
  acc += (uint64_t) n ^ (p5 ^ 3527539u);
  return acc == (uint64_t) -1 ? 1546275796 : (int64_t) acc;
}

/* `frozenset_hash()`. */
static int64_t hash_frozenset(const double *items, R_xlen_t n) {
  uint64_t hash = 0;
  for (R_xlen_t i = 0; i < n; ++i) {
    uint64_t h = (uint64_t) hash_from_r(items[i]);
    hash ^= ((h ^ 89869747u) ^ (h << 16)) * 3644798167u;
  }
  hash ^= ((uint64_t) n + 1) * 1927868237u;
  hash ^= (hash >> 11) ^ (hash >> 25);
  hash = hash * 69069u + 907133923u;
  return hash == (uint64_t) -1 ? 590923713 : (int64_t) hash;
}

/* The hash of `x`: a plain number, the digits of an int, or the hashes of the
 * items of a tuple or a frozenset. NULL if `x` is something else. */
SEXP ffi_hash(SEXP x, SEXP kind) {
  const char *what = CHAR(STRING_ELT(kind, 0));
  int64_t hash;
  switch (what[0]) {
  case 'n': return hash_number(x, &hash) ? hash_to_r(hash) : R_NilValue;
  case 'd': return hash_to_r(hash_digits(CHAR(STRING_ELT(x, 0))));
  case 't': return hash_to_r(hash_tuple(REAL_RO(x), XLENGTH(x)));
  default: return hash_to_r(hash_frozenset(REAL_RO(x), XLENGTH(x)));
  }
}

/* The hash as text, because R has no 64-bit integers. */
SEXP ffi_hash_text(SEXP hash) {
  char text[32];
  snprintf(text, sizeof text, "%lld", (long long) hash_from_r(REAL_RO(hash)[0]));
  return Rf_mkString(text);
}

/* ---- The table ---------------------------------------------------------- */

/* The slot for an element that the table does not have: the last one of a
 * removed element on the way to an unused one, or else the unused one. */
static slot_t *free_slot(SEXP table, int64_t hash) {
  uint64_t mask = (uint64_t) header(table)->mask;
  uint64_t perturb = (uint64_t) hash;
  uint64_t i = (uint64_t) hash & mask;
  slot_t *reusable = NULL;
  for (;;) {
    slot_t *slot = slots(table) + i;
    int probes = i + LINEAR_PROBES <= mask ? LINEAR_PROBES : 0;
    do {
      if (slot->position == UNUSED) return reusable ? reusable : slot;
      if (slot->position == DUMMY) reusable = slot;
      ++slot;
    } while (probes--);
    perturb >>= 5;
    i = (i * 5 + 1 + perturb) & mask;
  }
}

/* Returns whether the element took an unused slot. */
static int put(SEXP table, int64_t hash, int64_t position) {
  slot_t *slot = free_slot(table, hash);
  int unused = slot->position == UNUSED;
  slot->hash = hash;
  slot->position = position;
  header(table)->fill += unused;
  ++header(table)->used;
  return unused;
}

/* A table for more than `wanted` elements without the removed ones. */
static SEXP resized(SEXP table, int64_t wanted) {
  int64_t size = 8;
  while (size <= wanted) size <<= 1;
  SEXP out = PROTECT(new_table(size));
  header(out)->finger = header(table)->finger;
  const slot_t *from = slots(table);
  for (int64_t i = 0; i <= header(table)->mask; ++i) {
    if (from[i].position > 0) put(out, from[i].hash, from[i].position);
  }
  UNPROTECT(1);
  return out;
}

static int64_t grown_size(const header_t *h) { return h->used > 50000 ? h->used * 2 : h->used * 4; }

/* The functions below change `table` in place, so only one set may use it. They
 * return the table, which is a new one if it had to grow. */

/* Add an element. `hash` is NULL for plain numbers. Returns NULL if the hash of
 * `x` is not known here, and FALSE if CPython has no fixed hash for it. */
SEXP ffi_set_add(SEXP table, SEXP x, SEXP position, SEXP hash) {
  int64_t h;
  if (hash != R_NilValue) {
    h = hash_from_r(REAL_RO(hash)[0]);
  } else if (TYPEOF(x) == STRSXP && XLENGTH(x) == 1 && !Rf_isObject(x) && LENGTH(STRING_ELT(x, 0)) == 0) {
    h = 0;
  } else if (!Rf_isObject(x) && (TYPEOF(x) == STRSXP || TYPEOF(x) == RAWSXP)) {
    return Rf_ScalarLogical(FALSE);
  } else if (!hash_number(x, &h)) {
    return R_NilValue;
  }
  PROTECT(table = table == R_NilValue ? new_table(8) : table);
  int unused = put(table, h, Rf_asInteger(position));
  const header_t *now = header(table);
  if (unused && now->fill * 5 >= now->mask * 3) table = resized(table, grown_size(now));
  UNPROTECT(1);
  return table;
}

static void forget(SEXP table, slot_t *slot) {
  int64_t gone = slot->position;
  slot->position = DUMMY;
  slot->hash = -1;
  --header(table)->used;
  slot_t *all = slots(table);
  for (int64_t i = 0; i <= header(table)->mask; ++i) {
    if (all[i].position > gone) --all[i].position;
  }
}

/* Remove the element at `position`, and count the later ones one lower. */
SEXP ffi_set_discard(SEXP table, SEXP position) {
  int64_t wanted = Rf_asInteger(position);
  slot_t *slot = slots(table);
  while (slot->position != wanted) ++slot;
  forget(table, slot);
  return table;
}

/* Remove the element that `pop()` takes. Returns its position. */
SEXP ffi_set_pop(SEXP table) {
  header_t *h = header(table);
  int64_t i = h->finger & h->mask;
  while (slots(table)[i].position <= 0) i = i == h->mask ? 0 : i + 1;
  int position = (int) slots(table)[i].position;
  forget(table, slots(table) + i);
  h->finger = i + 1;
  return Rf_ScalarInteger(position);
}

/* Make room for `more` elements at once, as `set.update()` does. */
SEXP ffi_set_reserve(SEXP table, SEXP more) {
  int64_t n = Rf_asInteger(more);
  PROTECT(table = table == R_NilValue ? new_table(8) : table);
  const header_t *h = header(table);
  if ((h->fill + n) * 5 >= h->mask * 3) table = resized(table, (h->used + n) * 2);
  UNPROTECT(1);
  return table;
}

/* Drop the marks of removed elements if there are many. */
SEXP ffi_set_compact(SEXP table) {
  const header_t *h = header(table);
  return h->fill - h->used <= h->mask / 4 ? table : resized(table, grown_size(h));
}

/* The table of an empty set after it took over all elements of another set.
 * There has to be room for them. NULL if the table has marks of removed
 * elements, which change where the new ones go. */
SEXP ffi_set_copy(SEXP table, SEXP other) {
  const header_t *from = header(other);
  if (header(table)->fill > 0) return R_NilValue;
  if (header(table)->mask == from->mask && from->fill == from->used) {
    memcpy(slots(table), slots(other), (size_t) (from->mask + 1) * sizeof(slot_t));
    header(table)->fill = header(table)->used = from->used;
  } else {
    for (int64_t i = 0; i <= from->mask; ++i) {
      const slot_t *slot = slots(other) + i;
      if (slot->position > 0) put(table, slot->hash, slot->position);
    }
  }
  return table;
}

/* The positions of the elements in the order of the table, after which the
 * table counts them in this order. NULL if they are in this order already. */
SEXP ffi_set_order(SEXP table) {
  slot_t *all = slots(table);
  int64_t mask = header(table)->mask;
  int64_t n = 0;
  int sorted = 1;
  for (int64_t i = 0; i <= mask && sorted; ++i) {
    if (all[i].position > 0 && all[i].position != ++n) sorted = 0;
  }
  if (sorted) return R_NilValue;
  SEXP order = PROTECT(Rf_allocVector(INTSXP, (R_xlen_t) header(table)->used));
  n = 0;
  for (int64_t i = 0; i <= mask; ++i) {
    if (all[i].position <= 0) continue;
    INTEGER(order)[n] = (int) all[i].position;
    all[i].position = ++n;
  }
  UNPROTECT(1);
  return order;
}
