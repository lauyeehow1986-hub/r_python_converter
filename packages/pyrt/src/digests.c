/* Message digests of `hashlib`: SHA-3 (FIPS 202) and BLAKE2 (RFC 7693). */
#include <stdint.h>
#include <string.h>

#include <R.h>
#include <Rinternals.h>

static uint64_t rotl64(uint64_t x, int n) { return n == 0 ? x : (x << n) | (x >> (64 - n)); }
static uint64_t rotr64(uint64_t x, int n) { return (x >> n) | (x << (64 - n)); }
static uint32_t rotr32(uint32_t x, int n) { return (x >> n) | (x << (32 - n)); }

/* ---- SHA-3 ---------------------------------------------------------------- */

static const uint64_t keccak_rounds[24] = {
    0x0000000000000001ULL, 0x0000000000008082ULL, 0x800000000000808aULL, 0x8000000080008000ULL,
    0x000000000000808bULL, 0x0000000080000001ULL, 0x8000000080008081ULL, 0x8000000000008009ULL,
    0x000000000000008aULL, 0x0000000000000088ULL, 0x0000000080008009ULL, 0x000000008000000aULL,
    0x000000008000808bULL, 0x800000000000008bULL, 0x8000000000008089ULL, 0x8000000000008003ULL,
    0x8000000000008002ULL, 0x8000000000000080ULL, 0x000000000000800aULL, 0x800000008000000aULL,
    0x8000000080008081ULL, 0x8000000000008080ULL, 0x0000000080000001ULL, 0x8000000080008008ULL};

static void keccak(uint64_t a[25]) {
  for (int round = 0; round < 24; ++round) {
    uint64_t c[5], b[25];
    for (int x = 0; x < 5; ++x) c[x] = a[x] ^ a[x + 5] ^ a[x + 10] ^ a[x + 15] ^ a[x + 20];
    for (int x = 0; x < 5; ++x) {
      uint64_t d = c[(x + 4) % 5] ^ rotl64(c[(x + 1) % 5], 1);
      for (int y = 0; y < 25; y += 5) a[x + y] ^= d;
    }
    b[0] = a[0];
    for (int t = 0, x = 1, y = 0; t < 24; ++t) {
      int next = (2 * x + 3 * y) % 5;
      b[y + 5 * next] = rotl64(a[x + 5 * y], ((t + 1) * (t + 2) / 2) % 64);
      x = y;
      y = next;
    }
    for (int y = 0; y < 25; y += 5) {
      for (int x = 0; x < 5; ++x) a[x + y] = b[x + y] ^ (~b[(x + 1) % 5 + y] & b[(x + 2) % 5 + y]);
    }
    a[0] ^= keccak_rounds[round];
  }
}

static void xor_byte(uint64_t state[25], int at, uint8_t byte) { state[at / 8] ^= (uint64_t) byte << (8 * (at % 8)); }

/* `rate` is the size of a block, `suffix` the first byte of the padding. */
SEXP ffi_sha3(SEXP data, SEXP rate, SEXP suffix, SEXP size) {
  const uint8_t* bytes = RAW(data);
  R_xlen_t n = XLENGTH(data);
  int block = Rf_asInteger(rate), wanted = Rf_asInteger(size), at = 0;
  uint64_t state[25] = {0};
  for (R_xlen_t i = 0; i < n; ++i) {
    xor_byte(state, at, bytes[i]);
    if (++at == block) {
      keccak(state);
      at = 0;
    }
  }
  xor_byte(state, at, (uint8_t) Rf_asInteger(suffix));
  xor_byte(state, block - 1, 0x80);
  SEXP out = PROTECT(Rf_allocVector(RAWSXP, wanted));
  for (int i = 0; i < wanted; ++i) {
    if (i % block == 0) keccak(state);
    RAW(out)[i] = (uint8_t) (state[(i % block) / 8] >> (8 * ((i % block) % 8)));
  }
  UNPROTECT(1);
  return out;
}

/* ---- BLAKE2 --------------------------------------------------------------- */

static const uint8_t blake2_order[10][16] = {
    {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15}, {14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3},
    {11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4}, {7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8},
    {9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13}, {2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9},
    {12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11}, {13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10},
    {6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5}, {10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0}};

/* The cells that each of the eight steps of a round mixes. */
static const uint8_t blake2_cells[8][4] = {{0, 4, 8, 12}, {1, 5, 9, 13}, {2, 6, 10, 14}, {3, 7, 11, 15},
                                           {0, 5, 10, 15}, {1, 6, 11, 12}, {2, 7, 8, 13}, {3, 4, 9, 14}};

static const uint64_t blake2b_start[8] = {
    0x6a09e667f3bcc908ULL, 0xbb67ae8584caa73bULL, 0x3c6ef372fe94f82bULL, 0xa54ff53a5f1d36f1ULL,
    0x510e527fade682d1ULL, 0x9b05688c2b3e6c1fULL, 0x1f83d9abfb41bd6bULL, 0x5be0cd19137e2179ULL};

static const uint32_t blake2s_start[8] = {0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
                                          0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19};

static uint64_t read_bytes(const uint8_t* p, int n) {
  uint64_t out = 0;
  for (int i = 0; i < n; ++i) out |= (uint64_t) p[i] << (8 * i);
  return out;
}

static void blake2b_block(uint64_t h[8], const uint8_t* block, uint64_t count, int last, int last_node) {
  uint64_t v[16], m[16];
  for (int i = 0; i < 16; ++i) m[i] = read_bytes(block + 8 * i, 8);
  for (int i = 0; i < 8; ++i) {
    v[i] = h[i];
    v[i + 8] = blake2b_start[i];
  }
  v[12] ^= count;
  if (last) v[14] = ~v[14];
  if (last && last_node) v[15] = ~v[15];
  for (int round = 0; round < 12; ++round) {
    for (int g = 0; g < 8; ++g) {
      uint64_t *a = v + blake2_cells[g][0], *b = v + blake2_cells[g][1];
      uint64_t *c = v + blake2_cells[g][2], *d = v + blake2_cells[g][3];
      *a += *b + m[blake2_order[round % 10][2 * g]];
      *d = rotr64(*d ^ *a, 32);
      *c += *d;
      *b = rotr64(*b ^ *c, 24);
      *a += *b + m[blake2_order[round % 10][2 * g + 1]];
      *d = rotr64(*d ^ *a, 16);
      *c += *d;
      *b = rotr64(*b ^ *c, 63);
    }
  }
  for (int i = 0; i < 8; ++i) h[i] ^= v[i] ^ v[i + 8];
}

static void blake2s_block(uint32_t h[8], const uint8_t* block, uint64_t count, int last, int last_node) {
  uint32_t v[16], m[16];
  for (int i = 0; i < 16; ++i) m[i] = (uint32_t) read_bytes(block + 4 * i, 4);
  for (int i = 0; i < 8; ++i) {
    v[i] = h[i];
    v[i + 8] = blake2s_start[i];
  }
  v[12] ^= (uint32_t) count;
  v[13] ^= (uint32_t) (count >> 32);
  if (last) v[14] = ~v[14];
  if (last && last_node) v[15] = ~v[15];
  for (int round = 0; round < 10; ++round) {
    for (int g = 0; g < 8; ++g) {
      uint32_t *a = v + blake2_cells[g][0], *b = v + blake2_cells[g][1];
      uint32_t *c = v + blake2_cells[g][2], *d = v + blake2_cells[g][3];
      *a += *b + m[blake2_order[round][2 * g]];
      *d = rotr32(*d ^ *a, 16);
      *c += *d;
      *b = rotr32(*b ^ *c, 12);
      *a += *b + m[blake2_order[round][2 * g + 1]];
      *d = rotr32(*d ^ *a, 8);
      *c += *d;
      *b = rotr32(*b ^ *c, 7);
    }
  }
  for (int i = 0; i < 8; ++i) h[i] ^= v[i] ^ v[i + 8];
}

/* `params` is the parameter block: 64 bytes for BLAKE2b, 32 for BLAKE2s. `data`
 * begins with the block of the key, if there is one. */
SEXP ffi_blake2(SEXP data, SEXP params, SEXP last_node) {
  const uint8_t *bytes = RAW(data), *setup = RAW(params);
  R_xlen_t n = XLENGTH(data), at = 0;
  int wide = XLENGTH(params) == 64, block = wide ? 128 : 64, node = Rf_asLogical(last_node) == TRUE;
  uint64_t h64[8];
  uint32_t h32[8];
  uint8_t rest[128] = {0};
  for (int i = 0; i < 8; ++i) {
    h64[i] = wide ? blake2b_start[i] ^ read_bytes(setup + 8 * i, 8) : 0;
    h32[i] = wide ? 0 : blake2s_start[i] ^ (uint32_t) read_bytes(setup + 4 * i, 4);
  }
  for (; n - at > block; at += block) {
    if (wide) blake2b_block(h64, bytes + at, (uint64_t) (at + block), 0, 0);
    else blake2s_block(h32, bytes + at, (uint64_t) (at + block), 0, 0);
  }
  if (n > at) memcpy(rest, bytes + at, (size_t) (n - at));
  if (wide) blake2b_block(h64, rest, (uint64_t) n, 1, node);
  else blake2s_block(h32, rest, (uint64_t) n, 1, node);
  int size = setup[0];
  SEXP out = PROTECT(Rf_allocVector(RAWSXP, size));
  for (int i = 0; i < size; ++i) {
    RAW(out)[i] = wide ? (uint8_t) (h64[i / 8] >> (8 * (i % 8))) : (uint8_t) (h32[i / 4] >> (8 * (i % 4)));
  }
  UNPROTECT(1);
  return out;
}
