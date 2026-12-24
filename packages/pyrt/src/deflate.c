/* Compression streams of Python's `zlib`. */
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <R.h>
#include <Rinternals.h>
#include <zlib.h>

typedef struct {
  z_stream stream;
  int inflating;
  int open;
} zlib_state;

static void state_close(zlib_state* st) {
  if (!st->open) return;
  if (st->inflating) {
    inflateEnd(&st->stream);
  } else {
    deflateEnd(&st->stream);
  }
  st->open = 0;
}

static void state_finalize(SEXP ptr) {
  zlib_state* st = (zlib_state*) R_ExternalPtrAddr(ptr);
  if (st == NULL) return;
  state_close(st);
  free(st);
  R_ClearExternalPtr(ptr);
}

static zlib_state* state_of(SEXP ptr) {
  zlib_state* st = (zlib_state*) R_ExternalPtrAddr(ptr);
  if (st == NULL || !st->open) Rf_error("the zlib stream is closed");
  return st;
}

/* Returns the zlib status code when the stream cannot be made. */
SEXP ffi_zlib_open(SEXP inflating, SEXP level, SEXP wbits, SEXP mem_level, SEXP strategy, SEXP dict) {
  SEXP ptr = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, R_NilValue));
  zlib_state* st = (zlib_state*) calloc(1, sizeof(zlib_state));
  if (st == NULL) Rf_error("cannot allocate a zlib stream");
  R_SetExternalPtrAddr(ptr, st);
  R_RegisterCFinalizerEx(ptr, state_finalize, TRUE);
  st->inflating = Rf_asLogical(inflating);
  int status;
  if (st->inflating) {
    status = inflateInit2(&st->stream, Rf_asInteger(wbits));
  } else {
    status = deflateInit2(&st->stream, Rf_asInteger(level), Z_DEFLATED, Rf_asInteger(wbits),
                          Rf_asInteger(mem_level), Rf_asInteger(strategy));
  }
  if (status == Z_OK) {
    st->open = 1;
    /* The other formats of inflate ask for the dictionary when they need it. */
    if (dict != R_NilValue && XLENGTH(dict) > 0 && (!st->inflating || Rf_asInteger(wbits) < 0)) {
      uInt len = (uInt) XLENGTH(dict);
      status = st->inflating ? inflateSetDictionary(&st->stream, RAW(dict), len)
                             : deflateSetDictionary(&st->stream, RAW(dict), len);
    }
  }
  UNPROTECT(1);
  return status == Z_OK ? ptr : Rf_ScalarInteger(status);
}

/* `list(status, output, bytes read, message)`; `limit` 0 means no limit. */
SEXP ffi_zlib_run(SEXP ptr, SEXP input, SEXP flush, SEXP limit, SEXP dict) {
  zlib_state* st = state_of(ptr);
  if (XLENGTH(input) > INT_MAX) Rf_error("too much data for one zlib call");
  int mode = Rf_asInteger(flush);
  size_t most = (size_t) Rf_asReal(limit);
  size_t size = 16384;
  size_t used = 0;
  if (most > 0 && most < size) size = most;
  unsigned char* out = (unsigned char*) malloc(size);
  if (out == NULL) Rf_error("cannot allocate the output of zlib");
  st->stream.next_in = RAW(input);
  st->stream.avail_in = (uInt) XLENGTH(input);
  int status = Z_OK;
  for (;;) {
    st->stream.next_out = out + used;
    st->stream.avail_out = (uInt) (size - used);
    status = st->inflating ? inflate(&st->stream, Z_SYNC_FLUSH) : deflate(&st->stream, mode);
    used = size - st->stream.avail_out;
    if (status == Z_NEED_DICT && dict != R_NilValue) {
      status = inflateSetDictionary(&st->stream, RAW(dict), (uInt) XLENGTH(dict));
      if (status == Z_OK) continue;
    }
    if (status != Z_OK || st->stream.avail_out > 0 || (most > 0 && used >= most)) break;
    size_t next = size * 2;
    if (most > 0 && next > most) next = most;
    if (next > INT_MAX) next = INT_MAX;
    unsigned char* grown = next > size ? (unsigned char*) realloc(out, next) : NULL;
    if (grown == NULL) {
      free(out);
      Rf_error("the output of zlib is too long");
    }
    out = grown;
    size = next;
  }
  char message[128];
  snprintf(message, sizeof(message), "%s", st->stream.msg == NULL ? "" : st->stream.msg);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 4));
  SET_VECTOR_ELT(res, 0, Rf_ScalarInteger(status));
  SEXP bytes = Rf_allocVector(RAWSXP, (R_xlen_t) used);
  SET_VECTOR_ELT(res, 1, bytes);
  if (used > 0) memcpy(RAW(bytes), out, used);
  free(out);
  SET_VECTOR_ELT(res, 2, Rf_ScalarReal((double) XLENGTH(input) - st->stream.avail_in));
  SET_VECTOR_ELT(res, 3, Rf_mkString(message));
  UNPROTECT(1);
  return res;
}

SEXP ffi_zlib_copy(SEXP ptr) {
  zlib_state* st = state_of(ptr);
  SEXP res = PROTECT(R_MakeExternalPtr(NULL, R_NilValue, R_NilValue));
  zlib_state* copy = (zlib_state*) calloc(1, sizeof(zlib_state));
  if (copy == NULL) Rf_error("cannot allocate a zlib stream");
  R_SetExternalPtrAddr(res, copy);
  R_RegisterCFinalizerEx(res, state_finalize, TRUE);
  copy->inflating = st->inflating;
  int status = st->inflating ? inflateCopy(&copy->stream, &st->stream) : deflateCopy(&copy->stream, &st->stream);
  if (status != Z_OK) Rf_error("cannot copy a zlib stream");
  copy->open = 1;
  UNPROTECT(1);
  return res;
}

/* `start` and the result are doubles, as R has no unsigned integers. */
SEXP ffi_checksum(SEXP data, SEXP start, SEXP adler) {
  uLong value = (uLong) Rf_asReal(start);
  const unsigned char* bytes = RAW(data);
  R_xlen_t left = XLENGTH(data);
  while (left > 0) {
    uInt count = left > 1073741824 ? 1073741824U : (uInt) left;
    value = Rf_asLogical(adler) ? adler32(value, bytes, count) : crc32(value, bytes, count);
    bytes += count;
    left -= count;
  }
  return Rf_ScalarReal((double) (value & 0xffffffffUL));
}
