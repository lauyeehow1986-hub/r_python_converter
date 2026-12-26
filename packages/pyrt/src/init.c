#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <stdlib.h>

extern SEXP ffi_mt_new(void);
extern SEXP ffi_mt_seed_words(SEXP, SEXP);
extern SEXP ffi_mt_seed_bytes(SEXP, SEXP);
extern SEXP ffi_mt_random(SEXP, SEXP);
extern SEXP ffi_mt_uint32(SEXP);
extern SEXP ffi_mt_getrandbits_words(SEXP, SEXP);
extern SEXP ffi_mt_randbelow(SEXP, SEXP);
extern SEXP ffi_mt_shuffle_perm(SEXP, SEXP);
extern SEXP ffi_mt_gauss(SEXP, SEXP, SEXP);
extern SEXP ffi_mt_getstate(SEXP);
extern SEXP ffi_mt_setstate(SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_mt_seed_uint32(SEXP, SEXP);
extern SEXP ffi_mt_np_randn(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_mt_np_randint(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_pcg64_new(void);
extern SEXP ffi_pcg64_seed(SEXP, SEXP);
extern SEXP ffi_pcg64_random(SEXP, SEXP);
extern SEXP ffi_pcg64_integers(SEXP, SEXP, SEXP, SEXP);

extern SEXP ffi_text_to_double(SEXP);
extern SEXP ffi_scalar_op(SEXP, SEXP, SEXP);
extern SEXP ffi_sumprod(SEXP, SEXP);
extern SEXP ffi_math(SEXP, SEXP);
extern SEXP ffi_math_norm(SEXP);
extern SEXP ffi_scalar_neg(SEXP);
extern SEXP ffi_call_kind(SEXP);
extern SEXP ffi_find_in_mro(SEXP, SEXP);
extern SEXP ffi_text_part(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_has_held(SEXP);
extern SEXP ffi_text_is_plain(SEXP);
extern SEXP ffi_scalar_hash_key(SEXP);
extern SEXP ffi_index_sync(SEXP, SEXP);
extern SEXP ffi_index_find(SEXP, SEXP, SEXP);
extern SEXP ffi_hash(SEXP, SEXP);
extern SEXP ffi_hash_text(SEXP);
extern SEXP ffi_set_add(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_set_discard(SEXP, SEXP);
extern SEXP ffi_set_pop(SEXP);
extern SEXP ffi_set_reserve(SEXP, SEXP);
extern SEXP ffi_set_compact(SEXP);
extern SEXP ffi_set_copy(SEXP, SEXP);
extern SEXP ffi_set_order(SEXP);
extern SEXP ffi_digest(SEXP, SEXP);
extern SEXP ffi_sha3(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_blake2(SEXP, SEXP, SEXP);
extern SEXP ffi_weakref_new(SEXP, SEXP);
extern SEXP ffi_weakref_key(SEXP);
extern SEXP ffi_zlib_open(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_zlib_run(SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_zlib_copy(SEXP);
extern SEXP ffi_checksum(SEXP, SEXP, SEXP);
extern SEXP ffi_sock_open(SEXP, SEXP, SEXP);
extern SEXP ffi_sock_connect(SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_sock_bind(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_sock_listen(SEXP, SEXP);
extern SEXP ffi_sock_accept(SEXP, SEXP);
extern SEXP ffi_sock_send(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_sock_recv(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_sock_close(SEXP);
extern SEXP ffi_sock_dup(SEXP);
extern SEXP ffi_sock_shutdown(SEXP, SEXP);
extern SEXP ffi_sock_option(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_sock_name(SEXP, SEXP);
extern SEXP ffi_sock_poll(SEXP, SEXP, SEXP);
extern SEXP ffi_sock_resolve(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_sock_message(SEXP, SEXP);
extern SEXP ffi_sock_hostname(void);
extern SEXP ffi_sock_names(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_sock_pton(SEXP, SEXP);
extern SEXP ffi_sock_ntop(SEXP, SEXP);
extern SEXP ffi_sock_constants(void);
extern SEXP ffi_errno_constants(void);
extern SEXP ffi_tls_version(void);
extern SEXP ffi_tls_context(void);
extern SEXP ffi_tls_option(SEXP, SEXP, SEXP);
extern SEXP ffi_tls_ciphers(SEXP, SEXP);
extern SEXP ffi_tls_alpn(SEXP, SEXP);
extern SEXP ffi_tls_own_cert(SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_tls_trust_file(SEXP, SEXP, SEXP);
extern SEXP ffi_tls_trust_data(SEXP, SEXP, SEXP);
extern SEXP ffi_tls_trusted(SEXP);
extern SEXP ffi_tls_connection(SEXP, SEXP, SEXP, SEXP, SEXP);
extern SEXP ffi_tls_step(SEXP, SEXP, SEXP);
extern SEXP ffi_tls_outgoing(SEXP);
extern SEXP ffi_tls_incoming(SEXP, SEXP);
extern SEXP ffi_tls_state(SEXP);
extern SEXP ffi_tls_peer(SEXP, SEXP);
extern SEXP ffi_tls_decode(SEXP);
extern SEXP ffi_tls_object(SEXP, SEXP);
extern SEXP ffi_tls_default_paths(void);
extern SEXP ffi_tls_random(SEXP);
extern SEXP ffi_tls_system_store(SEXP);
extern SEXP ffi_stat(SEXP, SEXP);
extern SEXP ffi_random(SEXP);
extern SEXP ffi_pipe_open(void);
extern SEXP ffi_pipe_read(SEXP, SEXP);
extern SEXP ffi_pipe_write(SEXP, SEXP, SEXP);
extern SEXP ffi_pipe_close(SEXP);
extern SEXP ffi_program_start(SEXP);
extern SEXP ffi_program_poll(SEXP, SEXP);
extern SEXP ffi_program_signal(SEXP, SEXP);
extern SEXP ffi_program_positions(SEXP);
extern SEXP ffi_pause(SEXP);

static const R_CallMethodDef CallEntries[] = {
    {"ffi_mt_new", (DL_FUNC) &ffi_mt_new, 0},
    {"ffi_mt_seed_words", (DL_FUNC) &ffi_mt_seed_words, 2},
    {"ffi_mt_seed_bytes", (DL_FUNC) &ffi_mt_seed_bytes, 2},
    {"ffi_mt_random", (DL_FUNC) &ffi_mt_random, 2},
    {"ffi_mt_uint32", (DL_FUNC) &ffi_mt_uint32, 1},
    {"ffi_mt_getrandbits_words", (DL_FUNC) &ffi_mt_getrandbits_words, 2},
    {"ffi_mt_randbelow", (DL_FUNC) &ffi_mt_randbelow, 2},
    {"ffi_mt_shuffle_perm", (DL_FUNC) &ffi_mt_shuffle_perm, 2},
    {"ffi_mt_gauss", (DL_FUNC) &ffi_mt_gauss, 3},
    {"ffi_mt_getstate", (DL_FUNC) &ffi_mt_getstate, 1},
    {"ffi_mt_setstate", (DL_FUNC) &ffi_mt_setstate, 5},
    {"ffi_mt_seed_uint32", (DL_FUNC) &ffi_mt_seed_uint32, 2},
    {"ffi_mt_np_randn", (DL_FUNC) &ffi_mt_np_randn, 4},
    {"ffi_mt_np_randint", (DL_FUNC) &ffi_mt_np_randint, 4},
    {"ffi_pcg64_new", (DL_FUNC) &ffi_pcg64_new, 0},
    {"ffi_pcg64_seed", (DL_FUNC) &ffi_pcg64_seed, 2},
    {"ffi_pcg64_random", (DL_FUNC) &ffi_pcg64_random, 2},
    {"ffi_pcg64_integers", (DL_FUNC) &ffi_pcg64_integers, 4},
    {"ffi_text_to_double", (DL_FUNC) &ffi_text_to_double, 1},
    {"ffi_scalar_op", (DL_FUNC) &ffi_scalar_op, 3},
    {"ffi_sumprod", (DL_FUNC) &ffi_sumprod, 2},
    {"ffi_math", (DL_FUNC) &ffi_math, 2},
    {"ffi_math_norm", (DL_FUNC) &ffi_math_norm, 1},
    {"ffi_scalar_neg", (DL_FUNC) &ffi_scalar_neg, 1},
    {"ffi_call_kind", (DL_FUNC) &ffi_call_kind, 1},
    {"ffi_find_in_mro", (DL_FUNC) &ffi_find_in_mro, 2},
    {"ffi_text_part", (DL_FUNC) &ffi_text_part, 4},
    {"ffi_has_held", (DL_FUNC) &ffi_has_held, 1},
    {"ffi_text_is_plain", (DL_FUNC) &ffi_text_is_plain, 1},
    {"ffi_scalar_hash_key", (DL_FUNC) &ffi_scalar_hash_key, 1},
    {"ffi_index_sync", (DL_FUNC) &ffi_index_sync, 2},
    {"ffi_index_find", (DL_FUNC) &ffi_index_find, 3},
    {"ffi_hash", (DL_FUNC) &ffi_hash, 2},
    {"ffi_hash_text", (DL_FUNC) &ffi_hash_text, 1},
    {"ffi_set_add", (DL_FUNC) &ffi_set_add, 4},
    {"ffi_set_discard", (DL_FUNC) &ffi_set_discard, 2},
    {"ffi_set_pop", (DL_FUNC) &ffi_set_pop, 1},
    {"ffi_set_reserve", (DL_FUNC) &ffi_set_reserve, 2},
    {"ffi_set_compact", (DL_FUNC) &ffi_set_compact, 1},
    {"ffi_set_copy", (DL_FUNC) &ffi_set_copy, 2},
    {"ffi_set_order", (DL_FUNC) &ffi_set_order, 1},
    {"ffi_digest", (DL_FUNC) &ffi_digest, 2},
    {"ffi_sha3", (DL_FUNC) &ffi_sha3, 4},
    {"ffi_blake2", (DL_FUNC) &ffi_blake2, 3},
    {"ffi_weakref_new", (DL_FUNC) &ffi_weakref_new, 2},
    {"ffi_weakref_key", (DL_FUNC) &ffi_weakref_key, 1},
    {"ffi_zlib_open", (DL_FUNC) &ffi_zlib_open, 6},
    {"ffi_zlib_run", (DL_FUNC) &ffi_zlib_run, 5},
    {"ffi_zlib_copy", (DL_FUNC) &ffi_zlib_copy, 1},
    {"ffi_checksum", (DL_FUNC) &ffi_checksum, 3},
    {"ffi_sock_open", (DL_FUNC) &ffi_sock_open, 3},
    {"ffi_sock_connect", (DL_FUNC) &ffi_sock_connect, 5},
    {"ffi_sock_bind", (DL_FUNC) &ffi_sock_bind, 4},
    {"ffi_sock_listen", (DL_FUNC) &ffi_sock_listen, 2},
    {"ffi_sock_accept", (DL_FUNC) &ffi_sock_accept, 2},
    {"ffi_sock_send", (DL_FUNC) &ffi_sock_send, 4},
    {"ffi_sock_recv", (DL_FUNC) &ffi_sock_recv, 4},
    {"ffi_sock_close", (DL_FUNC) &ffi_sock_close, 1},
    {"ffi_sock_dup", (DL_FUNC) &ffi_sock_dup, 1},
    {"ffi_sock_shutdown", (DL_FUNC) &ffi_sock_shutdown, 2},
    {"ffi_sock_option", (DL_FUNC) &ffi_sock_option, 4},
    {"ffi_sock_name", (DL_FUNC) &ffi_sock_name, 2},
    {"ffi_sock_poll", (DL_FUNC) &ffi_sock_poll, 3},
    {"ffi_sock_resolve", (DL_FUNC) &ffi_sock_resolve, 6},
    {"ffi_sock_message", (DL_FUNC) &ffi_sock_message, 2},
    {"ffi_sock_hostname", (DL_FUNC) &ffi_sock_hostname, 0},
    {"ffi_sock_names", (DL_FUNC) &ffi_sock_names, 4},
    {"ffi_sock_pton", (DL_FUNC) &ffi_sock_pton, 2},
    {"ffi_sock_ntop", (DL_FUNC) &ffi_sock_ntop, 2},
    {"ffi_sock_constants", (DL_FUNC) &ffi_sock_constants, 0},
    {"ffi_errno_constants", (DL_FUNC) &ffi_errno_constants, 0},
    {"ffi_tls_version", (DL_FUNC) &ffi_tls_version, 0},
    {"ffi_tls_context", (DL_FUNC) &ffi_tls_context, 0},
    {"ffi_tls_option", (DL_FUNC) &ffi_tls_option, 3},
    {"ffi_tls_ciphers", (DL_FUNC) &ffi_tls_ciphers, 2},
    {"ffi_tls_alpn", (DL_FUNC) &ffi_tls_alpn, 2},
    {"ffi_tls_own_cert", (DL_FUNC) &ffi_tls_own_cert, 4},
    {"ffi_tls_trust_file", (DL_FUNC) &ffi_tls_trust_file, 3},
    {"ffi_tls_trust_data", (DL_FUNC) &ffi_tls_trust_data, 3},
    {"ffi_tls_trusted", (DL_FUNC) &ffi_tls_trusted, 1},
    {"ffi_tls_connection", (DL_FUNC) &ffi_tls_connection, 5},
    {"ffi_tls_step", (DL_FUNC) &ffi_tls_step, 3},
    {"ffi_tls_outgoing", (DL_FUNC) &ffi_tls_outgoing, 1},
    {"ffi_tls_incoming", (DL_FUNC) &ffi_tls_incoming, 2},
    {"ffi_tls_state", (DL_FUNC) &ffi_tls_state, 1},
    {"ffi_tls_peer", (DL_FUNC) &ffi_tls_peer, 2},
    {"ffi_tls_decode", (DL_FUNC) &ffi_tls_decode, 1},
    {"ffi_tls_object", (DL_FUNC) &ffi_tls_object, 2},
    {"ffi_tls_default_paths", (DL_FUNC) &ffi_tls_default_paths, 0},
    {"ffi_tls_random", (DL_FUNC) &ffi_tls_random, 1},
    {"ffi_tls_system_store", (DL_FUNC) &ffi_tls_system_store, 1},
    {"ffi_stat", (DL_FUNC) &ffi_stat, 2},
    {"ffi_random", (DL_FUNC) &ffi_random, 1},
    {"ffi_pipe_open", (DL_FUNC) &ffi_pipe_open, 0},
    {"ffi_pipe_read", (DL_FUNC) &ffi_pipe_read, 2},
    {"ffi_pipe_write", (DL_FUNC) &ffi_pipe_write, 3},
    {"ffi_pipe_close", (DL_FUNC) &ffi_pipe_close, 1},
    {"ffi_program_start", (DL_FUNC) &ffi_program_start, 1},
    {"ffi_program_poll", (DL_FUNC) &ffi_program_poll, 2},
    {"ffi_program_signal", (DL_FUNC) &ffi_program_signal, 2},
    {"ffi_program_positions", (DL_FUNC) &ffi_program_positions, 1},
    {"ffi_pause", (DL_FUNC) &ffi_pause, 1},
    {NULL, NULL, 0}};

void R_init_pyrt(DllInfo* dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
  R_forceSymbols(dll, TRUE);
}
