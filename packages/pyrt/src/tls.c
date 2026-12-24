/* TLS for Python's `ssl`, with the OpenSSL library.
 *
 * A connection reads and writes memory: R code moves the bytes between it and
 * the socket. Without OpenSSL, the package builds and `ssl` says what is missing. */
#include <string.h>

#include <R.h>
#include <Rinternals.h>

#ifndef PYRT_OPENSSL

static SEXP no_tls(void) {
  Rf_error("pyrt was built without the OpenSSL library");
  return R_NilValue;
}
SEXP ffi_tls_version(void) { return R_NilValue; }
SEXP ffi_tls_context(void) { return no_tls(); }
SEXP ffi_tls_option(SEXP ctx, SEXP name, SEXP value) { return no_tls(); }
SEXP ffi_tls_ciphers(SEXP ctx, SEXP text) { return no_tls(); }
SEXP ffi_tls_alpn(SEXP ctx, SEXP protocols) { return no_tls(); }
SEXP ffi_tls_own_cert(SEXP ctx, SEXP cert, SEXP key, SEXP password) { return no_tls(); }
SEXP ffi_tls_trust_file(SEXP ctx, SEXP file, SEXP dir) { return no_tls(); }
SEXP ffi_tls_trust_data(SEXP ctx, SEXP data, SEXP pem) { return no_tls(); }
SEXP ffi_tls_trusted(SEXP ctx) { return no_tls(); }
SEXP ffi_tls_connection(SEXP ctx, SEXP server, SEXP host, SEXP is_ip, SEXP check) { return no_tls(); }
SEXP ffi_tls_step(SEXP con, SEXP what, SEXP data) { return no_tls(); }
SEXP ffi_tls_outgoing(SEXP con) { return no_tls(); }
SEXP ffi_tls_incoming(SEXP con, SEXP data) { return no_tls(); }
SEXP ffi_tls_state(SEXP con) { return no_tls(); }
SEXP ffi_tls_peer(SEXP con, SEXP chain) { return no_tls(); }
SEXP ffi_tls_decode(SEXP der) { return no_tls(); }
SEXP ffi_tls_object(SEXP text, SEXP by_name) { return no_tls(); }
SEXP ffi_tls_default_paths(void) { return no_tls(); }
SEXP ffi_tls_random(SEXP n) { return no_tls(); }
SEXP ffi_tls_system_store(SEXP name) { return no_tls(); }

#else

#ifdef _WIN32
#include <winsock2.h>
#include <windows.h>
#include <wincrypt.h>
#undef X509_NAME
#undef X509_EXTENSIONS
#undef PKCS7_SIGNER_INFO
#endif
#include <openssl/bio.h>
#include <openssl/bn.h>
#include <openssl/err.h>
#include <openssl/objects.h>
#include <openssl/pem.h>
#include <openssl/rand.h>
#include <openssl/ssl.h>
#include <openssl/x509v3.h>

typedef struct {
  SSL_CTX* ctx;
  unsigned char* alpn;
  unsigned int alpn_len;
} tls_context;

static SEXP text_or_null(const char* text) { return text == NULL ? R_NilValue : Rf_mkString(text); }

static SEXP raw_of(const void* data, size_t len) {
  SEXP res = Rf_allocVector(RAWSXP, (R_xlen_t) len);
  if (len > 0) memcpy(RAW(res), data, len);
  return res;
}

/* `list(library, reason, reason code)` of the last error, or NULL. */
static SEXP last_error(void) {
  unsigned long code = ERR_peek_last_error();
  ERR_clear_error();
  if (code == 0) return R_NilValue;
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 3));
  const char* library = ERR_lib_error_string(code);
  SET_VECTOR_ELT(res, 0, Rf_mkString(library == NULL ? "" : library));
  const char* reason = ERR_reason_error_string(code);
  SET_VECTOR_ELT(res, 1, Rf_mkString(reason == NULL ? "unknown error" : reason));
  SET_VECTOR_ELT(res, 2, Rf_ScalarInteger(ERR_GET_REASON(code)));
  UNPROTECT(1);
  return res;
}

/* ---- Contexts ---- */

static tls_context* context_of(SEXP ptr) {
  tls_context* res = (tls_context*) R_ExternalPtrAddr(ptr);
  if (res == NULL) Rf_error("the TLS context is gone");
  return res;
}

static void free_context(SEXP ptr) {
  tls_context* context = (tls_context*) R_ExternalPtrAddr(ptr);
  if (context == NULL) return;
  SSL_CTX_free(context->ctx);
  R_Free(context->alpn);
  R_Free(context);
  R_ClearExternalPtr(ptr);
}

static int choose_protocol(SSL* ssl, const unsigned char** out, unsigned char* out_len, const unsigned char* in,
                           unsigned int in_len, void* data) {
  tls_context* context = (tls_context*) data;
  if (context->alpn == NULL) return SSL_TLSEXT_ERR_NOACK;
  int found = SSL_select_next_proto((unsigned char**) out, out_len, context->alpn, context->alpn_len, in, in_len);
  return found == OPENSSL_NPN_NEGOTIATED ? SSL_TLSEXT_ERR_OK : SSL_TLSEXT_ERR_NOACK;
}

SEXP ffi_tls_version(void) {
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 2));
  SET_VECTOR_ELT(res, 0, Rf_mkString(OpenSSL_version(OPENSSL_VERSION)));
  SET_VECTOR_ELT(res, 1, Rf_ScalarReal((double) OpenSSL_version_num()));
  UNPROTECT(1);
  return res;
}

SEXP ffi_tls_context(void) {
  SSL_CTX* ctx = SSL_CTX_new(TLS_method());
  if (ctx == NULL) Rf_error("OpenSSL cannot make a TLS context");
  tls_context* context = R_Calloc(1, tls_context);
  context->ctx = ctx;
  SSL_CTX_set_mode(ctx, SSL_MODE_ENABLE_PARTIAL_WRITE | SSL_MODE_ACCEPT_MOVING_WRITE_BUFFER | SSL_MODE_AUTO_RETRY);
  SSL_CTX_set_session_id_context(ctx, (const unsigned char*) "pyrt", 4);
  SEXP res = PROTECT(R_MakeExternalPtr(context, R_NilValue, R_NilValue));
  R_RegisterCFinalizerEx(res, free_context, TRUE);
  UNPROTECT(1);
  return res;
}

/* Reads a setting, or changes it when `value` is not NULL. Numbers are doubles:
 * options do not fit an R integer. */
SEXP ffi_tls_option(SEXP ptr, SEXP name, SEXP value) {
  SSL_CTX* ctx = context_of(ptr)->ctx;
  const char* what = CHAR(STRING_ELT(name, 0));
  X509_VERIFY_PARAM* param = SSL_CTX_get0_param(ctx);
  int set = value != R_NilValue;
  double number = set ? Rf_asReal(value) : 0;
  if (strcmp(what, "options") == 0) {
    if (set) {
      unsigned long long wanted = (unsigned long long) number;
      unsigned long long now = (unsigned long long) SSL_CTX_get_options(ctx);
      SSL_CTX_clear_options(ctx, now & ~wanted);
      SSL_CTX_set_options(ctx, wanted & ~now);
    }
    return Rf_ScalarReal((double) SSL_CTX_get_options(ctx));
  }
  if (strcmp(what, "verify_mode") == 0) {
    if (set) SSL_CTX_set_verify(ctx, (int) number, NULL);
    return Rf_ScalarReal(SSL_CTX_get_verify_mode(ctx));
  }
  if (strcmp(what, "verify_flags") == 0) {
    if (set) {
      unsigned long wanted = (unsigned long) number;
      unsigned long now = X509_VERIFY_PARAM_get_flags(param);
      X509_VERIFY_PARAM_clear_flags(param, now & ~wanted);
      X509_VERIFY_PARAM_set_flags(param, wanted & ~now);
    }
    return Rf_ScalarReal((double) X509_VERIFY_PARAM_get_flags(param));
  }
  if (strcmp(what, "host_flags") == 0) {
    if (set) X509_VERIFY_PARAM_set_hostflags(param, (unsigned) number);
    return Rf_ScalarReal(X509_VERIFY_PARAM_get_hostflags(param));
  }
  if (strcmp(what, "minimum") == 0) {
    if (set && SSL_CTX_set_min_proto_version(ctx, (int) number) != 1) return last_error();
    return Rf_ScalarReal((double) SSL_CTX_get_min_proto_version(ctx));
  }
  if (strcmp(what, "maximum") == 0) {
    if (set && SSL_CTX_set_max_proto_version(ctx, (int) number) != 1) return last_error();
    return Rf_ScalarReal((double) SSL_CTX_get_max_proto_version(ctx));
  }
  if (strcmp(what, "security_level") == 0) return Rf_ScalarReal(SSL_CTX_get_security_level(ctx));
  if (strcmp(what, "num_tickets") == 0) {
    if (set && SSL_CTX_set_num_tickets(ctx, (size_t) number) != 1) return last_error();
    return Rf_ScalarReal((double) SSL_CTX_get_num_tickets(ctx));
  }
  if (strcmp(what, "post_handshake_auth") == 0) {
    SSL_CTX_set_post_handshake_auth(ctx, number != 0);
    return Rf_ScalarReal(number);
  }
  Rf_error("unknown TLS setting '%s'", what);
}

/* The names of the ciphers. Sets them first when `text` is not NULL; NULL if that fails. */
SEXP ffi_tls_ciphers(SEXP ptr, SEXP text) {
  SSL_CTX* ctx = context_of(ptr)->ctx;
  if (text != R_NilValue && SSL_CTX_set_cipher_list(ctx, CHAR(STRING_ELT(text, 0))) != 1) {
    ERR_clear_error();
    return R_NilValue;
  }
  STACK_OF(SSL_CIPHER)* all = SSL_CTX_get_ciphers(ctx);
  int n = sk_SSL_CIPHER_num(all);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, n));
  for (int i = 0; i < n; ++i) {
    const SSL_CIPHER* cipher = sk_SSL_CIPHER_value(all, i);
    char described[512] = "";
    int alg_bits = 0;
    int bits = SSL_CIPHER_get_bits(cipher, &alg_bits);
    SEXP one = Rf_allocVector(VECSXP, 6);
    SET_VECTOR_ELT(res, i, one);
    SET_VECTOR_ELT(one, 0, Rf_ScalarReal((double) SSL_CIPHER_get_id(cipher)));
    SET_VECTOR_ELT(one, 1, Rf_mkString(SSL_CIPHER_get_name(cipher)));
    SET_VECTOR_ELT(one, 2, Rf_mkString(SSL_CIPHER_get_version(cipher)));
    SET_VECTOR_ELT(one, 3, Rf_mkString(SSL_CIPHER_description(cipher, described, sizeof(described))));
    SET_VECTOR_ELT(one, 4, Rf_ScalarInteger(bits));
    SET_VECTOR_ELT(one, 5, Rf_ScalarInteger(alg_bits));
  }
  UNPROTECT(1);
  return res;
}

SEXP ffi_tls_alpn(SEXP ptr, SEXP protocols) {
  tls_context* context = context_of(ptr);
  R_Free(context->alpn);
  context->alpn_len = (unsigned int) Rf_length(protocols);
  context->alpn = R_Calloc(context->alpn_len + 1, unsigned char);
  memcpy(context->alpn, RAW(protocols), context->alpn_len);
  SSL_CTX_set_alpn_protos(context->ctx, context->alpn, context->alpn_len);
  SSL_CTX_set_alpn_select_cb(context->ctx, choose_protocol, context);
  return R_NilValue;
}

static int give_password(char* buf, int size, int writing, void* data) {
  SEXP password = (SEXP) data;
  if (password == NULL) return -1;
  int len = Rf_length(password);
  if (len > size) return -1;
  memcpy(buf, RAW(password), (size_t) len);
  return len;
}

/* NULL, or the error. */
SEXP ffi_tls_own_cert(SEXP ptr, SEXP cert, SEXP key, SEXP password) {
  SSL_CTX* ctx = context_of(ptr)->ctx;
  ERR_clear_error();
  /* OpenSSL would ask on the terminal without this function. */
  SSL_CTX_set_default_passwd_cb(ctx, give_password);
  SSL_CTX_set_default_passwd_cb_userdata(ctx, password == R_NilValue ? NULL : (void*) password);
  int ok = SSL_CTX_use_certificate_chain_file(ctx, CHAR(STRING_ELT(cert, 0))) == 1 &&
           SSL_CTX_use_PrivateKey_file(ctx, CHAR(STRING_ELT(key, 0)), SSL_FILETYPE_PEM) == 1 &&
           SSL_CTX_check_private_key(ctx) == 1;
  SSL_CTX_set_default_passwd_cb_userdata(ctx, NULL);
  return ok ? R_NilValue : last_error();
}

SEXP ffi_tls_trust_file(SEXP ptr, SEXP file, SEXP dir) {
  ERR_clear_error();
  int ok = SSL_CTX_load_verify_locations(context_of(ptr)->ctx, file == R_NilValue ? NULL : CHAR(STRING_ELT(file, 0)),
                                         dir == R_NilValue ? NULL : CHAR(STRING_ELT(dir, 0)));
  return ok == 1 ? R_NilValue : last_error();
}

/* The number of certificates in `data`, or the error. */
SEXP ffi_tls_trust_data(SEXP ptr, SEXP data, SEXP pem) {
  X509_STORE* store = SSL_CTX_get_cert_store(context_of(ptr)->ctx);
  int is_pem = Rf_asLogical(pem);
  int count = 0;
  ERR_clear_error();
  BIO* bio = BIO_new_mem_buf(RAW(data), Rf_length(data));
  if (bio == NULL) Rf_error("OpenSSL is out of memory");
  for (;;) {
    X509* cert = is_pem ? PEM_read_bio_X509(bio, NULL, give_password, NULL) : d2i_X509_bio(bio, NULL);
    if (cert == NULL) break;
    int ok = X509_STORE_add_cert(store, cert);
    X509_free(cert);
    if (!ok) break;
    ++count;
  }
  unsigned long code = ERR_peek_last_error();
  int at_end = is_pem ? ERR_GET_LIB(code) == ERR_LIB_PEM && ERR_GET_REASON(code) == PEM_R_NO_START_LINE
                      : BIO_eof(bio) != 0;
  BIO_free(bio);
  if (count > 0 && at_end) {
    ERR_clear_error();
    return Rf_ScalarInteger(count);
  }
  if (count == 0 && (at_end || code == 0)) {
    ERR_clear_error();
    return Rf_ScalarInteger(0);
  }
  return last_error();
}

static SEXP der_of(X509* cert) {
  unsigned char* der = NULL;
  int len = i2d_X509(cert, &der);
  if (len < 0) Rf_error("OpenSSL cannot write a certificate");
  SEXP res = raw_of(der, (size_t) len);
  OPENSSL_free(der);
  return res;
}

/* A copy of what the store holds, or the store's own list before OpenSSL 3.3. */
static STACK_OF(X509_OBJECT)* objects_of(X509_STORE* store) {
#if OPENSSL_VERSION_NUMBER >= 0x30300000L
  return X509_STORE_get1_objects(store);
#else
  return X509_STORE_get0_objects(store);
#endif
}

static void release_objects(STACK_OF(X509_OBJECT)* all) {
#if OPENSSL_VERSION_NUMBER >= 0x30300000L
  sk_X509_OBJECT_pop_free(all, X509_OBJECT_free);
#else
  (void) all;
#endif
}

/* `list(certificates that may sign, other certificates, revocation lists)` */
SEXP ffi_tls_trusted(SEXP ptr) {
  X509_STORE* store = SSL_CTX_get_cert_store(context_of(ptr)->ctx);
  STACK_OF(X509_OBJECT)* all = objects_of(store);
  if (all == NULL) Rf_error("OpenSSL cannot list the trusted certificates");
  int n = sk_X509_OBJECT_num(all);
  int others = 0, lists = 0, count = 0;
  SEXP found = PROTECT(Rf_allocVector(VECSXP, n));
  for (int i = 0; i < n; ++i) {
    X509_OBJECT* one = sk_X509_OBJECT_value(all, i);
    X509* cert = X509_OBJECT_get0_X509(one);
    if (cert == NULL) {
      ++lists;
    } else if (X509_check_ca(cert)) {
      SET_VECTOR_ELT(found, count++, der_of(cert));
    } else {
      ++others;
    }
  }
  release_objects(all);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 3));
  SET_VECTOR_ELT(res, 0, Rf_lengthgets(found, count));
  SET_VECTOR_ELT(res, 1, Rf_ScalarInteger(others));
  SET_VECTOR_ELT(res, 2, Rf_ScalarInteger(lists));
  UNPROTECT(2);
  return res;
}

/* ---- Connections ---- */

static SSL* connection_of(SEXP ptr) {
  SSL* res = (SSL*) R_ExternalPtrAddr(ptr);
  if (res == NULL) Rf_error("the TLS connection is gone");
  return res;
}

static void free_connection(SEXP ptr) {
  SSL* ssl = (SSL*) R_ExternalPtrAddr(ptr);
  if (ssl == NULL) return;
  SSL_free(ssl);
  R_ClearExternalPtr(ptr);
}

/* The server name goes to the server. The certificate has to be for it when `check` is TRUE. */
SEXP ffi_tls_connection(SEXP context, SEXP server, SEXP host, SEXP is_ip, SEXP check) {
  SSL* ssl = SSL_new(context_of(context)->ctx);
  BIO* in = BIO_new(BIO_s_mem());
  BIO* out = BIO_new(BIO_s_mem());
  if (ssl == NULL || in == NULL || out == NULL) Rf_error("OpenSSL is out of memory");
  BIO_set_mem_eof_return(in, -1);
  BIO_set_mem_eof_return(out, -1);
  SSL_set_bio(ssl, in, out);
  SEXP res = PROTECT(R_MakeExternalPtr(ssl, R_NilValue, context));
  R_RegisterCFinalizerEx(res, free_connection, TRUE);
  if (host != R_NilValue) {
    const char* name = CHAR(STRING_ELT(host, 0));
    X509_VERIFY_PARAM* param = SSL_get0_param(ssl);
    int ip = Rf_asLogical(is_ip);
    int ok = ip || SSL_set_tlsext_host_name(ssl, name);
    if (ok && Rf_asLogical(check)) {
      ok = ip ? X509_VERIFY_PARAM_set1_ip_asc(param, name) : X509_VERIFY_PARAM_set1_host(param, name, 0);
    }
    if (!ok) Rf_error("OpenSSL refuses the server name");
  }
  if (Rf_asLogical(server)) SSL_set_accept_state(ssl);
  else SSL_set_connect_state(ssl);
  UNPROTECT(1);
  return res;
}

/* One step: "handshake", "read" (`data` is the size), "write" or "shutdown".
 * `list(status, value)`: status 0 for success, else a code of SSL_get_error(). */
SEXP ffi_tls_step(SEXP con, SEXP what, SEXP data) {
  SSL* ssl = connection_of(con);
  const char* step = CHAR(STRING_ELT(what, 0));
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 4));
  int got = 0;
  ERR_clear_error();
  if (strcmp(step, "handshake") == 0) {
    got = SSL_do_handshake(ssl);
  } else if (strcmp(step, "read") == 0) {
    int size = Rf_asInteger(data);
    SEXP buf = PROTECT(Rf_allocVector(RAWSXP, size));
    got = SSL_read(ssl, RAW(buf), size);
    if (got > 0) SET_VECTOR_ELT(res, 1, got == size ? buf : Rf_lengthgets(buf, got));
    UNPROTECT(1);
  } else if (strcmp(step, "write") == 0) {
    int size = Rf_length(data) > 1048576 ? 1048576 : Rf_length(data);
    got = SSL_write(ssl, RAW(data), size);
    if (got > 0) SET_VECTOR_ELT(res, 1, Rf_ScalarInteger(got));
  } else {
    got = SSL_shutdown(ssl);
    /* 0: our half is closed, and the answer of the peer is still to come. */
    if (got == 0) {
      SET_VECTOR_ELT(res, 0, Rf_ScalarInteger(SSL_ERROR_WANT_READ));
      UNPROTECT(1);
      return res;
    }
  }
  int status = got > 0 ? 0 : SSL_get_error(ssl, got);
  SET_VECTOR_ELT(res, 0, Rf_ScalarInteger(status));
  if (status == SSL_ERROR_SSL || status == SSL_ERROR_SYSCALL) {
    SET_VECTOR_ELT(res, 2, last_error());
    long verified = SSL_get_verify_result(ssl);
    SEXP verify = Rf_allocVector(VECSXP, 2);
    SET_VECTOR_ELT(res, 3, verify);
    SET_VECTOR_ELT(verify, 0, Rf_ScalarInteger((int) verified));
    SET_VECTOR_ELT(verify, 1, Rf_mkString(X509_verify_cert_error_string(verified)));
  }
  UNPROTECT(1);
  return res;
}

/* Bytes that the peer should get. */
SEXP ffi_tls_outgoing(SEXP con) {
  BIO* out = SSL_get_wbio(connection_of(con));
  size_t len = BIO_ctrl_pending(out);
  SEXP res = PROTECT(Rf_allocVector(RAWSXP, (R_xlen_t) len));
  if (len > 0) BIO_read(out, RAW(res), (int) len);
  UNPROTECT(1);
  return res;
}

/* Bytes from the peer; NULL when it closed the connection. */
SEXP ffi_tls_incoming(SEXP con, SEXP data) {
  BIO* in = SSL_get_rbio(connection_of(con));
  if (data == R_NilValue) BIO_set_mem_eof_return(in, 0);
  else if (Rf_length(data) > 0) BIO_write(in, RAW(data), Rf_length(data));
  return R_NilValue;
}

/* `list(version, cipher, its version, bits, protocol, decrypted bytes, is the handshake over, was it closed)` */
SEXP ffi_tls_state(SEXP con) {
  SSL* ssl = connection_of(con);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 8));
  int over = SSL_is_init_finished(ssl);
  const SSL_CIPHER* cipher = SSL_get_current_cipher(ssl);
  if (over) SET_VECTOR_ELT(res, 0, Rf_mkString(SSL_get_version(ssl)));
  if (cipher != NULL) {
    SET_VECTOR_ELT(res, 1, text_or_null(SSL_CIPHER_get_name(cipher)));
    SET_VECTOR_ELT(res, 2, text_or_null(SSL_CIPHER_get_version(cipher)));
    SET_VECTOR_ELT(res, 3, Rf_ScalarInteger(SSL_CIPHER_get_bits(cipher, NULL)));
  }
  const unsigned char* protocol = NULL;
  unsigned int len = 0;
  SSL_get0_alpn_selected(ssl, &protocol, &len);
  if (protocol != NULL) SET_VECTOR_ELT(res, 4, Rf_ScalarString(Rf_mkCharLen((const char*) protocol, (int) len)));
  SET_VECTOR_ELT(res, 5, Rf_ScalarInteger(SSL_pending(ssl)));
  SET_VECTOR_ELT(res, 6, Rf_ScalarLogical(over));
  SET_VECTOR_ELT(res, 7, Rf_ScalarLogical((SSL_get_shutdown(ssl) & SSL_RECEIVED_SHUTDOWN) != 0));
  UNPROTECT(1);
  return res;
}

/* The certificate of the peer, or the ones it sent; NULL if there is none. */
SEXP ffi_tls_peer(SEXP con, SEXP chain) {
  SSL* ssl = connection_of(con);
  if (Rf_asInteger(chain) == 0) {
    X509* cert = SSL_get_peer_certificate(ssl);
    if (cert == NULL) return R_NilValue;
    SEXP res = PROTECT(der_of(cert));
    X509_free(cert);
    UNPROTECT(1);
    return res;
  }
  STACK_OF(X509)* all = Rf_asInteger(chain) == 2 ? SSL_get0_verified_chain(ssl) : SSL_get_peer_cert_chain(ssl);
  if (all == NULL) return R_NilValue;
  int n = sk_X509_num(all);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, n));
  for (int i = 0; i < n; ++i) SET_VECTOR_ELT(res, i, der_of(sk_X509_value(all, i)));
  UNPROTECT(1);
  return res;
}

/* ---- What a certificate says ---- */

static SEXP utf8_text(const char* text, int len) { return Rf_ScalarString(Rf_mkCharLenCE(text, len, CE_UTF8)); }

static int text_length(const ASN1_STRING* text) {
#if OPENSSL_VERSION_NUMBER >= 0x40100000L
  return (int) ASN1_STRING_get_length(text);
#else
  return ASN1_STRING_length(text);
#endif
}

static SEXP pair_of(SEXP first, SEXP second) {
  PROTECT(first);
  PROTECT(second);
  SEXP res = Rf_allocVector(VECSXP, 2);
  SET_VECTOR_ELT(res, 0, first);
  SET_VECTOR_ELT(res, 1, second);
  UNPROTECT(2);
  return res;
}

static SEXP object_text(const ASN1_OBJECT* object) {
  char text[256] = "";
  int len = OBJ_obj2txt(text, sizeof(text), object, 0);
  if (len >= (int) sizeof(text)) len = (int) sizeof(text) - 1;
  return utf8_text(text, len < 0 ? 0 : len);
}

/* A list of parts, each a list of `list(name, value)`. */
static SEXP name_parts(const X509_NAME* name) {
  int n = X509_NAME_entry_count(name);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, n));
  SEXP sets = PROTECT(Rf_allocVector(INTSXP, n));
  for (int i = 0; i < n; ++i) {
    const X509_NAME_ENTRY* entry = X509_NAME_get_entry(name, i);
    unsigned char* text = NULL;
    int len = ASN1_STRING_to_UTF8(&text, X509_NAME_ENTRY_get_data(entry));
    SEXP value = PROTECT(len < 0 ? Rf_mkString("") : utf8_text((char*) text, len));
    if (len >= 0) OPENSSL_free(text);
    SET_VECTOR_ELT(res, i, pair_of(object_text(X509_NAME_ENTRY_get_object(entry)), value));
    UNPROTECT(1);
    INTEGER(sets)[i] = X509_NAME_ENTRY_set(entry);
  }
  SEXP both = pair_of(res, sets);
  UNPROTECT(2);
  return both;
}

static SEXP time_text(const ASN1_TIME* time) {
  BIO* bio = BIO_new(BIO_s_mem());
  char* text = NULL;
  ASN1_TIME_print(bio, time);
  int len = (int) BIO_get_mem_data(bio, &text);
  SEXP res = utf8_text(text, len);
  BIO_free(bio);
  return res;
}

static SEXP other_name(const GENERAL_NAME* name) {
  if (name->type == GEN_DNS || name->type == GEN_EMAIL || name->type == GEN_URI) {
    const ASN1_STRING* text = name->type == GEN_DNS ? name->d.dNSName : name->type == GEN_EMAIL ? name->d.rfc822Name
                                                                                             : name->d.uniformResourceIdentifier;
    const char* label = name->type == GEN_DNS ? "DNS" : name->type == GEN_EMAIL ? "email" : "URI";
    return pair_of(Rf_mkString(label), utf8_text((const char*) ASN1_STRING_get0_data(text), text_length(text)));
  }
  if (name->type == GEN_IPADD) {
    const unsigned char* p = ASN1_STRING_get0_data(name->d.iPAddress);
    int len = text_length(name->d.iPAddress);
    char text[64] = "<invalid>";
    if (len == 4) {
      snprintf(text, sizeof(text), "%d.%d.%d.%d", p[0], p[1], p[2], p[3]);
    } else if (len == 16) {
      size_t at = 0;
      for (int i = 0; i < 8; ++i) {
        at += (size_t) snprintf(text + at, sizeof(text) - at, i == 0 ? "%X" : ":%X", p[2 * i] << 8 | p[2 * i + 1]);
      }
    }
    return pair_of(Rf_mkString("IP Address"), Rf_mkString(text));
  }
  if (name->type == GEN_RID) return pair_of(Rf_mkString("Registered ID"), object_text(name->d.registeredID));
  if (name->type == GEN_DIRNAME) return pair_of(Rf_mkString("DirName"), name_parts(name->d.directoryName));
  return pair_of(Rf_mkString("othername"), Rf_mkString("<unsupported>"));
}

static SEXP other_names(X509* cert) {
  GENERAL_NAMES* all = X509_get_ext_d2i(cert, NID_subject_alt_name, NULL, NULL);
  if (all == NULL) return R_NilValue;
  int n = sk_GENERAL_NAME_num(all);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, n));
  for (int i = 0; i < n; ++i) SET_VECTOR_ELT(res, i, other_name(sk_GENERAL_NAME_value(all, i)));
  GENERAL_NAMES_free(all);
  UNPROTECT(1);
  return res;
}

static SEXP uri_of(const GENERAL_NAME* name) {
  if (name->type != GEN_URI) return R_NilValue;
  const ASN1_STRING* text = name->d.uniformResourceIdentifier;
  return utf8_text((const char*) ASN1_STRING_get0_data(text), text_length(text));
}

static SEXP access_uris(X509* cert, int nid) {
  AUTHORITY_INFO_ACCESS* all = X509_get_ext_d2i(cert, NID_info_access, NULL, NULL);
  if (all == NULL) return R_NilValue;
  int n = sk_ACCESS_DESCRIPTION_num(all);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, n));
  for (int i = 0; i < n; ++i) {
    ACCESS_DESCRIPTION* one = sk_ACCESS_DESCRIPTION_value(all, i);
    if (OBJ_obj2nid(one->method) == nid) SET_VECTOR_ELT(res, i, uri_of(one->location));
  }
  AUTHORITY_INFO_ACCESS_free(all);
  UNPROTECT(1);
  return res;
}

static SEXP revocation_uris(X509* cert) {
  CRL_DIST_POINTS* all = X509_get_ext_d2i(cert, NID_crl_distribution_points, NULL, NULL);
  if (all == NULL) return R_NilValue;
  int n = sk_DIST_POINT_num(all);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, n));
  for (int i = 0; i < n; ++i) {
    DIST_POINT* one = sk_DIST_POINT_value(all, i);
    if (one->distpoint == NULL || one->distpoint->type != 0) continue;
    GENERAL_NAMES* names = one->distpoint->name.fullname;
    int m = sk_GENERAL_NAME_num(names);
    SEXP uris = Rf_allocVector(VECSXP, m);
    SET_VECTOR_ELT(res, i, uris);
    for (int j = 0; j < m; ++j) SET_VECTOR_ELT(uris, j, uri_of(sk_GENERAL_NAME_value(names, j)));
  }
  CRL_DIST_POINTS_free(all);
  UNPROTECT(1);
  return res;
}

SEXP ffi_tls_decode(SEXP der) {
  const unsigned char* data = RAW(der);
  X509* cert = d2i_X509(NULL, &data, Rf_length(der));
  if (cert == NULL) {
    ERR_clear_error();
    return R_NilValue;
  }
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 10));
  SET_VECTOR_ELT(res, 0, name_parts(X509_get_subject_name(cert)));
  SET_VECTOR_ELT(res, 1, name_parts(X509_get_issuer_name(cert)));
  SET_VECTOR_ELT(res, 2, Rf_ScalarInteger((int) X509_get_version(cert) + 1));
  BIGNUM* serial = ASN1_INTEGER_to_BN(X509_get_serialNumber(cert), NULL);
  char* digits = BN_bn2hex(serial);
  SET_VECTOR_ELT(res, 3, Rf_mkString(digits));
  OPENSSL_free(digits);
  BN_free(serial);
  SET_VECTOR_ELT(res, 4, time_text(X509_get0_notBefore(cert)));
  SET_VECTOR_ELT(res, 5, time_text(X509_get0_notAfter(cert)));
  SET_VECTOR_ELT(res, 6, other_names(cert));
  SET_VECTOR_ELT(res, 7, access_uris(cert, NID_ad_OCSP));
  SET_VECTOR_ELT(res, 8, access_uris(cert, NID_ad_ca_issuers));
  SET_VECTOR_ELT(res, 9, revocation_uris(cert));
  X509_free(cert);
  ERR_clear_error();
  UNPROTECT(1);
  return res;
}

/* `list(nid, short name, long name, oid)`, or NULL. */
SEXP ffi_tls_object(SEXP text, SEXP by_name) {
  ASN1_OBJECT* object = TYPEOF(text) == STRSXP ? OBJ_txt2obj(CHAR(STRING_ELT(text, 0)), !Rf_asLogical(by_name))
                                               : OBJ_nid2obj(Rf_asInteger(text));
  ERR_clear_error();
  if (object == NULL) return R_NilValue;
  int nid = OBJ_obj2nid(object);
  char oid[256] = "";
  OBJ_obj2txt(oid, sizeof(oid), object, 1);
  SEXP res = PROTECT(Rf_allocVector(VECSXP, 4));
  SET_VECTOR_ELT(res, 0, Rf_ScalarInteger(nid));
  SET_VECTOR_ELT(res, 1, Rf_mkString(OBJ_nid2sn(nid)));
  SET_VECTOR_ELT(res, 2, Rf_mkString(OBJ_nid2ln(nid)));
  SET_VECTOR_ELT(res, 3, Rf_mkString(oid));
  ASN1_OBJECT_free(object);
  UNPROTECT(1);
  return res;
}

SEXP ffi_tls_default_paths(void) {
  SEXP res = PROTECT(Rf_allocVector(STRSXP, 4));
  SET_STRING_ELT(res, 0, Rf_mkChar(X509_get_default_cert_file_env()));
  SET_STRING_ELT(res, 1, Rf_mkChar(X509_get_default_cert_file()));
  SET_STRING_ELT(res, 2, Rf_mkChar(X509_get_default_cert_dir_env()));
  SET_STRING_ELT(res, 3, Rf_mkChar(X509_get_default_cert_dir()));
  UNPROTECT(1);
  return res;
}

SEXP ffi_tls_random(SEXP n) {
  SEXP res = PROTECT(Rf_allocVector(RAWSXP, Rf_asInteger(n)));
  int ok = RAND_bytes(RAW(res), Rf_length(res)) == 1;
  UNPROTECT(1);
  return ok ? res : last_error();
}

/* The certificates that Windows trusts: a list of `list(certificate, uses)`.
 * `uses` is NULL for all uses. */
SEXP ffi_tls_system_store(SEXP name) {
#ifdef _WIN32
  HCERTSTORE store = CertOpenStore(CERT_STORE_PROV_SYSTEM_A, 0, (HCRYPTPROV_LEGACY) 0,
                                   CERT_STORE_READONLY_FLAG | CERT_SYSTEM_STORE_CURRENT_USER, CHAR(STRING_ELT(name, 0)));
  if (store == NULL) return Rf_ScalarReal(-(double) GetLastError());
  int n = 0;
  PCCERT_CONTEXT at = NULL;
  while ((at = CertEnumCertificatesInStore(store, at)) != NULL) ++n;
  SEXP res = PROTECT(Rf_allocVector(VECSXP, n));
  int i = 0;
  while ((at = CertEnumCertificatesInStore(store, at)) != NULL && i < n) {
    SEXP one = Rf_allocVector(VECSXP, 2);
    SET_VECTOR_ELT(res, i++, one);
    SET_VECTOR_ELT(one, 0, raw_of(at->pbCertEncoded, at->cbCertEncoded));
    DWORD size = 0;
    if (!CertGetEnhancedKeyUsage(at, CERT_FIND_PROP_ONLY_ENHKEY_USAGE_FLAG, NULL, &size)) {
      /* No list of uses means all uses. Any other failure means none. */
      if (GetLastError() != (DWORD) CRYPT_E_NOT_FOUND) SET_VECTOR_ELT(one, 1, Rf_allocVector(STRSXP, 0));
      continue;
    }
    CERT_ENHKEY_USAGE* usage = (CERT_ENHKEY_USAGE*) R_alloc(size, 1);
    if (!CertGetEnhancedKeyUsage(at, CERT_FIND_PROP_ONLY_ENHKEY_USAGE_FLAG, usage, &size)) {
      SET_VECTOR_ELT(one, 1, Rf_allocVector(STRSXP, 0));
      continue;
    }
    SEXP uses = Rf_allocVector(STRSXP, (R_xlen_t) usage->cUsageIdentifier);
    SET_VECTOR_ELT(one, 1, uses);
    for (DWORD j = 0; j < usage->cUsageIdentifier; ++j) SET_STRING_ELT(uses, j, Rf_mkChar(usage->rgpszUsageIdentifier[j]));
  }
  if (at != NULL) CertFreeCertificateContext(at);
  CertCloseStore(store, 0);
  UNPROTECT(1);
  return res;
#else
  return Rf_allocVector(VECSXP, 0);
#endif
}

#endif
