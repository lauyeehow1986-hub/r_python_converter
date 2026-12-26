# `_ssl` over the OpenSSL library (`src/tls.c`). Python's own `ssl` module, which
# is converted from CPython, builds on it. OpenSSL reads and writes memory; the
# code here moves the bytes to and from a socket or a pair of `MemoryBIO`.

tls_constants <- list(
  SSL_ERROR_SSL = 1, SSL_ERROR_WANT_READ = 2, SSL_ERROR_WANT_WRITE = 3, SSL_ERROR_WANT_X509_LOOKUP = 4,
  SSL_ERROR_SYSCALL = 5, SSL_ERROR_ZERO_RETURN = 6, SSL_ERROR_WANT_CONNECT = 7, SSL_ERROR_EOF = 8,
  SSL_ERROR_INVALID_ERROR_CODE = 10,
  CERT_NONE = 0, CERT_OPTIONAL = 1, CERT_REQUIRED = 2,
  VERIFY_DEFAULT = 0, VERIFY_CRL_CHECK_LEAF = 4, VERIFY_CRL_CHECK_CHAIN = 12, VERIFY_X509_STRICT = 32,
  VERIFY_ALLOW_PROXY_CERTS = 64, VERIFY_X509_TRUSTED_FIRST = 32768, VERIFY_X509_PARTIAL_CHAIN = 524288,
  ALERT_DESCRIPTION_CLOSE_NOTIFY = 0, ALERT_DESCRIPTION_UNEXPECTED_MESSAGE = 10,
  ALERT_DESCRIPTION_BAD_RECORD_MAC = 20, ALERT_DESCRIPTION_RECORD_OVERFLOW = 22,
  ALERT_DESCRIPTION_DECOMPRESSION_FAILURE = 30, ALERT_DESCRIPTION_HANDSHAKE_FAILURE = 40,
  ALERT_DESCRIPTION_BAD_CERTIFICATE = 42, ALERT_DESCRIPTION_UNSUPPORTED_CERTIFICATE = 43,
  ALERT_DESCRIPTION_CERTIFICATE_REVOKED = 44, ALERT_DESCRIPTION_CERTIFICATE_EXPIRED = 45,
  ALERT_DESCRIPTION_CERTIFICATE_UNKNOWN = 46, ALERT_DESCRIPTION_ILLEGAL_PARAMETER = 47,
  ALERT_DESCRIPTION_UNKNOWN_CA = 48, ALERT_DESCRIPTION_ACCESS_DENIED = 49,
  ALERT_DESCRIPTION_DECODE_ERROR = 50, ALERT_DESCRIPTION_DECRYPT_ERROR = 51,
  ALERT_DESCRIPTION_PROTOCOL_VERSION = 70, ALERT_DESCRIPTION_INSUFFICIENT_SECURITY = 71,
  ALERT_DESCRIPTION_INTERNAL_ERROR = 80, ALERT_DESCRIPTION_USER_CANCELLED = 90,
  ALERT_DESCRIPTION_NO_RENEGOTIATION = 100, ALERT_DESCRIPTION_UNSUPPORTED_EXTENSION = 110,
  ALERT_DESCRIPTION_CERTIFICATE_UNOBTAINABLE = 111, ALERT_DESCRIPTION_UNRECOGNIZED_NAME = 112,
  ALERT_DESCRIPTION_BAD_CERTIFICATE_STATUS_RESPONSE = 113,
  ALERT_DESCRIPTION_BAD_CERTIFICATE_HASH_VALUE = 114, ALERT_DESCRIPTION_UNKNOWN_PSK_IDENTITY = 115,
  PROTOCOL_SSLv23 = 2, PROTOCOL_TLS = 2, PROTOCOL_TLS_CLIENT = 16, PROTOCOL_TLS_SERVER = 17,
  PROTOCOL_TLSv1 = 3, PROTOCOL_TLSv1_1 = 4, PROTOCOL_TLSv1_2 = 5,
  OP_ALL = 2147483728, OP_NO_SSLv2 = 0, OP_NO_SSLv3 = 33554432, OP_NO_TLSv1 = 67108864,
  OP_NO_TLSv1_1 = 268435456, OP_NO_TLSv1_2 = 134217728, OP_NO_TLSv1_3 = 536870912,
  OP_CIPHER_SERVER_PREFERENCE = 4194304, OP_SINGLE_DH_USE = 0, OP_NO_TICKET = 16384,
  OP_LEGACY_SERVER_CONNECT = 4, OP_SINGLE_ECDH_USE = 0, OP_NO_COMPRESSION = 131072,
  OP_ENABLE_MIDDLEBOX_COMPAT = 1048576, OP_NO_RENEGOTIATION = 1073741824,
  OP_IGNORE_UNEXPECTED_EOF = 128, OP_ENABLE_KTLS = 8,
  HOSTFLAG_ALWAYS_CHECK_SUBJECT = 1, HOSTFLAG_NO_WILDCARDS = 2, HOSTFLAG_NO_PARTIAL_WILDCARDS = 4,
  HOSTFLAG_MULTI_LABEL_WILDCARDS = 8, HOSTFLAG_SINGLE_LABEL_SUBDOMAINS = 16, HOSTFLAG_NEVER_CHECK_SUBJECT = 32,
  ENCODING_PEM = 1, ENCODING_DER = 2,
  PROTO_MINIMUM_SUPPORTED = -2, PROTO_MAXIMUM_SUPPORTED = -1, PROTO_SSLv3 = 768, PROTO_TLSv1 = 769,
  PROTO_TLSv1_1 = 770, PROTO_TLSv1_2 = 771, PROTO_TLSv1_3 = 772
)

tls_default_ciphers <- "@SECLEVEL=2:ECDH+AESGCM:ECDH+CHACHA20:ECDH+AES:DHE+AES:!aNULL:!eNULL:!aDSS:!SHA1:!AESCCM"

ssl_error_class <- function(name) {
  key <- paste0(".tls_", name)
  if (is.null(stdlib_cache[[key]])) {
    bases <- switch(name,
      SSLError = list(make_builtin_exc_class("OSError")),
      SSLCertVerificationError = list(ssl_error_class("SSLError"), make_builtin_exc_class("ValueError")),
      list(ssl_error_class("SSLError"))
    )
    methods <- list()
    if (name == "SSLError") {
      methods <- list(`__str__` = function(self) {
        text <- py_getattr(self, "strerror", NULL)
        if (is.character(text)) text else py_str(py_getattr(self, "args"))
      })
    }
    cls <- py_class(name, bases, methods)
    assign("module", "ssl", envir = unwrap_cls(cls))
    stdlib_cache[[key]] <- cls
  }
  stdlib_cache[[key]]
}

raise_ssl <- function(name, code, text, library = NULL, reason = NULL, verify = NULL) {
  label <- if (!is.null(library)) sprintf("[%s: %s] ", library, reason) else ""
  exc <- ssl_error_class(name)(as.integer(code), sprintf("%s%s (_ssl.c)", label, text))
  value <- py_exc_value(exc)
  set_instance_attr(value, "library", library)
  set_instance_attr(value, "reason", reason)
  if (!is.null(verify)) {
    set_instance_attr(value, "verify_code", verify[[1L]])
    set_instance_attr(value, "verify_message", verify[[2L]])
  }
  py_raise(exc)
}

# `error` is `list(library, reason, code)` of `src/tls.c`.
raise_openssl <- function(error, verify = NULL, host = NULL) {
  if (is.null(error)) raise_ssl("SSLError", 1L, "unknown error")
  library <- toupper(sub(" .*$", "", error[[1L]]))
  reason <- gsub("[^A-Z0-9]+", "_", toupper(error[[2L]]))
  if (library == "SSL" && reason == "UNEXPECTED_EOF_WHILE_READING") {
    raise_ssl("SSLEOFError", 8L, "EOF occurred in violation of protocol", library, reason)
  }
  if (reason == "CERTIFICATE_VERIFY_FAILED" && !is.null(verify)) {
    if (!is.null(host) && verify[[1L]] %in% c(62L, 64L)) {
      verify[[2L]] <- sprintf(
        "%s mismatch, certificate is not valid for '%s'.", if (verify[[1L]] == 62L) "Hostname" else "IP address", host
      )
    }
    text <- sprintf("certificate verify failed: %s", verify[[2L]])
    raise_ssl("SSLCertVerificationError", 1L, text, library, reason, verify)
  }
  raise_ssl("SSLError", 1L, error[[2L]], library, reason)
}
tls_check <- function(x) if (is.list(x)) raise_openssl(x) else x

private_state <- function(self, name) get0(name, envir = .subset2(self, "__dict__"), inherits = FALSE)
set_private_state <- function(self, name, st) assign(name, st, envir = .subset2(self, "__dict__"))

# ---- Contexts ----------------------------------------------------------------

tls_context_state <- function(self) {
  st <- private_state(self, ".tls")
  if (is.null(st)) py_raise("TypeError", "the SSL context was not initialized")
  st
}
tls_get <- function(st, name) .Call(ffi_tls_option, st$ctx, name, NULL)
tls_set <- function(st, name, value) invisible(tls_check(.Call(ffi_tls_option, st$ctx, name, as.double(value))))

new_tls_context <- function(protocol) {
  k <- tls_constants
  known <- c(k$PROTOCOL_TLS, k$PROTOCOL_TLS_CLIENT, k$PROTOCOL_TLS_SERVER, k$PROTOCOL_TLSv1, k$PROTOCOL_TLSv1_1, k$PROTOCOL_TLSv1_2)
  if (!protocol %in% known) py_raise("ValueError", sprintf("invalid or unsupported protocol version %.0f", protocol))
  st <- list2env(list(
    ctx = .Call(ffi_tls_context), protocol = as.integer(protocol), check_hostname = FALSE, post_handshake_auth = FALSE
  ), parent = emptyenv())
  tls_set(st, "options", k$OP_ALL + k$OP_NO_SSLv3 + k$OP_CIPHER_SERVER_PREFERENCE + k$OP_NO_COMPRESSION +
    k$OP_ENABLE_MIDDLEBOX_COMPAT)
  if (is.null(.Call(ffi_tls_ciphers, st$ctx, tls_default_ciphers))) raise_ssl("SSLError", 1L, "No cipher can be selected.")
  single <- match(protocol, c(k$PROTOCOL_TLSv1, k$PROTOCOL_TLSv1_1, k$PROTOCOL_TLSv1_2))
  if (is.na(single)) {
    tls_set(st, "minimum", k$PROTO_TLSv1_2)
  } else {
    tls_set(st, "minimum", 768 + single)
    tls_set(st, "maximum", 768 + single)
  }
  tls_set(st, "verify_flags", k$VERIFY_X509_TRUSTED_FIRST)
  tls_set(st, "host_flags", k$HOSTFLAG_NO_PARTIAL_WILDCARDS)
  if (protocol == k$PROTOCOL_TLS_CLIENT) {
    st$check_hostname <- TRUE
    set_verify_mode(st, k$CERT_REQUIRED)
  }
  st
}

# OpenSSL: 1 asks the peer for a certificate, 2 fails without one.
get_verify_mode <- function(st) c(0L, 1L, NA, 2L)[[tls_get(st, "verify_mode") %% 4 + 1]]
set_verify_mode <- function(st, mode) tls_set(st, "verify_mode", c(0, 1, 3)[[mode + 1]])

trust_file <- function(st, file, dir) {
  error <- .Call(ffi_tls_trust_file, st$ctx, file, dir)
  if (is.list(error)) raise_openssl(error)
}

# The certificate authorities of the system. `SSL_CERT_FILE` and `SSL_CERT_DIR`
# replace them. The folder that OpenSSL was built with does not exist on Windows,
# and another program could make it, so it counts only elsewhere.
trust_default_paths <- function(st) {
  paths <- .Call(ffi_tls_default_paths)
  file <- Sys.getenv(paths[[1L]])
  dir <- Sys.getenv(paths[[3L]])
  if (!on_windows()) {
    files <- c(paths[[2L]], "/etc/ssl/cert.pem", "/etc/ssl/certs/ca-certificates.crt", "/etc/pki/tls/certs/ca-bundle.crt")
    if (!nzchar(file)) file <- c(files[file.exists(files)], "")[[1L]]
    if (!nzchar(dir)) dir <- paths[[4L]]
  }
  # As in OpenSSL, a file or a folder that cannot be read is no error here.
  if (nzchar(file) && file.exists(file)) .Call(ffi_tls_trust_file, st$ctx, native_text(file), NULL)
  if (nzchar(dir) && dir.exists(dir)) .Call(ffi_tls_trust_file, st$ctx, NULL, native_text(dir))
  invisible()
}

tls_path <- function(path, name) {
  if (is.null(path)) return(NULL)
  path <- tryCatch(fs_path(path), pyrt_exception = function(e) {
    py_raise("TypeError", sprintf("%s should be a valid filesystem path", name))
  })
  native_text(path)
}
need_file <- function(path) {
  if (!is.null(path) && !file.exists(path)) raise_errno("ENOENT", "No such file or directory", NULL)
}

certificate_dict <- function(der) {
  parts <- .Call(ffi_tls_decode, der)
  if (is.null(parts)) raise_ssl("SSLError", 1L, "the certificate cannot be read")
  name <- function(entry) {
    pairs <- lapply(entry[[1L]], function(p) py_tuple(list(p[[1L]], p[[2L]])))
    groups <- split(pairs, factor(entry[[2L]], levels = unique(entry[[2L]])))
    py_tuple(unname(lapply(groups, function(g) py_tuple(unname(g)))))
  }
  out <- py_dict()
  put <- function(key, value) py_setitem(out, key, value)
  put("subject", name(parts[[1L]]))
  put("issuer", name(parts[[2L]]))
  put("version", parts[[3L]])
  put("serialNumber", parts[[4L]])
  put("notBefore", parts[[5L]])
  put("notAfter", parts[[6L]])
  if (length(parts[[7L]]) > 0L) {
    put("subjectAltName", py_tuple(lapply(parts[[7L]], function(p) py_tuple(list(p[[1L]], p[[2L]])))))
  }
  extra <- c("OCSP", "caIssuers", "crlDistributionPoints")
  for (i in seq_along(extra)) {
    if (length(parts[[7L + i]]) > 0L) put(extra[[i]], py_tuple(as.list(parts[[7L + i]])))
  }
  out
}

tls_context_methods <- function(connection_class) {
  k <- tls_constants
  fixed_versions <- c(k$PROTOCOL_TLSv1, k$PROTOCOL_TLSv1_1, k$PROTOCOL_TLSv1_2)
  number <- function(name) {
    force(name)
    py_property(
      function(self) as_py_int(tls_get(tls_context_state(self), name)),
      function(self, value) tls_set(tls_context_state(self), name, index_value(value))
    )
  }
  no_callback <- function(what) {
    force(what)
    py_property(
      function(self) py_none(),
      function(self, value) if (!is.null(value)) refuse_unsupported(what)
    )
  }
  version <- function(name) {
    force(name)
    none <- if (name == "minimum") k$PROTO_MINIMUM_SUPPORTED else k$PROTO_MAXIMUM_SUPPORTED
    py_property(
      function(self) {
        st <- tls_context_state(self)
        # A context for one version has no range.
        value <- if (st$protocol %in% fixed_versions) 0 else tls_get(st, name)
        as.integer(if (value == 0) none else value)
      },
      function(self, value) {
        st <- tls_context_state(self)
        value <- as.double(index_value(value))
        if (st$protocol %in% fixed_versions) {
          py_raise("ValueError", "The context's protocol doesn't support modification of highest and lowest version.")
        }
        if (!value %in% c(-2, -1, 768:772)) py_raise("ValueError", sprintf("Unsupported TLS/SSL version 0x%x", as.integer(value)))
        wanted <- if (value == none) 0 else if (value == -1) k$PROTO_TLSv1_3 else if (value == -2) k$PROTO_TLSv1 else value
        tls_set(st, name, wanted)
      }
    )
  }
  refused <- function(name) {
    force(name)
    function(self, ...) refuse_unsupported(sprintf("'ssl.SSLContext.%s'", name))
  }
  connect <- function(self, server_side, server_hostname, owner, session, sock = NULL, incoming = NULL, outgoing = NULL) {
    if (!is.null(session)) refuse_unsupported("the reuse of a TLS session")
    st <- tls_context_state(self)
    server <- py_bool(server_side)
    if (server && st$protocol == k$PROTOCOL_TLS_CLIENT) {
      raise_ssl("SSLError", 1L, "Cannot create a server socket with a PROTOCOL_TLS_CLIENT context")
    }
    if (!server && st$protocol == k$PROTOCOL_TLS_SERVER) {
      raise_ssl("SSLError", 1L, "Cannot create a client socket with a PROTOCOL_TLS_SERVER context")
    }
    host <- if (is.null(server_hostname)) NULL else need_text(server_hostname, "server_hostname must be str, not %s")
    if (!is.null(host)) {
      if (host == "" || startsWith(host, ".")) {
        py_raise("ValueError", "server_hostname cannot be an empty string or start with a leading dot.")
      }
      if (!text_is_ascii(host)) py_raise("TypeError", "server_hostname must be ASCII")
    }
    is_ip <- !is.null(host) && (
      !is.null(.Call(ffi_sock_pton, sock_constant("AF_INET"), host)) ||
        !is.null(.Call(ffi_sock_pton, sock_constant("AF_INET6"), host))
    )
    made <- new_instance(unwrap_cls(connection_class))
    set_private_state(made, ".tls", list2env(list(
      con = .Call(ffi_tls_connection, st$ctx, server, if (server) NULL else host, is_ip, st$check_hostname && !server),
      # Python goes on with `wrap_bio()` here and checks no name. The handshake refuses.
      nameless = st$check_hostname && !server && is.null(host),
      context = self, verify = get_verify_mode(st), server = server, host = host, owner = owner,
      sock = sock, incoming = incoming, outgoing = outgoing, unsent = raw(), left = 0, header = raw(), ended = FALSE
    ), parent = emptyenv()))
    made
  }
  list(
    `__new__` = function(cls, protocol, ...) {
      self <- new_instance(unwrap_cls(cls))
      set_private_state(self, ".tls", new_tls_context(as.double(index_value(protocol))))
      self
    },
    `__init__` = function(self, ...) py_none(),
    protocol = py_property(function(self) tls_context_state(self)$protocol),
    check_hostname = py_property(
      function(self) tls_context_state(self)$check_hostname,
      function(self, value) {
        st <- tls_context_state(self)
        wanted <- py_bool(value)
        if (wanted && get_verify_mode(st) == k$CERT_NONE) set_verify_mode(st, k$CERT_REQUIRED)
        st$check_hostname <- wanted
      }
    ),
    verify_mode = py_property(
      function(self) get_verify_mode(tls_context_state(self)),
      function(self, value) {
        st <- tls_context_state(self)
        mode <- index_value(value)
        if (!mode %in% 0:2) py_raise("ValueError", "invalid value for verify_mode")
        if (mode == 0L && st$check_hostname) {
          py_raise("ValueError", "Cannot set verify_mode to CERT_NONE when check_hostname is enabled.")
        }
        set_verify_mode(st, as.integer(mode))
      }
    ),
    options = number("options"),
    verify_flags = number("verify_flags"),
    `_host_flags` = number("host_flags"),
    num_tickets = number("num_tickets"),
    security_level = py_property(function(self) as_py_int(tls_get(tls_context_state(self), "security_level"))),
    minimum_version = version("minimum"),
    maximum_version = version("maximum"),
    post_handshake_auth = py_property(
      function(self) tls_context_state(self)$post_handshake_auth,
      function(self, value) {
        st <- tls_context_state(self)
        st$post_handshake_auth <- py_bool(value)
        tls_set(st, "post_handshake_auth", st$post_handshake_auth)
      }
    ),
    keylog_filename = no_callback("a file with the keys of TLS connections (SSLKEYLOGFILE)"),
    sni_callback = no_callback("a callback for the server name of a TLS connection"),
    `_msg_callback` = no_callback("a callback for the messages of a TLS connection"),
    set_ciphers = function(self, cipherlist) {
      text <- need_text(cipherlist, "set_ciphers() argument must be str, not %s")
      if (is.null(.Call(ffi_tls_ciphers, tls_context_state(self)$ctx, text))) {
        py_raise(ssl_error_class("SSLError")("No cipher can be selected."))
      }
      py_none()
    },
    get_ciphers = function(self) {
      fields <- c("id", "name", "protocol", "description", "strength_bits", "alg_bits")
      py_list(lapply(.Call(ffi_tls_ciphers, tls_context_state(self)$ctx, NULL), function(cipher) {
        out <- py_dict()
        for (i in seq_along(fields)) {
          value <- cipher[[i]]
          py_setitem(out, fields[[i]], if (is.double(value)) as_py_int(value) else value)
        }
        out
      }))
    },
    `_set_alpn_protocols` = function(self, protos) {
      tls_check(.Call(ffi_tls_alpn, tls_context_state(self)$ctx, need_bytes_like(protos)))
      py_none()
    },
    load_cert_chain = function(self, certfile, keyfile = NULL, password = NULL) {
      certfile <- tls_path(certfile, "certfile")
      keyfile <- if (is.null(keyfile)) certfile else tls_path(keyfile, "keyfile")
      need_file(certfile)
      need_file(keyfile)
      if (is.function(password) || py_hasattr(password, "__call__")) password <- password()
      if (!is.null(password)) {
        bytes <- bytes_of(password)
        if (is.null(bytes)) bytes <- charToRaw(enc2utf8(need_text(password, "password should be a string or callable")))
        password <- bytes
      }
      tls_check(.Call(ffi_tls_own_cert, tls_context_state(self)$ctx, certfile, keyfile, password))
      py_none()
    },
    load_verify_locations = function(self, cafile = NULL, capath = NULL, cadata = NULL) {
      if (is.null(cafile) && is.null(capath) && is.null(cadata)) {
        py_raise("TypeError", "cafile, capath and cadata cannot be all omitted")
      }
      st <- tls_context_state(self)
      cafile <- tls_path(cafile, "cafile")
      capath <- tls_path(capath, "capath")
      if (!is.null(cadata)) {
        bytes <- bytes_of(cadata)
        is_pem <- is.null(bytes)
        if (is_pem) {
          text <- data_of(cadata)
          if (!is.character(text)) py_raise("TypeError", "cadata should be an ASCII string or a bytes-like object")
          if (!text_is_ascii(text)) py_raise("TypeError", "cadata should be an ASCII string or a bytes-like object")
          bytes <- charToRaw(text)
        }
        if (length(bytes) == 0L) py_raise("ValueError", "Empty certificate data")
        count <- tls_check(.Call(ffi_tls_trust_data, st$ctx, bytes, is_pem))
        if (count == 0L) {
          raise_ssl("SSLError", 0L, paste0(
            if (is_pem) "no start line" else "not enough data", ": cadata does not contain a certificate"
          ))
        }
      }
      if (!is.null(cafile) || !is.null(capath)) {
        need_file(cafile)
        trust_file(st, cafile, capath)
      }
      py_none()
    },
    set_default_verify_paths = function(self) {
      trust_default_paths(tls_context_state(self))
      py_none()
    },
    cert_store_stats = function(self) {
      trusted <- .Call(ffi_tls_trusted, tls_context_state(self)$ctx)
      cas <- length(trusted[[1L]])
      py_dict(list(
        list("x509", as.integer(cas + trusted[[2L]])), list("crl", as.integer(trusted[[3L]])), list("x509_ca", cas)
      ))
    },
    get_ca_certs = function(self, binary_form = FALSE) {
      cas <- .Call(ffi_tls_trusted, tls_context_state(self)$ctx)[[1L]]
      py_list(if (py_bool(binary_form)) cas else lapply(cas, certificate_dict))
    },
    `_wrap_socket` = function(self, sock, server_side, server_hostname = NULL, owner = NULL, session = NULL) {
      connect(self, server_side, server_hostname, owner, session, sock = sock)
    },
    `_wrap_bio` = function(self, incoming, outgoing, server_side, server_hostname = NULL, owner = NULL, session = NULL) {
      connect(
        self, server_side, server_hostname, owner, session,
        incoming = memory_bio_state(incoming), outgoing = memory_bio_state(outgoing)
      )
    },
    session_stats = refused("session_stats"),
    load_dh_params = refused("load_dh_params"),
    set_ecdh_curve = refused("set_ecdh_curve"),
    set_psk_client_callback = refused("set_psk_client_callback"),
    set_psk_server_callback = refused("set_psk_server_callback")
  )
}

# ---- Connections -------------------------------------------------------------

would_block <- function(x) is_sock_error(x) && -x %in% c(errno_code("EAGAIN"), errno_code("EWOULDBLOCK"))

raise_want <- function(what) {
  name <- if (what == "read") "SSLWantReadError" else "SSLWantWriteError"
  raise_ssl(name, if (what == "read") 2L else 3L, sprintf("The operation did not complete (%s)", what))
}

# Sends what OpenSSL wrote. A non-blocking socket may take only a part of it: the
# rest goes out before the next step. Returns whether everything is sent.
tls_flush <- function(st, sock, left) {
  bytes <- .Call(ffi_tls_outgoing, st$con)
  if (is.null(sock)) {
    if (length(bytes) > 0L) st$outgoing$bytes <- c(st$outgoing$bytes, bytes)
    return(TRUE)
  }
  bytes <- c(st$unsent, bytes)
  sent <- 0
  while (sent < length(bytes)) {
    seconds <- left()
    got <- .Call(ffi_sock_send, sock$fd, bytes, sent, seconds)
    if (is_sock_error(got)) {
      st$unsent <- bytes[(sent + 1):length(bytes)]
      if (seconds == 0 && would_block(got)) return(FALSE)
      sock_check(got, seconds)
    }
    sent <- sent + got
  }
  st$unsent <- raw()
  TRUE
}

# Gives OpenSSL more bytes of the peer. It never takes more than the current TLS
# record, so that `select()` still sees what is left in the socket.
tls_fill <- function(st, sock, left) {
  want <- if (st$left > 0) st$left else 5 - length(st$header)
  if (is.null(sock)) {
    source <- st$incoming
    if (length(source$bytes) == 0L) {
      if (!source$ended) raise_want("read")
      bytes <- raw()
    } else {
      bytes <- utils::head(source$bytes, want)
      source$bytes <- source$bytes[-seq_along(bytes)]
    }
  } else {
    seconds <- left()
    wait_to_read(sock, seconds)
    bytes <- .Call(ffi_sock_recv, sock$fd, as.double(want), FALSE, seconds)
    if (seconds == 0 && would_block(bytes)) raise_want("read")
    sock_check(bytes, seconds)
  }
  if (length(bytes) == 0L) {
    # Asked again after the end: OpenSSL would never finish.
    if (st$ended) raise_ssl("SSLEOFError", 8L, "EOF occurred in violation of protocol")
    st$ended <- TRUE
    .Call(ffi_tls_incoming, st$con, NULL)
    return(invisible())
  }
  if (st$left > 0) {
    st$left <- st$left - length(bytes)
  } else {
    st$header <- c(st$header, bytes)
    if (length(st$header) == 5L) {
      st$left <- as.double(st$header[[4L]]) * 256 + as.double(st$header[[5L]])
      st$header <- raw()
    }
  }
  .Call(ffi_tls_incoming, st$con, bytes)
}

tls_run <- function(st, step, data = NULL) {
  if (st$nameless) py_raise("ValueError", "check_hostname requires server_hostname")
  sock <- if (!is.null(st$sock)) sock_state(st$sock)
  if (!is.null(sock) && sock$fd < 0) raise_ssl("SSLError", 1L, "Underlying socket connection gone")
  timeout <- if (is.null(sock)) 0 else sock$timeout
  deadline <- if (timeout > 0) proc.time()[[3L]] + timeout
  left <- function() if (is.null(deadline)) timeout else max(0.001, deadline - proc.time()[[3L]])
  timed <- function(code) {
    tryCatch(code, pyrt_exception = function(e) {
      if (!is.null(deadline) && py_isinstance(py_exc_value(e), make_builtin_exc_class("TimeoutError"))) {
        py_raise("TimeoutError", sprintf(
          if (step == "handshake") "_ssl.c: The %s operation timed out" else "The %s operation timed out",
          if (step == "shutdown") "read" else step
        ))
      }
      py_reraise(e)
    })
  }
  if (length(st$unsent) > 0L && !timed(tls_flush(st, sock, left))) raise_want("write")
  repeat {
    res <- .Call(ffi_tls_step, st$con, step, data)
    status <- res[[1L]]
    if (status %in% c(1L, 5L)) {
      # The peer gets the reason, when it still listens.
      try(tls_flush(st, sock, left), silent = TRUE)
      if (!is.null(res[[3L]])) raise_openssl(res[[3L]], res[[4L]], st$host)
      raise_ssl("SSLEOFError", 8L, "EOF occurred in violation of protocol")
    }
    sent <- timed(tls_flush(st, sock, left))
    if (status == 0L) return(res[[2L]])
    if (status == 6L) {
      if (step == "read") return(raw())
      raise_ssl("SSLZeroReturnError", 6L, "TLS/SSL connection has been closed (EOF)")
    }
    if (!sent) raise_want("write")
    if (status == 2L) timed(tls_fill(st, sock, left))
    else if (status != 3L) raise_ssl("SSLError", status, "the TLS library asks for a step that pyrt does not support")
  }
}

tls_connection_methods <- function(certificate_class) {
  state <- function(self) private_state(self, ".tls")
  facts <- function(self) .Call(ffi_tls_state, state(self)$con)
  chain <- function(which) {
    force(which)
    function(self) {
      certs <- .Call(ffi_tls_peer, state(self)$con, which)
      if (is.null(certs)) return(py_none())
      py_list(lapply(certs, function(der) {
        cert <- new_instance(unwrap_cls(certificate_class))
        set_private_state(cert, ".der", der)
        cert
      }))
    }
  }
  fixed <- function(name) py_property(function(self) state(self)[[name]])
  list(
    context = py_property(
      function(self) state(self)$context,
      function(self, value) {
        if (!identical(value, state(self)$context)) refuse_unsupported("another context for a TLS connection")
      }
    ),
    server_side = fixed("server"),
    server_hostname = fixed("host"),
    owner = fixed("owner"),
    session = py_property(
      function(self) py_none(),
      function(self, value) if (!is.null(value)) refuse_unsupported("the reuse of a TLS session")
    ),
    session_reused = py_property(function(self) FALSE),
    do_handshake = function(self) {
      tls_run(state(self), "handshake")
      py_none()
    },
    read = function(self, size = 1024L, buffer = NULL) {
      size <- index_value(size)
      if (is.null(buffer)) {
        if (size < 0L) py_raise("ValueError", "size should not be negative")
        if (size == 0L) return(raw())
        return(tls_run(state(self), "read", as.integer(min(size, 16384L))))
      }
      view <- py_builtin_memoryview(buffer)
      room <- buffer_length(view)
      if (size <= 0L || size > room) size <- room
      if (size == 0L) return(0L)
      got <- tls_run(state(self), "read", as.integer(min(size, 16384L)))
      if (length(got) > 0L) view_setitem(view, py_slice(0L, length(got)), got)
      length(got)
    },
    write = function(self, data) {
      bytes <- need_bytes_like(data)
      if (length(bytes) == 0L) return(0L)
      tls_run(state(self), "write", bytes)
    },
    shutdown = function(self) {
      st <- state(self)
      tls_run(st, "shutdown")
      st$sock
    },
    pending = function(self) facts(self)[[6L]],
    version = function(self) facts(self)[[1L]],
    cipher = function(self) {
      now <- facts(self)
      if (!is.null(now[[2L]])) py_tuple(now[2:4])
    },
    shared_ciphers = function(self) {
      if (state(self)$server) refuse_unsupported("'ssl.SSLSocket.shared_ciphers' of a server")
      py_none()
    },
    compression = function(self) py_none(),
    selected_alpn_protocol = function(self) facts(self)[[5L]],
    getpeercert = function(self, binary_form = FALSE) {
      st <- state(self)
      if (!facts(self)[[7L]]) py_raise("ValueError", "handshake not done yet")
      der <- .Call(ffi_tls_peer, st$con, 0L)
      if (is.null(der)) return(py_none())
      if (py_bool(binary_form)) return(der)
      # Nobody checked this certificate, so what it says is not given out.
      if (st$verify == 0L) return(py_dict())
      certificate_dict(der)
    },
    get_unverified_chain = chain(1L),
    get_verified_chain = chain(2L),
    get_channel_binding = function(self, cb_type = "tls-unique") refuse_unsupported("the channel binding of a TLS connection"),
    verify_client_post_handshake = function(self) refuse_unsupported("a TLS certificate request after the handshake")
  )
}

# ---- MemoryBIO ---------------------------------------------------------------

memory_bio_state <- function(self) {
  st <- if (is.environment(self)) private_state(self, ".bio")
  if (is.null(st)) py_raise("TypeError", sprintf("expected a MemoryBIO object, got %s", type_label(self)))
  st
}

memory_bio_methods <- function() {
  list(
    `__new__` = function(cls) {
      self <- new_instance(unwrap_cls(cls))
      set_private_state(self, ".bio", list2env(list(bytes = raw(), ended = FALSE), parent = emptyenv()))
      self
    },
    read = function(self, size = -1L) {
      st <- memory_bio_state(self)
      size <- index_value(size)
      count <- if (size < 0L) length(st$bytes) else min(size, length(st$bytes))
      out <- st$bytes[seq_len(count)]
      if (count > 0L) st$bytes <- st$bytes[-seq_len(count)]
      out
    },
    write = function(self, b) {
      st <- memory_bio_state(self)
      bytes <- need_bytes_like(b)
      if (st$ended) py_raise(ssl_error_class("SSLError")("cannot write() after write_eof()"))
      st$bytes <- c(st$bytes, bytes)
      length(bytes)
    },
    write_eof = function(self) {
      st <- memory_bio_state(self)
      st$ended <- TRUE
      py_none()
    },
    pending = py_property(function(self) length(memory_bio_state(self)$bytes)),
    eof = py_property(function(self) {
      st <- memory_bio_state(self)
      st$ended && length(st$bytes) == 0L
    })
  )
}

# ---- The module --------------------------------------------------------------

build_internal_ssl_module <- function() {
  library <- .Call(ffi_tls_version)
  if (is.null(library)) {
    # Python says the same when it was built without OpenSSL, and programs expect it.
    py_raise("ModuleNotFoundError", "No module named '_ssl' (pyrt was built without the OpenSSL library)")
  }
  number <- library[[2L]]
  version <- py_tuple(as.list(as.integer(c(
    number %/% 2^28, number %/% 2^20 %% 256, number %/% 2^12 %% 256, number %/% 16 %% 256, number %% 16
  ))))
  no_constructor <- function(name) {
    force(name)
    function(cls, ...) py_raise("TypeError", sprintf("cannot create '_ssl.%s' instances", name))
  }
  certificate <- py_class("Certificate", list(), list(
    `__new__` = no_constructor("Certificate"),
    public_bytes = function(self, format = 1L) {
      der <- private_state(self, ".der")
      if (index_value(format) == tls_constants$ENCODING_DER) return(der)
      if (index_value(format) != tls_constants$ENCODING_PEM) py_raise("ValueError", "Unsupported format")
      text <- py_stdlib("base64")$b64encode(der)
      lines <- rawToChar(text)
      starts <- seq(1L, nchar(lines), 64L)
      paste0(c("-----BEGIN CERTIFICATE-----", substring(lines, starts, starts + 63L), "-----END CERTIFICATE-----", ""), collapse = "\n")
    },
    get_info = function(self) certificate_dict(private_state(self, ".der"))
  ))
  connection <- py_class("_SSLSocket", list(), c(
    list(`__new__` = no_constructor("_SSLSocket")), tls_connection_methods(certificate)
  ))
  context <- py_class("_SSLContext", list(), tls_context_methods(connection))
  bio <- py_class("MemoryBIO", list(), memory_bio_methods())
  session <- py_class("SSLSession", list(), list(`__new__` = no_constructor("SSLSession")))
  for (cls in list(certificate, connection, context, bio, session)) assign("module", "_ssl", envir = unwrap_cls(cls))
  object <- function(found, message) {
    if (is.null(found) || found[[1L]] == 0L) py_raise("ValueError", message)
    py_tuple(found)
  }
  errors <- c(
    "SSLError", "SSLCertVerificationError", "SSLZeroReturnError", "SSLWantReadError", "SSLWantWriteError",
    "SSLSyscallError", "SSLEOFError"
  )
  # The certificate stores of Windows.
  stores <- if (on_windows()) list(
    enum_certificates = function(store_name) {
      found <- .Call(ffi_tls_system_store, need_text(store_name, "enum_certificates() argument 'store_name' must be str, not %s"))
      if (!is.list(found)) py_raise("OSError", "the certificate store cannot be read")
      py_list(lapply(found, function(one) {
        py_tuple(list(one[[1L]], "x509_asn", if (is.null(one[[2L]])) TRUE else py_set(as.list(one[[2L]]))))
      }))
    },
    enum_crls = function(store_name) refuse_unsupported("'ssl.enum_crls'")
  )
  do.call(make_mod_env, c(
    lapply(tls_constants, as_py_int),
    stats::setNames(lapply(errors, ssl_error_class), errors),
    stores,
    list(
      `_SSLContext` = context, `_SSLSocket` = connection, MemoryBIO = bio, SSLSession = session, Certificate = certificate,
      HAS_SNI = TRUE, HAS_TLS_UNIQUE = FALSE, HAS_ECDH = TRUE, HAS_NPN = FALSE, HAS_ALPN = TRUE,
      HAS_SSLv2 = FALSE, HAS_SSLv3 = FALSE, HAS_TLSv1 = TRUE, HAS_TLSv1_1 = TRUE, HAS_TLSv1_2 = TRUE,
      HAS_TLSv1_3 = TRUE, HAS_PSK = FALSE, HAS_PSK_TLS13 = FALSE, HAS_PHA = FALSE,
      `_DEFAULT_CIPHERS` = tls_default_ciphers,
      OPENSSL_VERSION = library[[1L]], OPENSSL_VERSION_NUMBER = as_py_int(number), OPENSSL_VERSION_INFO = version,
      `_OPENSSL_API_VERSION` = version,
      txt2obj = function(txt, name = FALSE) {
        object(.Call(ffi_tls_object, txt, py_bool(name)), sprintf("unknown object '%s'", substr(txt, 1L, 100L)))
      },
      nid2obj = function(nid) {
        object(.Call(ffi_tls_object, as.integer(index_value(nid)), FALSE), sprintf("unknown NID %s", py_str(nid)))
      },
      RAND_bytes = function(n) {
        n <- index_value(n)
        if (n < 0L) py_raise("ValueError", "num must be positive")
        .Call(ffi_tls_random, as.integer(n))
      },
      RAND_status = function() TRUE,
      # OpenSSL collects its own random numbers; more of them are only a hint.
      RAND_add = function(string, entropy) py_none(),
      get_default_verify_paths = function() py_tuple(as.list(.Call(ffi_tls_default_paths)))
    )
  ))
}
