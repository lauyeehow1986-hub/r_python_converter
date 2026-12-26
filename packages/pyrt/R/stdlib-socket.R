# `_socket` and `select` over the sockets in `src/net.c`. Python's own `socket`
# module, which is converted from CPython, builds on `_socket`.

sock_settings <- new.env(parent = emptyenv())

sock_constants <- function() {
  if (is.null(stdlib_cache$.sock)) stdlib_cache$.sock <- .Call(ffi_sock_constants)
  stdlib_cache$.sock
}
sock_constant <- function(name) sock_constants()[[name]]

is_sock_error <- function(x) is.double(x) && length(x) == 1L && x < 0

# The result of a call of `src/net.c`, or the exception for its error code.
sock_check <- function(x, timeout = -1) {
  if (!is_sock_error(x)) return(x)
  code <- as.integer(-x)
  # The time that the program allowed is over, which has no error code in Python.
  if (code == errno_code("ETIMEDOUT") && timeout >= 0) py_raise("TimeoutError", "timed out")
  raise_os_error(os_error_type(code), code, .Call(ffi_sock_message, code, FALSE))
}

sock_error_class <- function(name) {
  key <- paste0(".", name)
  if (is.null(stdlib_cache[[key]])) {
    cls <- py_class(name, list(make_builtin_exc_class("OSError")))
    assign("module", "socket", envir = unwrap_cls(cls))
    stdlib_cache[[key]] <- cls
  }
  stdlib_cache[[key]]
}

# Seconds for `src/net.c`: a negative number waits without a limit.
sock_seconds <- function(value) {
  if (is.null(value)) return(-1)
  value <- data_of(value)
  if (!is_num_scalar(value) && !is_int_like(value)) index_value(value)
  seconds <- as.double(value)
  if (is.nan(seconds)) py_raise("ValueError", "Invalid value NaN (not a number)")
  if (seconds < 0) py_raise("ValueError", "Timeout value out of range")
  seconds
}
shown_seconds <- function(seconds) if (seconds >= 0) seconds

# ---- Addresses ---------------------------------------------------------------

# The text of a host name, which has to be ASCII. `None` is `NULL`.
host_text <- function(host, what = "getaddrinfo() argument 1 must be string or None") {
  if (is.null(host)) return(NULL)
  bytes <- bytes_of(host)
  if (!is.null(bytes)) return(rawToChar(bytes))
  if (!is.character(data_of(host))) py_raise("TypeError", what)
  text <- data_of(host)
  if (!text_is_ascii(text)) refuse_unsupported("a host name with characters outside ASCII; encode it with IDNA first")
  text
}

resolve_host <- function(host, port, family, type = 0L, proto = 0L, flags = 0L) {
  found <- .Call(ffi_sock_resolve, host, port, as.integer(family), as.integer(type), as.integer(proto), as.integer(flags))
  if (is.list(found)) return(found)
  py_raise(sock_error_class("gaierror")(found, .Call(ffi_sock_message, found, TRUE)))
}

address_tuple <- function(address) {
  if (!grepl(":", address[[1L]], fixed = TRUE)) return(py_tuple(address))
  py_tuple(c(address, list(0L, 0L)))
}

# `list(host, port)` for a call of `src/net.c`, with a numeric host.
sock_address <- function(address, family, caller) {
  v6 <- family == sock_constant("AF_INET6")
  family_name <- if (v6) "AF_INET6" else "AF_INET"
  if (!inherits(data_of(address), "pyrt_tuple")) {
    py_raise("TypeError", sprintf("%s(): %s address must be tuple, not %s", caller, family_name, type_label(address)))
  }
  items <- data_of(address)$items
  if (!length(items) %in% (if (v6) 2:4 else 2L)) {
    py_raise("TypeError", sprintf(
      "%s(): %s address must be a %s", caller, family_name,
      if (v6) "tuple (host, port[, flowinfo[, scopeid]])" else "pair (host, port)"
    ))
  }
  if (length(items) > 2L && any(vapply(items[-(1:2)], function(x) index_value(x) != 0L, logical(1)))) {
    refuse_unsupported("the flow information and the scope of an IPv6 address")
  }
  port <- index_value(items[[2L]])
  if (port < 0L || port > 65535L) py_raise("OverflowError", sprintf("%s(): port must be 0-65535.", caller))
  host <- host_text(items[[1L]], "str, bytes or bytearray expected, not NoneType")
  if (is.null(host)) py_raise("TypeError", sprintf("%s(): host must be str, not None", caller))
  numeric <- if (host == "") {
    if (v6) "::" else "0.0.0.0"
  } else if (host == "<broadcast>") {
    "255.255.255.255"
  } else if (!is.null(.Call(ffi_sock_pton, family, host))) {
    host
  } else {
    resolve_host(host, NULL, family)[[1L]][[5L]][[1L]]
  }
  list(numeric, as.integer(port))
}

# ---- The class ---------------------------------------------------------------

close_socket_state <- function(st) {
  if (st$fd < 0) return(invisible())
  fd <- st$fd
  st$fd <- -1
  .Call(ffi_sock_close, fd)
}

new_socket_state <- function(fd, family, type, proto) {
  st <- list2env(list(
    fd = fd, family = family, type = type, proto = proto, timeout = sock_seconds(sock_settings$timeout)
  ), parent = emptyenv())
  # A socket that the program forgets is closed, as in Python.
  reg.finalizer(st, close_socket_state)
  st
}

sock_state <- function(self) {
  store <- .subset2(self, "__dict__")
  st <- get0(".sock", envir = store, inherits = FALSE)
  if (is.null(st)) {
    st <- new_socket_state(-1, 0L, 0L, 0L)
    assign(".sock", st, envir = store)
  }
  st
}

# Lets other threads run until the socket has something to read. An error counts:
# the call that follows reports it.
wait_to_read <- function(st, timeout = st$timeout) {
  if (st$fd < 0) return(invisible())
  wait_for_network(function(seconds) !identical(.Call(ffi_sock_poll, st$fd, 1L, seconds), 0L), timeout)
}

socket_methods <- function() {
  # The number of bytes to receive.
  need_count <- function(size, caller) {
    size <- index_value(size)
    if (size < 0L) py_raise("ValueError", sprintf("negative buffersize in %s", caller))
    as.double(size)
  }
  wants_peek <- function(flags) {
    flags <- index_value(flags)
    if (!flags %in% c(0L, sock_constant("MSG_PEEK"))) refuse_unsupported("flags other than socket.MSG_PEEK")
    flags != 0L
  }
  no_flags <- function(flags) if (index_value(flags) != 0L) refuse_unsupported("flags of socket.send()")
  receive <- function(self, size, flags) {
    st <- sock_state(self)
    wait_to_read(st)
    sock_check(.Call(ffi_sock_recv, st$fd, size, wants_peek(flags), st$timeout), st$timeout)
  }
  connect <- function(self, address) {
    st <- sock_state(self)
    to <- sock_address(address, st$family, "connect")
    list(st, .Call(ffi_sock_connect, st$fd, st$family, to[[1L]], to[[2L]], st$timeout))
  }
  refused <- function(name) {
    force(name)
    function(self, ...) refuse_unsupported(sprintf("'socket.%s'", name))
  }
  field <- function(name) py_property(function(self) sock_state(self)[[name]])
  list(
    `__init__` = function(self, family = -1L, type = -1L, proto = -1L, fileno = NULL) {
      family <- as.integer(index_value(family))
      type <- as.integer(index_value(type))
      proto <- as.integer(index_value(proto))
      if (is.null(fileno)) {
        if (family == -1L) family <- sock_constant("AF_INET")
        if (type == -1L) type <- sock_constant("SOCK_STREAM")
        if (proto == -1L) proto <- 0L
        if (!family %in% sock_constants()[c("AF_INET", "AF_INET6")]) {
          refuse_unsupported("a socket family other than AF_INET and AF_INET6")
        }
        if (type != sock_constant("SOCK_STREAM")) refuse_unsupported("a socket type other than SOCK_STREAM")
        fd <- sock_check(.Call(ffi_sock_open, family, type, proto))
      } else {
        fd <- as.double(index_value(fileno))
        if (fd < 0) py_raise("ValueError", "negative file descriptor")
        own <- sock_check(.Call(ffi_sock_name, fd, FALSE))
        if (family == -1L) family <- sock_constant(if (grepl(":", own[[1L]], fixed = TRUE)) "AF_INET6" else "AF_INET")
        if (type == -1L) {
          type <- as.integer(sock_check(
            .Call(ffi_sock_option, fd, sock_constant("SOL_SOCKET"), sock_constant("SO_TYPE"), NULL)
          ))
        }
        if (proto == -1L) proto <- 0L
      }
      close_socket_state(sock_state(self))
      assign(".sock", new_socket_state(fd, family, type, proto), envir = .subset2(self, "__dict__"))
      py_none()
    },
    family = field("family"),
    type = field("type"),
    proto = field("proto"),
    timeout = py_property(function(self) shown_seconds(sock_state(self)$timeout)),
    fileno = function(self) as_py_int(sock_state(self)$fd),
    `_accept` = function(self) {
      st <- sock_state(self)
      wait_to_read(st)
      got <- sock_check(.Call(ffi_sock_accept, st$fd, st$timeout), st$timeout)
      py_tuple(list(as_py_int(sock_check(got[[1L]])), address_tuple(got[[2L]])))
    },
    bind = function(self, address) {
      st <- sock_state(self)
      to <- sock_address(address, st$family, "bind")
      sock_check(.Call(ffi_sock_bind, st$fd, st$family, to[[1L]], to[[2L]]))
      py_none()
    },
    listen = function(self, backlog = 128L) {
      sock_check(.Call(ffi_sock_listen, sock_state(self)$fd, max(0L, as.integer(index_value(backlog)))))
      py_none()
    },
    connect = function(self, address) {
      done <- connect(self, address)
      sock_check(done[[2L]], done[[1L]]$timeout)
      py_none()
    },
    connect_ex = function(self, address) as.integer(-connect(self, address)[[2L]]),
    close = function(self) {
      done <- close_socket_state(sock_state(self))
      # The other side may have ended the connection already.
      if (is_sock_error(done) && -done != errno_code("ECONNRESET")) sock_check(done)
      py_none()
    },
    detach = function(self) {
      st <- sock_state(self)
      fd <- st$fd
      st$fd <- -1
      as_py_int(fd)
    },
    getsockname = function(self) address_tuple(sock_check(.Call(ffi_sock_name, sock_state(self)$fd, FALSE))),
    getpeername = function(self) address_tuple(sock_check(.Call(ffi_sock_name, sock_state(self)$fd, TRUE))),
    getsockopt = function(self, level, optname, buflen = NULL) {
      if (!is.null(buflen)) refuse_unsupported("socket options that are not numbers")
      args <- list(as.integer(index_value(level)), as.integer(index_value(optname)))
      as.integer(sock_check(.Call(ffi_sock_option, sock_state(self)$fd, args[[1L]], args[[2L]], NULL)))
    },
    setsockopt = function(self, level, optname, value, optlen = NULL) {
      if (is.null(value) || !is.null(bytes_of(value))) refuse_unsupported("socket options that are not numbers")
      args <- lapply(list(level, optname, value), function(x) as.integer(index_value(x)))
      sock_check(.Call(ffi_sock_option, sock_state(self)$fd, args[[1L]], args[[2L]], args[[3L]]))
      py_none()
    },
    gettimeout = function(self) shown_seconds(sock_state(self)$timeout),
    settimeout = function(self, value) {
      st <- sock_state(self)
      st$timeout <- sock_seconds(value)
      py_none()
    },
    getblocking = function(self) sock_state(self)$timeout != 0,
    setblocking = function(self, flag) {
      st <- sock_state(self)
      st$timeout <- if (py_bool(flag)) -1 else 0
      py_none()
    },
    recv = function(self, bufsize, flags = 0L) receive(self, need_count(bufsize, "recv"), flags),
    recv_into = function(self, buffer, nbytes = 0L, flags = 0L) {
      view <- py_builtin_memoryview(buffer)
      if (isTRUE(.subset2(view, ".readonly"))) {
        py_raise("TypeError", sprintf(
          "recv_into() argument 1 must be read-write bytes-like object, not %s", type_label(buffer)
        ))
      }
      size <- need_count(nbytes, "recv_into")
      if (size > buffer_length(view)) py_raise("ValueError", "buffer too small for requested bytes")
      if (size == 0) size <- buffer_length(view)
      if (size == 0) return(0L)
      got <- receive(self, size, flags)
      if (length(got) > 0L) view_setitem(view, py_slice(0L, length(got)), got)
      length(got)
    },
    send = function(self, data, flags = 0L) {
      no_flags(flags)
      st <- sock_state(self)
      as.integer(sock_check(.Call(ffi_sock_send, st$fd, need_bytes_like(data), 0, st$timeout), st$timeout))
    },
    sendall = function(self, data, flags = 0L) {
      no_flags(flags)
      send_all(sock_state(self), need_bytes_like(data))
      py_none()
    },
    shutdown = function(self, how) {
      sock_check(.Call(ffi_sock_shutdown, sock_state(self)$fd, as.integer(index_value(how))))
      py_none()
    },
    recvfrom = refused("recvfrom"),
    recvfrom_into = refused("recvfrom_into"),
    sendto = refused("sendto")
  )
}

send_all <- function(st, bytes) {
  deadline <- if (st$timeout > 0) proc.time()[[3L]] + st$timeout
  sent <- 0
  while (sent < length(bytes)) {
    left <- if (is.null(deadline)) st$timeout else max(0.001, deadline - proc.time()[[3L]])
    sent <- sent + sock_check(.Call(ffi_sock_send, st$fd, bytes, sent, left), left)
  }
}

build_internal_socket_module <- function() {
  socket_class <- py_class("socket", list(), socket_methods())
  assign("module", "_socket", envir = unwrap_cls(socket_class))
  swap <- function(size, name) {
    function(x) {
      x <- index_value(x)
      limit <- gmp::as.bigz(256)^size
      if (x < 0L) py_raise("OverflowError", sprintf("%s: can't convert negative Python int to C %d-bit unsigned integer", name, size * 8L))
      if (x >= limit) py_raise("OverflowError", sprintf("%s: Python int too large to convert to C %d-bit unsigned integer", name, size * 8L))
      if (.Platform$endian == "big") return(x)
      digits <- as.double(x) %/% 256^(seq_len(size) - 1L) %% 256
      as_py_int(sum(digits * 256^((size:1) - 1L)))
    }
  }
  need_family <- function(family) {
    family <- index_value(family)
    if (!family %in% sock_constants()[c("AF_INET", "AF_INET6")]) py_raise("ValueError", sprintf("unknown address family %s", py_str(family)))
    as.integer(family)
  }
  v4 <- sock_constant("AF_INET")
  resolve_v4 <- function(hostname) {
    host <- host_text(hostname)
    if (host == "") return(list(list(v4, 0L, 0L, "", list("0.0.0.0", 0L))))
    resolve_host(host, NULL, v4, sock_constant("SOCK_STREAM"))
  }
  # `inet_aton()` also reads short forms such as "127.1".
  read_v4 <- function(text) {
    parts <- strsplit(sub("\\s.*$", "", text), ".", fixed = TRUE)[[1L]]
    if (!grepl("^[0-9a-fA-FxX.]+$", text) || endsWith(text, ".") || !length(parts) %in% 1:4) return(NULL)
    if (!all(grepl("^(0[xX][0-9a-fA-F]+|[0-9]+)$", parts))) return(NULL)
    values <- vapply(parts, function(p) {
      if (grepl("^0[xX]", p)) return(as.double(p))
      if (!grepl("^0[0-9]", p)) return(as.double(p))
      if (grepl("[89]", p)) return(NA_real_)
      digits <- as.double(strsplit(p, "")[[1L]])
      sum(digits * 8^(rev(seq_along(digits)) - 1))
    }, double(1))
    n <- length(values)
    last <- 256^(5L - n)
    if (anyNA(values) || any(values[-n] > 255) || values[[n]] >= last) return(NULL)
    total <- sum(values[-n] * 256^(3 - seq_len(n - 1L) + 1)) + values[[n]]
    as.raw(total %/% 256^(3:0) %% 256)
  }
  refused <- function(name) unsupported_name(sprintf("'socket.%s'", name))
  names_at <- function(family, host, port, flags) .Call(ffi_sock_names, family, host, port, as.integer(flags))
  items <- c(as.list(sock_constants()), list(
    socket = socket_class,
    SocketType = socket_class,
    error = make_builtin_exc_class("OSError"),
    timeout = make_builtin_exc_class("TimeoutError"),
    herror = sock_error_class("herror"),
    gaierror = sock_error_class("gaierror"),
    has_ipv6 = TRUE,
    INADDR_ANY = 0L,
    INADDR_BROADCAST = gmp::as.bigz("4294967295"),
    INADDR_LOOPBACK = 2130706433L,
    getaddrinfo = function(host, port, family = 0L, type = 0L, proto = 0L, flags = 0L) {
      host <- host_text(host)
      if (!is.null(port)) {
        port <- if (is_int_like(data_of(port))) as.character(data_of(port)) else host_text(port, "Int or String expected")
      }
      found <- resolve_host(host, port, index_value(family), index_value(type), index_value(proto), index_value(flags))
      py_list(lapply(found, function(one) py_tuple(c(one[1:4], list(address_tuple(one[[5L]]))))))
    },
    gethostname = function() sock_check(.Call(ffi_sock_hostname)),
    gethostbyname = function(hostname) resolve_v4(hostname)[[1L]][[5L]][[1L]],
    gethostbyname_ex = function(hostname) {
      addresses <- unique(vapply(resolve_v4(hostname), function(one) one[[5L]][[1L]], character(1)))
      py_tuple(list(host_text(hostname), py_list(), py_list(as.list(addresses))))
    },
    gethostbyaddr = function(ip_address) {
      found <- resolve_host(host_text(ip_address), NULL, 0L)[[1L]]
      name <- names_at(found[[1L]], found[[5L]][[1L]], 0L, sock_constant("NI_NAMEREQD"))
      if (is.integer(name)) {
        py_raise(sock_error_class("herror")(name, .Call(ffi_sock_message, name, TRUE)))
      }
      py_tuple(list(name[[1L]], py_list(), py_list(list(found[[5L]][[1L]]))))
    },
    getnameinfo = function(sockaddr, flags) {
      items <- if (inherits(data_of(sockaddr), "pyrt_tuple")) data_of(sockaddr)$items
      if (is.null(items)) py_raise("TypeError", "getnameinfo() argument 1 must be a tuple")
      if (length(items) < 2L) py_raise("TypeError", "getnameinfo(): illegal sockaddr argument")
      port <- as.integer(index_value(items[[2L]]))
      found <- resolve_host(host_text(items[[1L]]), NULL, 0L)[[1L]]
      name <- names_at(found[[1L]], found[[5L]][[1L]], port, index_value(flags))
      if (is.integer(name)) py_raise(sock_error_class("gaierror")(name, .Call(ffi_sock_message, name, TRUE)))
      py_tuple(as.list(name))
    },
    getservbyname = refused("getservbyname"),
    getservbyport = refused("getservbyport"),
    getprotobyname = refused("getprotobyname"),
    inet_aton = function(ip_addr) {
      bytes <- read_v4(need_text(ip_addr, "inet_aton() argument must be str, not %s"))
      if (is.null(bytes)) py_raise("OSError", "illegal IP address string passed to inet_aton")
      bytes
    },
    inet_ntoa = function(packed_ip) {
      bytes <- need_bytes_like(packed_ip)
      if (length(bytes) != 4L) py_raise("OSError", "packed IP wrong length")
      paste(as.integer(bytes), collapse = ".")
    },
    inet_pton = function(address_family, ip_string) {
      bytes <- .Call(ffi_sock_pton, need_family(address_family), need_text(ip_string, "inet_pton() argument 2 must be str, not %s"))
      if (is.null(bytes)) py_raise("OSError", "illegal IP address string passed to inet_pton")
      bytes
    },
    inet_ntop = function(address_family, packed_ip) {
      family <- need_family(address_family)
      bytes <- need_bytes_like(packed_ip)
      if (length(bytes) != (if (family == v4) 4L else 16L)) {
        py_raise("ValueError", "invalid length of packed IP address string")
      }
      .Call(ffi_sock_ntop, family, bytes)
    },
    htons = swap(2L, "htons"), ntohs = swap(2L, "ntohs"), htonl = swap(4L, "htonl"), ntohl = swap(4L, "ntohl"),
    getdefaulttimeout = function() shown_seconds(sock_seconds(sock_settings$timeout)),
    setdefaulttimeout = function(timeout) {
      sock_settings$timeout <- shown_seconds(sock_seconds(timeout))
      py_none()
    },
    dup = function(fd) as_py_int(sock_check(.Call(ffi_sock_dup, as.double(index_value(fd))))),
    close = function(fd) {
      sock_check(.Call(ffi_sock_close, as.double(index_value(fd))))
      py_none()
    }
  ))
  do.call(make_mod_env, items)
}

# ---- select ------------------------------------------------------------------

descriptor_of <- function(x) {
  value <- data_of(x)
  if (!is_int_like(value)) {
    method <- py_getattr(x, "fileno", NULL)
    if (is.null(method)) py_raise("TypeError", "argument must be an int, or have a fileno() method.")
    value <- method()
    if (!is_int_like(value)) py_raise("TypeError", "fileno() returned a non-integer")
  }
  if (value < 0L) {
    py_raise("ValueError", sprintf("file descriptor cannot be a negative integer (%s)", py_str(value)))
  }
  as.double(value)
}

build_select_module <- function() {
  make_mod_env(
    error = make_builtin_exc_class("OSError"),
    select = function(rlist, wlist, xlist, timeout = NULL) {
      sets <- lapply(list(rlist, wlist, xlist), py_collect)
      if (!is.null(timeout) && data_of(timeout) < 0) py_raise("ValueError", "timeout must be non-negative")
      descriptors <- as.double(unlist(lapply(sets, function(s) lapply(s, descriptor_of))))
      wanted <- rep(c(1L, 2L, 0L), lengths(sets))
      poll <- function(seconds) .Call(ffi_sock_poll, descriptors, wanted, seconds)
      wait_for_network(function(seconds) any(poll(seconds) != 0L), sock_seconds(timeout))
      got <- sock_check(poll(if (length(threads$waits) > 0L) 0 else sock_seconds(timeout)))
      # A broken connection is ready: the next call reports the error.
      ready <- wanted > 0L & bitwAnd(got, bitwOr(wanted, 4L)) > 0L
      parts <- split(ready, factor(rep(1:3, lengths(sets)), levels = 1:3))
      py_tuple(lapply(1:3, function(i) py_list(sets[[i]][parts[[i]]])))
    }
  )
}
