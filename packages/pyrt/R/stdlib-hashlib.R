# `hashlib` and `zlib`, whose algorithms are in `src/hashes.c` and `src/deflate.c`.

digest_algorithms <- list(
  md5 = c(16L, 64L), sha1 = c(20L, 64L), sha224 = c(28L, 64L), sha256 = c(32L, 64L), sha384 = c(48L, 128L),
  sha512 = c(64L, 128L), sha3_224 = c(28L, 144L), sha3_256 = c(32L, 136L), sha3_384 = c(48L, 104L),
  sha3_512 = c(64L, 72L), shake_128 = c(0L, 168L), shake_256 = c(0L, 136L), blake2b = c(64L, 128L), blake2s = c(32L, 64L)
)

# `params` is the parameter block of BLAKE2, by default the one without a key.
digest_of <- function(bytes, algorithm, size = digest_algorithms[[algorithm]][[1L]], params = NULL, last_node = FALSE) {
  if (startsWith(algorithm, "sha3_")) return(.Call(ffi_sha3, bytes, digest_algorithms[[algorithm]][[2L]], 0x06L, size))
  if (startsWith(algorithm, "shake_")) return(.Call(ffi_sha3, bytes, digest_algorithms[[algorithm]][[2L]], 0x1fL, size))
  if (startsWith(algorithm, "blake2")) {
    if (is.null(params)) params <- as.raw(c(size, 0L, 1L, 1L, integer(digest_algorithms[[algorithm]][[1L]] - 4L)))
    return(.Call(ffi_blake2, bytes, params, last_node))
  }
  .Call(ffi_digest, bytes, algorithm)
}

build_hashlib_module <- function() {
  state <- function(self) .subset2(self, ".hash")
  add <- function(self, data) {
    if (is.character(data_of(data))) py_raise("TypeError", "Strings must be encoded before hashing")
    bytes <- need_bytes_like(data, "object supporting the buffer API required")
    st <- state(self)
    if (length(bytes) > 0L) st$parts[[length(st$parts) + 1L]] <- bytes
    py_none()
  }
  # The digest needs all data, which later updates then extend.
  digest <- function(self) {
    st <- state(self)
    st$parts <- list(joined_bytes(st$parts))
    digest_of(st$parts[[1L]], st$name, params = st$params, last_node = isTRUE(st$last_node))
  }
  hex <- function(bytes) paste(format(bytes), collapse = "")
  hash_class <- py_class("HASH", list(), list(
    update = add,
    digest = digest,
    hexdigest = function(self) hex(digest(self)),
    copy = function(self) start(state(self)$name, state(self)$parts, class_of = hash_class),
    name = py_property(function(self) state(self)$name),
    digest_size = py_property(function(self) digest_algorithms[[state(self)$name]][[1L]]),
    block_size = py_property(function(self) digest_algorithms[[state(self)$name]][[2L]]),
    `__repr__` = function(self) sprintf("<%s _hashlib.HASH object @ %s>", state(self)$name, object_address(self))
  ))
  assign("module", "_hashlib", envir = unwrap_cls(hash_class))
  # The caller chooses the length of a digest of SHAKE.
  extended <- function(self, length) {
    length <- as.integer(index_value(length))
    if (length < 0L) py_raise("ValueError", "value must be positive")
    st <- state(self)
    digest_of(joined_bytes(st$parts), st$name, size = length)
  }
  shake_class <- py_class("HASHXOF", list(hash_class), list(
    digest = extended,
    hexdigest = function(self, length) hex(extended(self, length)),
    copy = function(self) start(state(self)$name, state(self)$parts, class_of = shake_class),
    `__repr__` = function(self) sprintf("<%s _hashlib.HASHXOF object @ %s>", state(self)$name, object_address(self))
  ))
  assign("module", "_hashlib", envir = unwrap_cls(shake_class))
  start <- function(name, parts = list(), class_of = if (startsWith(name, "shake_")) shake_class else hash_class) {
    self <- new_instance(unwrap_cls(class_of))
    assign(".hash", list2env(list(name = name, parts = parts), parent = emptyenv()), envir = self)
    self
  }
  constructor <- function(name) {
    force(name)
    function(data = raw(), usedforsecurity = TRUE, string = NULL) {
      self <- start(name)
      add(self, if (is.null(string)) data else string)
      self
    }
  }
  plain <- grep("^blake2", names(digest_algorithms), value = TRUE, invert = TRUE)
  constructors <- c(
    stats::setNames(lapply(plain, constructor), plain),
    list(blake2b = blake2_class("blake2b", add), blake2s = blake2_class("blake2s", add))
  )
  new <- function(name, data = raw(), usedforsecurity = TRUE, string = NULL) {
    key <- gsub("-", "", tolower(need_text(name, "new() argument 'name' must be str, not %s")), fixed = TRUE)
    if (is.null(constructors[[key]])) py_raise("ValueError", paste("unsupported hash type", name))
    if (startsWith(key, "blake2")) return(constructors[[key]](if (is.null(string)) data else string))
    constructors[[key]](data, usedforsecurity, string)
  }
  known <- py_set(as.list(names(digest_algorithms)))
  module_from_list(c(constructors, list(
    new = new,
    algorithms_guaranteed = known,
    algorithms_available = known,
    pbkdf2_hmac = function(hash_name, password, salt, iterations, dklen = NULL) {
      name <- new(hash_name)$name
      size <- digest_algorithms[[name]]
      key <- need_bytes_like(password)
      if (length(key) > size[[2L]]) key <- digest_of(key, name)
      key <- c(key, raw(size[[2L]] - length(key)))
      inner <- xor(key, as.raw(0x36))
      outer <- xor(key, as.raw(0x5c))
      sign <- function(message) digest_of(c(outer, digest_of(c(inner, message), name)), name)
      if (iterations < 1L) py_raise("ValueError", "iteration value must be great than 0.")
      wanted <- if (is.null(dklen)) size[[1L]] else as.integer(dklen)
      if (wanted < 1L) py_raise("ValueError", "key length must be greater than 0.")
      blocks <- lapply(seq_len(ceiling(wanted / size[[1L]])), function(i) {
        number <- as.raw(c(i %/% 16777216L, i %/% 65536L %% 256L, i %/% 256L %% 256L, i %% 256L))
        last <- sign(c(need_bytes_like(salt), number))
        out <- last
        for (n in seq_len(iterations - 1L)) {
          last <- sign(last)
          out <- xor(out, last)
        }
        out
      })
      unlist(blocks)[seq_len(wanted)]
    },
    file_digest = function(fileobj, digest) {
      self <- if (is.character(data_of(digest))) new(digest) else py_callable(digest)()
      repeat {
        piece <- py_getattr(fileobj, "read")(262144L)
        if (length(piece) == 0L) break
        py_getattr(self, "update")(piece)
      }
      self
    }
  ), list(scrypt = unsupported_name("'hashlib.scrypt'"))))
}

# `hashlib.blake2b` or `hashlib.blake2s`, which are classes with their own arguments.
blake2_class <- function(name, add) {
  most <- digest_algorithms[[name]][[1L]]
  block <- digest_algorithms[[name]][[2L]]
  salt_size <- most %/% 4L
  state <- function(self) .subset2(self, ".hash")
  digest <- function(self) {
    st <- state(self)
    st$parts <- list(joined_bytes(st$parts))
    digest_of(st$parts[[1L]], name, params = st$params, last_node = st$last_node)
  }
  within <- function(value, what, least, limit = 255L) {
    value <- as_bigz_exact(index_value(value))
    if (value < least || value > limit) {
      py_raise("ValueError", if (what == "inner_size") {
        sprintf("inner_size must be between 0 and is %d", most)
      } else if (what == "digest_size") {
        sprintf("digest_size for %s must be between 1 and %d bytes, here it is %s", sub("b", "B", name), most, as.character(value))
      } else {
        sprintf("%s must be between %d and %d", what, least, limit)
      })
    }
    as.integer(value)
  }
  at_most <- function(value, what, limit) {
    value <- need_bytes_like(value)
    if (length(value) > limit) py_raise("ValueError", sprintf("maximum %s length is %d bytes", what, limit))
    value
  }
  # `value` in `size` bytes, the lowest first.
  low_bytes <- function(value, size, type) {
    value <- as_bigz_exact(index_value(value))
    if (value < 0L) py_raise("ValueError", "Cannot convert negative int")
    held <- if (type == "unsigned long") 4L else 8L
    if (value >= gmp::as.bigz(256L)^held) py_raise("OverflowError", paste("Python int too large for C", type))
    if (value >= gmp::as.bigz(256L)^size) py_raise("OverflowError", "node_offset is too large")
    as.raw(vapply(seq_len(size) - 1L, function(i) {
      as.integer((value %/% gmp::as.bigz(256L)^i) %% 256L)
    }, integer(1)))
  }
  padded <- function(bytes, size) c(bytes, raw(size - length(bytes)))
  cls <- py_class(name, list(), list(
    `__init__` = function(self, data = raw(), digest_size = most, key = raw(), salt = raw(), person = raw(), fanout = 1L,
                          depth = 1L, leaf_size = 0L, node_offset = 0L, node_depth = 0L, inner_size = 0L,
                          last_node = FALSE, usedforsecurity = TRUE, string = NULL) {
      size <- within(digest_size, "digest_size", 1L, most)
      salt <- at_most(salt, "salt", salt_size)
      person <- at_most(person, "person", salt_size)
      tree <- as.raw(c(within(fanout, "fanout", 0L), within(depth, "depth", 1L)))
      leaf <- low_bytes(leaf_size, 4L, "unsigned long")
      offset <- low_bytes(node_offset, if (name == "blake2b") 8L else 6L, "unsigned long long")
      node <- as.raw(c(within(node_depth, "node_depth", 0L), within(inner_size, "inner_size", 0L, most)))
      key <- at_most(key, "key", most)
      params <- c(
        as.raw(c(size, length(key))), tree, leaf, offset, node, raw(if (name == "blake2b") 14L else 0L),
        padded(salt, salt_size), padded(person, salt_size)
      )
      parts <- if (length(key) > 0L) list(padded(key, block)) else list()
      assign(".hash", list2env(
        list(name = name, parts = parts, params = params, last_node = py_bool(last_node)), parent = emptyenv()
      ), envir = self)
      add(self, if (is.null(string)) data else string)
    },
    update = add,
    digest = digest,
    hexdigest = function(self) paste(format(digest(self)), collapse = ""),
    copy = function(self) {
      out <- new_instance(unwrap_cls(cls))
      assign(".hash", list2env(as.list(state(self)), parent = emptyenv()), envir = out)
      out
    },
    name = py_property(function(self) name),
    digest_size = py_property(function(self) as.integer(state(self)$params[[1L]])),
    block_size = py_property(function(self) block),
    MAX_DIGEST_SIZE = most, MAX_KEY_SIZE = most, SALT_SIZE = salt_size, PERSON_SIZE = salt_size
  ))
  assign("module", "_blake2", envir = unwrap_cls(cls))
  cls
}

# ---- zlib --------------------------------------------------------------------

zlib_constants <- list(
  Z_NO_COMPRESSION = 0L, Z_BEST_SPEED = 1L, Z_BEST_COMPRESSION = 9L, Z_DEFAULT_COMPRESSION = -1L,
  Z_DEFAULT_STRATEGY = 0L, Z_FILTERED = 1L, Z_HUFFMAN_ONLY = 2L, Z_RLE = 3L, Z_FIXED = 4L,
  Z_NO_FLUSH = 0L, Z_PARTIAL_FLUSH = 1L, Z_SYNC_FLUSH = 2L, Z_FULL_FLUSH = 3L, Z_FINISH = 4L, Z_BLOCK = 5L,
  Z_TREES = 6L, DEFLATED = 8L, MAX_WBITS = 15L, DEF_MEM_LEVEL = 8L, DEF_BUF_SIZE = 16384L
)

checksum <- function(data, start, adler) {
  start <- as.double(as_bigz_exact(start) %% gmp::as.bigz("4294967296"))
  as_py_int(.Call(ffi_checksum, need_bytes_like(data), start, adler))
}

# An `int` from a double that holds a whole number.
as_py_int <- function(x) if (abs(x) <= .Machine$integer.max) as.integer(x) else gmp::as.bigz(x)

build_zlib_module <- function() {
  error_class <- py_class("error", list(make_builtin_exc_class("Exception")))
  assign("module", "zlib", envir = unwrap_cls(error_class))
  codes <- c(
    `-2` = "inconsistent stream state", `-3` = "invalid input data", `-5` = "incomplete or truncated stream",
    `-6` = "library version mismatch"
  )
  fail <- function(status, doing, message = "") {
    if (!nzchar(message)) message <- unname(codes[as.character(status)])
    py_raise(error_class(sprintf("Error %d %s%s", status, doing, if (is.na(message)) "" else paste0(": ", message))))
  }
  open_stream <- function(inflating, level = -1L, wbits = 15L, mem_level = 8L, strategy = 0L, dict = NULL) {
    stream <- .Call(
      ffi_zlib_open, inflating, as.integer(level), as.integer(wbits), as.integer(mem_level), as.integer(strategy), dict
    )
    if (is.integer(stream)) {
      if (stream == -2L) py_raise("ValueError", "Invalid initialization option")
      fail(stream, if (inflating) "while creating decompression object" else "while creating compression object")
    }
    stream
  }
  run <- function(stream, bytes, flush = 0L, limit = 0, dict = NULL) {
    stats::setNames(
      .Call(ffi_zlib_run, stream, bytes, as.integer(flush), as.double(limit), dict), c("status", "out", "used", "message")
    )
  }
  dictionary <- function(zdict) if (!is.null(zdict)) need_bytes_like(zdict)
  size_limit <- function(value, name) {
    value <- as.double(index_value(value))
    if (value < 0) py_raise("ValueError", sprintf("%s must be non-negative", name))
    value
  }

  compress <- function(data, level = -1L, wbits = 15L) {
    bytes <- need_bytes_like(data)
    level <- as.integer(level)
    if (level < -1L || level > 9L) py_raise(error_class("Bad compression level"))
    run(open_stream(FALSE, level, wbits), bytes, 4L)$out
  }
  decompress <- function(data, wbits = 15L, bufsize = 16384L) {
    bytes <- need_bytes_like(data)
    got <- run(open_stream(TRUE, wbits = wbits), bytes)
    if (got$status == 1L) return(got$out)
    if (got$status %in% c(0L, -5L)) fail(-5L, "while decompressing data")
    if (got$status == 2L) fail(2L, "while decompressing data", "need dictionary")
    fail(got$status, "while decompressing data", got$message)
  }

  state <- function(self) .subset2(self, ".zlib")
  with_state <- function(cls, ...) {
    self <- new_instance(unwrap_cls(cls))
    assign(".zlib", list2env(list(...), parent = emptyenv()), envir = self)
    self
  }
  compressor <- py_class("Compress", list(), list(
    compress = function(self, data) {
      got <- run(state(self)$stream, need_bytes_like(data))
      if (got$status == -2L) fail(-2L, "while compressing data")
      got$out
    },
    flush = function(self, mode = 4L) {
      if (mode == 0L) return(raw())
      got <- run(state(self)$stream, raw(), mode)
      if (got$status == -2L) fail(-2L, "while flushing")
      got$out
    },
    copy = function(self) with_state(compressor, stream = .Call(ffi_zlib_copy, state(self)$stream))
  ))
  decompressor <- py_class("Decompress", list(), list(
    decompress = function(self, data, max_length = 0L) {
      st <- state(self)
      bytes <- need_bytes_like(data)
      limit <- size_limit(max_length, "max_length")
      if (st$eof) {
        st$unused <- c(st$unused, bytes)
        return(raw())
      }
      got <- run(st$stream, bytes, limit = limit, dict = st$dict)
      left <- bytes[seq_len(length(bytes) - got$used) + got$used]
      st$tail <- raw()
      if (got$status == 1L) {
        st$eof <- TRUE
        st$unused <- c(st$unused, left)
      } else if (got$status %in% c(0L, -5L)) {
        st$tail <- left
      } else if (got$status == 2L) {
        fail(2L, "while decompressing data", "need dictionary")
      } else {
        fail(got$status, "while decompressing data", got$message)
      }
      got$out
    },
    flush = function(self, length = 16384L) {
      if (size_limit(length, "length") == 0) py_raise("ValueError", "length must be greater than zero")
      st <- state(self)
      if (st$eof || base::length(st$tail) == 0L) return(raw())
      decompress_all <- py_getattr(self, "decompress")
      decompress_all(st$tail)
    },
    copy = function(self) {
      st <- state(self)
      with_state(
        decompressor, stream = .Call(ffi_zlib_copy, st$stream), dict = st$dict, eof = st$eof, unused = st$unused, tail = st$tail
      )
    },
    eof = py_property(function(self) state(self)$eof),
    unused_data = py_property(function(self) state(self)$unused),
    unconsumed_tail = py_property(function(self) state(self)$tail)
  ))
  # The reader of `gzip` and `zipfile` files, which keeps the input it could not
  # use yet.
  streaming <- py_class("_ZlibDecompressor", list(), list(
    `__init__` = function(self, wbits = 15L, zdict = NULL) {
      dict <- dictionary(zdict)
      st <- list(
        stream = open_stream(TRUE, wbits = wbits, dict = dict), dict = dict, eof = FALSE, unused = raw(), input = raw(),
        needs = TRUE
      )
      assign(".zlib", list2env(st, parent = emptyenv()), envir = self)
      py_none()
    },
    decompress = function(self, data, max_length = -1L) {
      st <- state(self)
      if (st$eof) py_raise("EOFError", "End of stream already reached")
      bytes <- c(st$input, need_bytes_like(data))
      if (max_length == 0L) {
        st$input <- bytes
        st$needs <- length(bytes) == 0L
        return(raw())
      }
      got <- run(st$stream, bytes, limit = max(0, max_length), dict = st$dict)
      left <- bytes[seq_len(length(bytes) - got$used) + got$used]
      if (!(got$status %in% c(0L, 1L, -5L))) fail(got$status, "while decompressing data", got$message)
      if (got$status == 1L) {
        st$eof <- TRUE
        st$unused <- left
        st$input <- raw()
        st$needs <- FALSE
      } else {
        st$input <- left
        # More output may be waiting when the limit was reached.
        st$needs <- length(left) == 0L && (max_length < 0L || length(got$out) < max_length)
      }
      got$out
    },
    eof = py_property(function(self) state(self)$eof),
    needs_input = py_property(function(self) state(self)$needs),
    unused_data = py_property(function(self) state(self)$unused)
  ))
  module_from_list(c(zlib_constants, list(
    error = error_class,
    ZLIB_VERSION = "1.3.1",
    ZLIB_RUNTIME_VERSION = "1.3.1",
    compress = compress,
    decompress = decompress,
    crc32 = function(data, value = 0L) checksum(data, value, FALSE),
    adler32 = function(data, value = 1L) checksum(data, value, TRUE),
    compressobj = function(level = -1L, method = 8L, wbits = 15L, memLevel = 8L, strategy = 0L, zdict = NULL) {
      with_state(compressor, stream = open_stream(FALSE, level, wbits, memLevel, strategy, dictionary(zdict)))
    },
    decompressobj = function(wbits = 15L, zdict = NULL) {
      dict <- dictionary(zdict)
      with_state(
        decompressor, stream = open_stream(TRUE, wbits = wbits, dict = dict), dict = dict, eof = FALSE, unused = raw(),
        tail = raw()
      )
    },
    `_ZlibDecompressor` = streaming
  )))
}
