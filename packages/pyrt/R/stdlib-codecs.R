# The `codecs` module, codecs that packages register, and Punycode.

# ---- Registered codecs ------------------------------------------------------

codec_registry <- new.env(parent = emptyenv())
codec_registry$searches <- list()
codec_registry$found <- list()

# The `CodecInfo` of a codec that a registered search function knows, or `NULL`.
registered_codec <- function(encoding) {
  name <- gsub("[- ]", "_", tolower(encoding))
  if (!is.null(codec_registry$found[[name]])) return(codec_registry$found[[name]])
  for (search in codec_registry$searches) {
    info <- search(name)
    if (is.null(info)) next
    if (!inherits(data_of(info), "pyrt_tuple") || py_len(info) != 4L) {
      py_raise("TypeError", "codec search functions must return 4-tuples")
    }
    codec_registry$found[[name]] <- info
    return(info)
  }
  NULL
}

registered_convert <- function(encoding, way, x, errors) {
  info <- registered_codec(encoding)
  if (is.null(info)) unknown_codec(encoding)
  coerce_items(coerce_items(info)[[if (way == "encode") 1L else 2L]](x, errors))[[1L]]
}

# ---- Punycode (RFC 3492) ----------------------------------------------------

punycode_digits <- strsplit("abcdefghijklmnopqrstuvwxyz0123456789", "")[[1L]]

punycode_adapt <- function(delta, first, count) {
  delta <- if (first) delta %/% 700 else delta %/% 2
  delta <- delta + delta %/% count
  divisions <- 0
  while (delta > 455) {
    delta <- delta %/% 35
    divisions <- divisions + 36
  }
  divisions + (36 * delta) %/% (delta + 38)
}

punycode_threshold <- function(k, bias) min(max(36 * (k + 1) - bias, 1), 26)

punycode_encode <- function(s) {
  points <- utf8ToInt(s)
  out <- intToUtf8(points[points < 128L], multiple = TRUE)
  done <- length(out)
  if (done > 0L) out <- c(out, "-")
  first <- TRUE
  delta <- 0
  bias <- 72
  current <- 128
  for (point in sort(unique(points[points >= 128L]))) {
    delta <- delta + (point - current) * (done + 1)
    for (other in points) {
      if (other < point) delta <- delta + 1
      if (other != point) next
      rest <- delta
      k <- 0
      repeat {
        limit <- punycode_threshold(k, bias)
        if (rest < limit) break
        out <- c(out, punycode_digits[[limit + (rest - limit) %% (36 - limit) + 1]])
        rest <- (rest - limit) %/% (36 - limit)
        k <- k + 1
      }
      out <- c(out, punycode_digits[[rest + 1]])
      done <- done + 1L
      bias <- punycode_adapt(delta, first, done)
      first <- FALSE
      delta <- 0
    }
    delta <- delta + 1
    current <- point + 1
  }
  charToRaw(paste(out, collapse = ""))
}

punycode_decode <- function(x, errors) {
  if (!errors %in% c("strict", "replace", "ignore")) {
    py_raise("UnicodeError", sprintf("Unsupported error handling: %s", errors))
  }
  hyphens <- which(x == as.raw(0x2dL))
  offset <- if (length(hyphens) > 0L) hyphens[[length(hyphens)]] else 0L
  points <- if (offset > 1L) utf8ToInt(ascii_decode(x[seq_len(offset - 1L)], errors)) else integer()
  digits <- as.integer(bytes_upper(x[seq_len(length(x) - offset) + offset]))
  failure <- function(at, reason) decode_failure("punycode", x, list(start = offset + at, size = 1L, reason = reason))

  char <- 128
  position <- -1
  bias <- 72
  i <- 1L
  while (i <= length(digits)) {
    first <- i == 1L
    delta <- 0
    weight <- 1
    k <- 0
    repeat {
      if (i > length(digits)) {
        if (errors == "strict") failure(i, "incomplete punycode string")
        return(intToUtf8(points))
      }
      byte <- digits[[i]]
      digit <- if (byte >= 65L && byte <= 90L) byte - 65 else if (byte >= 48L && byte <= 57L) byte - 22 else NA
      if (is.na(digit)) {
        if (errors == "strict") failure(i, sprintf("Invalid extended code point '%d'", byte))
        return(intToUtf8(points))
      }
      i <- i + 1L
      limit <- punycode_threshold(k, bias)
      delta <- delta + digit * weight
      if (delta > 2^50) refuse_unsupported("Punycode with a number this large")
      if (digit < limit) break
      weight <- weight * (36 - limit)
      k <- k + 1
    }
    position <- position + delta + 1
    char <- char + position %/% (length(points) + 1)
    if (char > 0x10ffff) {
      if (errors == "strict") {
        failure(position, sprintf("Invalid character U+%s", tolower(as.character(gmp::as.bigz(char), b = 16L))))
      }
      char <- 63
    }
    position <- position %% (length(points) + 1)
    points <- append(points, as.integer(char), after = position)
    bias <- punycode_adapt(delta, first, length(points))
  }
  points_text(points)
}

# ---- The module -------------------------------------------------------------

# What follows the first `n` characters or bytes of `x`.
data_after <- function(x, n) if (is.raw(x)) x[seq_len(length(x) - n) + n] else substring(x, n + 1L)

codec_base_classes <- function() {
  missing_method <- function(self, input, errors = "strict") py_raise("NotImplementedError")
  codec <- py_class("Codec", list(), list(encode = missing_method, decode = missing_method))

  nothing <- function(self, ...) py_none()
  incremental <- function(name, buffer, state, method) {
    py_class(name, list(), c(
      list(
        `__init__` = function(self, errors = "strict") {
          py_setattr(self, "errors", errors)
          if (!is.null(buffer)) py_setattr(self, "buffer", buffer)
          py_none()
        },
        reset = nothing,
        getstate = function(self) state,
        setstate = function(self, state) py_none()
      ),
      stats::setNames(list(function(self, input, final = FALSE) py_raise("NotImplementedError")), method)
    ))
  }
  buffered <- function(name, base, empty, method, pack, unpack) {
    inner <- paste0("_buffer_", method)
    convert <- function(self, input, final = FALSE) {
      data <- py_add(py_getattr(self, "buffer"), input)
      parts <- coerce_items(py_getattr(self, inner)(data, py_getattr(self, "errors"), final))
      py_setattr(self, "buffer", data_after(data_of(data), as.integer(data_of(parts[[2L]]))))
      parts[[1L]]
    }
    py_class(name, list(base), c(
      list(
        `__init__` = function(self, errors = "strict") {
          py_setattr(self, "errors", errors)
          py_setattr(self, "buffer", empty)
          py_none()
        },
        reset = function(self) {
          py_setattr(self, "buffer", empty)
          py_none()
        },
        getstate = function(self) pack(py_getattr(self, "buffer")),
        setstate = function(self, state) {
          py_setattr(self, "buffer", unpack(state))
          py_none()
        }
      ),
      stats::setNames(
        list(convert, function(self, input, errors, final) py_raise("NotImplementedError")), c(method, inner)
      )
    ))
  }
  encoder <- incremental("IncrementalEncoder", "", 0L, "encode")
  decoder <- incremental("IncrementalDecoder", NULL, py_tuple(list(raw(), 0L)), "decode")

  list(
    Codec = codec,
    IncrementalEncoder = encoder,
    IncrementalDecoder = decoder,
    BufferedIncrementalEncoder = buffered(
      "BufferedIncrementalEncoder", encoder, "", "encode",
      pack = function(buffer) if (py_bool(buffer)) buffer else 0L,
      unpack = function(state) if (py_bool(state)) state else ""
    ),
    BufferedIncrementalDecoder = buffered(
      "BufferedIncrementalDecoder", decoder, raw(), "decode",
      pack = function(buffer) py_tuple(list(buffer, 0L)),
      unpack = function(state) coerce_items(state)[[1L]]
    ),
    StreamWriter = stream_writer_class(codec),
    StreamReader = stream_reader_class(codec)
  )
}

stream_members <- list(
  `__getattr__` = function(self, name) {
    if (name == "stream") py_raise("AttributeError", "stream")
    py_getattr(py_getattr(self, "stream"), name)
  },
  `__enter__` = function(self) self,
  `__exit__` = function(self, type, value, tb) {
    py_getattr(py_getattr(self, "stream"), "close")()
    py_none()
  }
)

stream_writer_class <- function(codec) {
  py_class("StreamWriter", list(codec), c(stream_members, list(
    `__init__` = function(self, stream, errors = "strict") {
      py_setattr(self, "stream", stream)
      py_setattr(self, "errors", errors)
      py_none()
    },
    write = function(self, object) {
      parts <- coerce_items(py_getattr(self, "encode")(object, py_getattr(self, "errors")))
      py_getattr(py_getattr(self, "stream"), "write")(parts[[1L]])
      py_none()
    },
    writelines = function(self, list) {
      py_getattr(self, "write")(paste(vapply(py_collect(list), data_of, character(1)), collapse = ""))
    },
    reset = function(self) py_none(),
    seek = function(self, offset, whence = 0L) {
      py_getattr(py_getattr(self, "stream"), "seek")(offset, whence)
      if (whence == 0L && offset == 0L) py_getattr(self, "reset")()
      py_none()
    }
  )))
}

stream_reader_class <- function(codec) {
  # Decodes more of the stream. Is there more to come?
  fill <- function(self, size) {
    read <- py_getattr(py_getattr(self, "stream"), "read")
    fresh <- if (size < 0L) read() else read(size)
    data <- c(py_getattr(self, "bytebuffer"), data_of(fresh))
    if (length(data) == 0L) return(FALSE)
    parts <- coerce_items(py_getattr(self, "decode")(data, py_getattr(self, "errors")))
    py_setattr(self, "bytebuffer", data_after(data, as.integer(parts[[2L]])))
    py_setattr(self, "charbuffer", paste0(py_getattr(self, "charbuffer"), data_of(parts[[1L]])))
    length(data_of(fresh)) > 0L
  }
  take <- function(self, count) {
    text <- py_getattr(self, "charbuffer")
    py_setattr(self, "charbuffer", substring(text, count + 1L))
    substr(text, 1L, count)
  }
  lines_of <- function(text, keepends) py_str_method(text, "splitlines")(keepends)

  py_class("StreamReader", list(codec), c(stream_members, list(
    `__init__` = function(self, stream, errors = "strict") {
      py_setattr(self, "stream", stream)
      py_setattr(self, "errors", errors)
      py_getattr(self, "reset")()
    },
    read = function(self, size = -1L, chars = -1L) {
      if (chars < 0L) chars <- size
      while (chars < 0L || nchar(py_getattr(self, "charbuffer")) < chars) {
        if (!fill(self, size)) break
      }
      take(self, if (chars < 0L) nchar(py_getattr(self, "charbuffer")) else chars)
    },
    readline = function(self, size = NULL, keepends = TRUE) {
      if (!is.null(size)) refuse_unsupported("a size for `readline()` of a codecs.StreamReader")
      # A line is whole once other text follows it.
      repeat {
        lines <- py_collect(lines_of(py_getattr(self, "charbuffer"), TRUE))
        if (length(lines) > 1L || !fill(self, 72L)) break
      }
      lines <- py_collect(lines_of(py_getattr(self, "charbuffer"), TRUE))
      if (length(lines) == 0L) return("")
      line <- take(self, nchar(lines[[1L]]))
      if (py_bool(keepends)) line else py_collect(lines_of(line, FALSE))[[1L]]
    },
    readlines = function(self, sizehint = NULL, keepends = TRUE) lines_of(py_getattr(self, "read")(), keepends),
    reset = function(self) {
      py_setattr(self, "bytebuffer", raw())
      py_setattr(self, "charbuffer", "")
      py_none()
    },
    seek = function(self, offset, whence = 0L) {
      py_getattr(py_getattr(self, "stream"), "seek")(offset, whence)
      py_getattr(self, "reset")()
    },
    `__iter__` = function(self) self,
    `__next__` = function(self) {
      line <- py_getattr(self, "readline")()
      if (!nzchar(line)) py_raise("StopIteration")
      line
    }
  )))
}

# How many bytes of `x` a decoder can use when more may follow.
whole_bytes <- function(x, codec, errors) {
  if (codec != "utf-8") return(length(x))
  from <- 1L
  while (!is.null(bad <- utf8_first_error(x, from))) {
    if (bad$reason == "unexpected end of data") return(bad$start - 1L)
    if (errors == "strict") return(length(x))
    from <- bad$start + bad$size
  }
  length(x)
}

build_codecs_module <- function() {
  bases <- codec_base_classes()
  info_class <- py_class("CodecInfo", list(py_builtin("tuple")), list(
    `_is_text_encoding` = TRUE,
    `__new__` = function(cls, encode, decode, streamreader = NULL, streamwriter = NULL, incrementalencoder = NULL,
                         incrementaldecoder = NULL, name = NULL, `_is_text_encoding` = NULL) {
      self <- wrap_data(cls, py_tuple(list(encode, decode, streamreader, streamwriter)))
      fields <- list(
        name = name, encode = encode, decode = decode, incrementalencoder = incrementalencoder,
        incrementaldecoder = incrementaldecoder, streamwriter = streamwriter, streamreader = streamreader
      )
      for (field in names(fields)) py_setattr(self, field, fields[[field]])
      self
    },
    `__init__` = function(self, ...) py_none()
  ))

  # The `CodecInfo` of a codec that `pyrt` has itself.
  own_info <- function(codec) {
    encode <- function(input, errors = "strict") {
      py_tuple(list(str_encode(data_of(input), codec, if (is.null(errors)) "strict" else errors), py_len(input)))
    }
    decode <- function(input, errors = "strict") {
      bytes <- if (is.character(input) && grepl("escape$", codec)) str_encode(input) else bytes_of(input)
      py_tuple(list(bytes_decode(bytes, codec, if (is.null(errors)) "strict" else errors), py_len(input)))
    }
    incremental_encoder <- NULL
    incremental_decoder <- NULL
    reader <- NULL
    writer <- NULL
    # Codecs with a byte order mark keep state between calls.
    if (!codec %in% c("utf-8-sig", "utf-16", "utf-16-le", "utf-16-be", "punycode")) {
      incremental_encoder <- py_class("IncrementalEncoder", list(bases$IncrementalEncoder), list(
        encode = function(self, input, final = FALSE) str_encode(data_of(input), codec, py_getattr(self, "errors"))
      ))
      partial_decode <- function(input, errors = "strict", final = FALSE) {
        input <- bytes_of(input)
        used <- if (py_bool(final)) length(input) else whole_bytes(input, codec, errors)
        py_tuple(list(bytes_decode(input[seq_len(used)], codec, errors), used))
      }
      incremental_decoder <- py_class("IncrementalDecoder", list(bases$BufferedIncrementalDecoder), list(
        `_buffer_decode` = function(self, input, errors, final) partial_decode(input, errors, final)
      ))
      stream_methods <- list(
        encode = function(self, input, errors = "strict") encode(input, errors),
        decode = function(self, input, errors = "strict") partial_decode(input, errors)
      )
      reader <- py_class("StreamReader", list(bases$StreamReader), stream_methods)
      writer <- py_class("StreamWriter", list(bases$StreamWriter), stream_methods)
    }
    info_class(
      name = if (codec == "latin-1") "iso8859-1" else codec, encode = encode, decode = decode,
      incrementalencoder = incremental_encoder, incrementaldecoder = incremental_decoder,
      streamreader = reader, streamwriter = writer
    )
  }
  own_infos <- new.env(parent = emptyenv())

  lookup <- function(encoding) {
    encoding <- data_of(encoding)
    codec <- known_codec(encoding)
    if (is.null(codec)) {
      info <- registered_codec(encoding)
      if (is.null(info)) unknown_codec(encoding)
      return(info)
    }
    if (is.null(own_infos[[codec]])) assign(codec, own_info(codec), envir = own_infos)
    own_infos[[codec]]
  }
  part <- function(name) {
    function(encoding) {
      value <- py_getattr(lookup(encoding), name)
      if (!is.null(value)) return(value)
      if (!is.null(known_codec(data_of(encoding)))) refuse_unsupported(sprintf("the %s of %s", name, py_repr(encoding)))
      if (startsWith(name, "incremental")) py_raise("LookupError", encoding)
      value
    }
  }

  make_mod_env(
    Codec = bases$Codec,
    CodecInfo = info_class,
    IncrementalEncoder = bases$IncrementalEncoder,
    IncrementalDecoder = bases$IncrementalDecoder,
    BufferedIncrementalEncoder = bases$BufferedIncrementalEncoder,
    BufferedIncrementalDecoder = bases$BufferedIncrementalDecoder,
    StreamWriter = bases$StreamWriter,
    StreamReader = bases$StreamReader,
    lookup = lookup,
    # The file is binary, so line ends stay as they are.
    open = function(filename, mode = "r", encoding = NULL, errors = "strict", buffering = -1L) {
      if (is.null(encoding)) return(py_builtin_open(filename, mode, buffering))
      py_builtin_open(filename, gsub("b", "", mode, fixed = TRUE), encoding = encoding, errors = errors, newline = "")
    },
    register = function(search_function) {
      if (!py_builtin("callable")(search_function)) py_raise("TypeError", "argument must be callable")
      codec_registry$searches <- c(codec_registry$searches, list(search_function))
      py_none()
    },
    unregister = function(search_function) {
      same <- vapply(codec_registry$searches, function(f) py_is(f, search_function), logical(1))
      if (any(same)) {
        codec_registry$searches <- codec_registry$searches[-which(same)[[1L]]]
        codec_registry$found <- list()
      }
      py_none()
    },
    encode = structure(function(obj, encoding = "utf-8", errors = "strict") {
      coerce_items(coerce_items(lookup(encoding))[[1L]](obj, errors))[[1L]]
    }, `__name__` = "encode", `__module__` = "_codecs"),
    decode = function(obj, encoding = "utf-8", errors = "strict") {
      coerce_items(coerce_items(lookup(encoding))[[2L]](obj, errors))[[1L]]
    },
    getencoder = part("encode"),
    getdecoder = part("decode"),
    getincrementalencoder = part("incrementalencoder"),
    getincrementaldecoder = part("incrementaldecoder"),
    getreader = part("streamreader"),
    getwriter = part("streamwriter"),
    BOM_UTF8 = codec_boms[["utf-8"]],
    BOM_UTF16_LE = codec_boms$le,
    BOM_UTF16_BE = codec_boms$be,
    BOM_LE = codec_boms$le,
    BOM_BE = codec_boms$be,
    BOM_UTF32_LE = c(codec_boms$le, raw(2L)),
    BOM_UTF32_BE = c(raw(2L), codec_boms$be),
    BOM = codec_boms$le,
    BOM_UTF16 = codec_boms$le
  )
}
