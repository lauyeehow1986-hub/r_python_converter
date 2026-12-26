# `bytes`, `bytearray` and `memoryview`.
#
# Python `bytes` are raw vectors. A `bytearray` is an environment that holds a
# raw vector in `.bytes`, so that every name for it sees a change. A
# `memoryview` holds its owner and the positions it shows, and reads and writes
# the owner's bytes.

# ---- Bytes of a bytes-like object -------------------------------------------

is_bytearray <- function(x) inherits(x, "pyrt_bytearray")
is_memoryview <- function(x) inherits(x, "pyrt_memoryview")

# Raw vector behind `bytes`, `bytearray`, `memoryview` or an instance of a class
# that derives from them. `NULL` for any other value.
bytes_of <- function(x) {
  x <- data_of(x)
  if (is_bytes(x)) return(x)
  if (is_bytearray(x)) return(.subset2(x, ".bytes"))
  if (is_memoryview(x)) return(view_bytes(x))
  NULL
}

need_bytes_like <- function(x, message = "a bytes-like object is required, not '%s'") {
  bytes <- bytes_of(x)
  if (is.null(bytes)) py_raise("TypeError", sprintf(message, type_label(x)))
  bytes
}

# One item of a bytes object, as a raw value.
byte_value <- function(x, message = "byte must be in range(0, 256)") {
  x <- index_value(x)
  if (x < 0L || x > 255L) py_raise("ValueError", message)
  as.raw(as.integer(x))
}

# The integer behind `x`, or `TypeError`.
index_value <- function(x) {
  if (inherits(x, "pyrt_instance")) {
    method <- if (!has_data(x)) special_method(x, "__index__")
    x <- if (is.null(method)) data_of(x) else method()
  }
  if (is_int_like(x) || (is.logical(x) && length(x) == 1L)) return(x)
  py_raise("TypeError", sprintf("'%s' object cannot be interpreted as an integer", type_label(x)))
}

bytes_from_items <- function(items, message = "byte must be in range(0, 256)") {
  if (length(items) == 0L) return(raw())
  plain <- all(vapply(items, function(z) is.integer(z) && length(z) == 1L, logical(1)))
  vals <- if (plain) unlist(items)
  if (plain && all(vals >= 0L & vals <= 255L)) return(as.raw(vals))
  as.raw(unlist(lapply(items, byte_value, message = message)))
}

# `bytes(x)` and `bytearray(x)` as a raw vector.
bytes_from <- function(x, encoding, errors, type_name) {
  if (is.character(data_of(x))) {
    if (is.null(encoding)) py_raise("TypeError", "string argument without an encoding")
    return(str_encode(data_of(x), data_of(encoding), if (is.null(errors)) "strict" else data_of(errors)))
  }
  if (!is.null(encoding)) py_raise("TypeError", "encoding without a string argument")
  if (!is.null(errors)) py_raise("TypeError", "errors without a string argument")
  if (inherits(x, "pyrt_instance")) {
    method <- user_method(x, "__bytes__")
    if (!is.null(method)) return(bytes_of(method(x)))
  }
  bytes <- bytes_of(x)
  if (!is.null(bytes)) return(bytes)
  count <- data_of(x)
  if (is_int_like(count) || (is.logical(count) && length(count) == 1L)) {
    if (count < 0L) py_raise("ValueError", "negative count")
    return(raw(as.integer(count)))
  }
  if (is.null(x) || is_num_scalar(count) || is.function(x)) {
    py_raise("TypeError", sprintf("cannot convert '%s' object to %s", type_label(x), type_name))
  }
  bytes_from_items(
    py_collect(x), sprintf("%s must be in range(0, 256)", if (type_name == "bytes") "bytes" else "byte")
  )
}

py_builtin_bytes <- function(source, encoding = NULL, errors = NULL) {
  if (missing(source)) return(raw())
  if (is_bytes(source) && is.null(encoding) && is.null(errors)) return(source)
  bytes_from(source, encoding, errors, "bytes")
}

hex_to_raw <- function(string) {
  string <- data_of(string)
  digits <- gsub("[[:space:]]", "", string)
  if (nchar(digits) %% 2L != 0L || grepl("[^0-9a-fA-F]", digits)) {
    py_raise("ValueError", "non-hexadecimal number found in fromhex() arg")
  }
  if (!nzchar(digits)) return(raw())
  starts <- seq_len(nchar(digits) %/% 2L) * 2L - 1L
  as.raw(strtoi(substring(digits, starts, starts + 1L), 16L))
}

bytes_maketrans <- function(frm, to) {
  frm <- need_bytes_like(frm)
  to <- need_bytes_like(to)
  if (length(frm) != length(to)) py_raise("ValueError", "maketrans arguments must have same length")
  table <- as.raw(0:255)
  table[as.integer(frm) + 1L] <- to
  table
}

fmt_py_bytes <- function(b, quote = if (any(b == 0x27) && !any(b == 0x22)) "\"" else "'",
                         escape_quote = quote == "'") {
  if (length(b) == 0L) return("b''")
  ints <- as.integer(b)
  chars <- sprintf("\\x%02x", ints)
  plain <- ints >= 0x20L & ints <= 0x7eL
  chars[plain] <- rawToChar(b[plain], multiple = TRUE)
  chars[ints == 0x5cL] <- "\\\\"
  if (escape_quote) chars[ints == 0x27L] <- "\\'"
  chars[ints == 0x0aL] <- "\\n"
  chars[ints == 0x0dL] <- "\\r"
  chars[ints == 0x09L] <- "\\t"
  paste0("b", quote, paste(chars, collapse = ""), quote)
}

# ---- Methods of `bytes` and `bytearray` -------------------------------------

bytes_space <- as.raw(c(9:13, 32L))

# Non-overlapping 0-based positions of `sub` in `x`.
bytes_find_all <- function(x, sub) {
  if (length(sub) == 0L) py_raise("ValueError", "empty separator")
  if (length(sub) == 1L) return(which(x == sub) - 1L)
  if (length(sub) > length(x)) return(integer())
  grepRaw(sub, x, fixed = TRUE, all = TRUE) - 1L
}

bytes_find <- function(x, sub) {
  if (length(sub) == 0L) return(0L)
  if (length(sub) > length(x)) return(-1L)
  hit <- grepRaw(sub, x, fixed = TRUE)
  if (length(hit) == 0L) -1L else hit[[1L]] - 1L
}

bytes_find_last <- function(x, sub) {
  if (length(sub) == 0L) return(length(x))
  hit <- bytes_find(rev(x), rev(sub))
  if (hit < 0L) -1L else length(x) - hit - length(sub)
}

# `n` bytes of `x` after the first `start`.
bytes_mid <- function(x, start, n) x[seq_len(n) + start]

bytes_split <- function(x, sep, maxsplit) {
  if (!is.null(sep)) {
    hits <- bytes_find_all(x, sep)
    if (maxsplit >= 0L) hits <- utils::head(hits, maxsplit)
    starts <- c(0L, hits + length(sep))
    return(Map(function(s, e) bytes_mid(x, s, e - s), starts, c(hits, length(x))))
  }
  runs <- rle(x %in% bytes_space)
  ends <- cumsum(runs$lengths)[!runs$values]
  starts <- ends - runs$lengths[!runs$values]
  if (maxsplit >= 0L && length(starts) > maxsplit + 1L) {
    starts <- starts[seq_len(maxsplit + 1L)]
    ends <- ends[seq_len(maxsplit + 1L)]
  }
  if (maxsplit >= 0L && length(starts) == maxsplit + 1L) ends[[length(ends)]] <- length(x)
  Map(function(s, e) bytes_mid(x, s, e - s), starts, ends)
}

is_upper_byte <- function(x) x >= as.raw(65L) & x <= as.raw(90L)
is_lower_byte <- function(x) x >= as.raw(97L) & x <= as.raw(122L)

flip_case <- function(x, which) {
  x[which] <- xor(x[which], as.raw(32L))
  x
}

bytes_upper <- function(x) flip_case(x, is_lower_byte(x))
bytes_lower <- function(x) flip_case(x, is_upper_byte(x))

bytes_title <- function(x) {
  letter <- is_upper_byte(x) | is_lower_byte(x)
  starts <- letter & !c(FALSE, letter[-length(letter)])[seq_along(letter)]
  flip_case(x, (starts & is_lower_byte(x)) | (!starts & is_upper_byte(x)))
}

bytes_hex <- function(x, sep = NULL, bytes_per_sep = 1L) {
  digits <- format(x)
  if (is.null(sep) || length(x) == 0L) return(paste(digits, collapse = ""))
  sep <- data_of(sep)
  if (is_bytes(sep)) sep <- rawToChar(sep)
  if (!is.character(sep) || nchar(sep) != 1L) py_raise("ValueError", "sep must be length 1.")
  size <- abs(as.integer(bytes_per_sep))
  if (size == 0L) return(paste(digits, collapse = ""))
  n <- length(x)
  group <- if (bytes_per_sep > 0L) (seq_len(n) - 1L + (-n) %% size) %/% size else (seq_len(n) - 1L) %/% size
  paste(tapply(digits, group, paste, collapse = ""), collapse = sep)
}

bytes_expandtabs <- function(x, tabsize) {
  out <- list()
  column <- 0L
  for (i in seq_along(x)) {
    byte <- x[[i]]
    if (byte == 9L) {
      pad <- if (tabsize > 0L) tabsize - column %% tabsize else 0L
      out[[i]] <- rep(as.raw(32L), pad)
      column <- column + pad
    } else {
      out[[i]] <- byte
      column <- if (byte == 10L || byte == 13L) 0L else column + 1L
    }
  }
  joined_bytes(out)
}

joined_bytes <- function(pieces) {
  out <- unlist(pieces)
  if (is.null(out)) raw() else out
}

bytes_join <- function(x, iterable) {
  items <- py_collect(iterable)
  pieces <- vector("list", 2L * length(items))
  for (i in seq_along(items)) {
    piece <- bytes_of(items[[i]])
    if (is.null(piece)) {
      py_raise("TypeError", sprintf(
        "sequence item %d: expected a bytes-like object, %s found", i - 1L, type_label(items[[i]])
      ))
    }
    if (i > 1L) pieces[[2L * i - 1L]] <- x
    pieces[[2L * i]] <- piece
  }
  joined_bytes(pieces)
}

bytes_method_names <- c(
  "capitalize", "center", "count", "decode", "endswith", "expandtabs", "find", "hex", "index", "isalnum",
  "isalpha", "isascii", "isdigit", "islower", "isspace", "istitle", "isupper", "join", "ljust", "lower",
  "lstrip", "partition", "removeprefix", "removesuffix", "replace", "rfind", "rindex", "rjust", "rpartition",
  "rsplit", "rstrip", "split", "splitlines", "startswith", "strip", "swapcase", "title", "translate", "upper",
  "zfill"
)

# Method `attr` of `bytes`, or `NULL`. `x` is a raw vector, or a `bytearray`,
# whose methods return `bytearray` objects.
bytes_attr <- function(x, attr) {
  if (!(attr %in% bytes_method_names)) return(NULL)
  wrap <- if (is_bytearray(x)) new_bytearray else identity
  x <- bytes_of(x)
  wrap_all <- function(pieces) lapply(unname(pieces), wrap)
  # What `find()`, `index()` and `count()` look for: a byte or some bytes.
  needle <- function(sub) {
    bytes <- bytes_of(sub)
    if (!is.null(bytes)) return(bytes)
    if (is_int_like(data_of(sub)) || is.logical(sub)) return(byte_value(sub))
    py_raise("TypeError", sprintf("argument should be integer or bytes-like object, not '%s'", type_label(sub)))
  }
  # `x[start:end]` with its offset, or `NULL` when `start` lies after `end`.
  window <- function(start, end) {
    n <- length(x)
    bound <- function(i, default) {
      if (is.null(i)) return(default)
      i <- as_index(i, "slice indices")
      if (i < 0L) max(0L, n + i) else i
    }
    s <- bound(start, 0L)
    e <- min(n, bound(end, n))
    if (s > e) NULL else list(offset = s, bytes = if (s == 0L && e == n) x else bytes_mid(x, s, e - s))
  }
  locate <- function(finder, sub, start, end) {
    sub <- needle(sub)
    part <- window(start, end)
    hit <- if (is.null(part)) -1L else finder(part$bytes, sub)
    if (hit < 0L) -1L else hit + part$offset
  }
  locate_or_fail <- function(...) {
    hit <- locate(...)
    if (hit < 0L) py_raise("ValueError", "subsection not found")
    hit
  }
  affix_test <- function(name, at) {
    function(prefix, start = NULL, end = NULL) {
      prefix <- data_of(prefix)
      options <- if (inherits(prefix, "pyrt_tuple")) prefix$items else list(prefix)
      part <- window(start, end)
      for (option in options) {
        bytes <- need_bytes_like(
          option, paste(name, "first arg must be bytes or a tuple of bytes, not %s")
        )
        n <- length(bytes)
        if (!is.null(part) && n <= length(part$bytes) && identical(at(part$bytes, n), bytes)) return(TRUE)
      }
      FALSE
    }
  }
  strip <- function(drop, left, right) {
    drop <- if (is.null(drop)) bytes_space else need_bytes_like(drop)
    keep <- which(!(x %in% drop))
    if (length(keep) == 0L) return(wrap(raw()))
    wrap(x[seq(if (left) keep[[1L]] else 1L, if (right) keep[[length(keep)]] else length(x))])
  }
  pad <- function(width, fillchar, name, left_share) {
    fill <- need_bytes_like(
      fillchar, paste0(name, "() argument 2 must be a byte string of length 1, not %s")
    )
    if (length(fill) != 1L) {
      py_raise("TypeError", sprintf(
        "%s() argument 2 must be a byte string of length 1, not a bytes object of length %d", name, length(fill)
      ))
    }
    total <- max(0L, as.integer(width) - length(x))
    left <- left_share(total, as.integer(width))
    wrap(c(rep(fill, left), x, rep(fill, total - left)))
  }
  separator <- function(sep) {
    sep <- need_bytes_like(sep)
    if (length(sep) == 0L) py_raise("ValueError", "empty separator")
    sep
  }
  split_at <- function(sep, hit) {
    list(x[seq_len(hit)], sep, bytes_mid(x, hit + length(sep), length(x) - hit - length(sep)))
  }
  all_in <- function(ranges) length(x) > 0L && all(as.integer(x) %in% ranges)
  switch(attr,
    decode = function(encoding = "utf-8", errors = "strict") bytes_decode(x, encoding, errors),
    hex = function(sep = NULL, bytes_per_sep = 1L) bytes_hex(x, sep, bytes_per_sep),
    startswith = affix_test("startswith", function(b, n) b[seq_len(n)]),
    endswith = affix_test("endswith", function(b, n) bytes_mid(b, length(b) - n, n)),
    strip = function(bytes = NULL) strip(bytes, TRUE, TRUE),
    lstrip = function(bytes = NULL) strip(bytes, TRUE, FALSE),
    rstrip = function(bytes = NULL) strip(bytes, FALSE, TRUE),
    find = function(sub, start = NULL, end = NULL) locate(bytes_find, sub, start, end),
    rfind = function(sub, start = NULL, end = NULL) locate(bytes_find_last, sub, start, end),
    index = function(sub, start = NULL, end = NULL) locate_or_fail(bytes_find, sub, start, end),
    rindex = function(sub, start = NULL, end = NULL) locate_or_fail(bytes_find_last, sub, start, end),
    count = function(sub, start = NULL, end = NULL) {
      sub <- needle(sub)
      part <- window(start, end)
      if (is.null(part)) return(0L)
      if (length(sub) == 0L) length(part$bytes) + 1L else length(bytes_find_all(part$bytes, sub))
    },
    replace = function(old, new, count = -1L) {
      old <- need_bytes_like(old)
      new <- need_bytes_like(new)
      hits <- if (length(old) > 0L) bytes_find_all(x, old) else seq.int(0L, length(x))
      if (count >= 0L) hits <- utils::head(hits, count)
      starts <- c(0L, hits + length(old))
      pieces <- Map(function(s, e) bytes_mid(x, s, e - s), starts, c(hits, length(x)))
      wrap(joined_bytes(c(pieces[1L], unlist(lapply(pieces[-1L], function(p) list(new, p)), recursive = FALSE))))
    },
    translate = function(table, delete = raw()) {
      delete <- need_bytes_like(delete)
      kept <- x[!(x %in% delete)]
      if (is.null(table)) return(wrap(kept))
      table <- need_bytes_like(table)
      if (length(table) != 256L) py_raise("ValueError", "translation table must be 256 characters long")
      wrap(table[as.integer(kept) + 1L])
    },
    isalpha = function() all_in(c(65:90, 97:122)),
    isdigit = function() all_in(48:57),
    isalnum = function() all_in(c(48:57, 65:90, 97:122)),
    isspace = function() all_in(as.integer(bytes_space)),
    isascii = function() all(x < as.raw(128L)),
    islower = function() any(is_lower_byte(x)) && !any(is_upper_byte(x)),
    isupper = function() any(is_upper_byte(x)) && !any(is_lower_byte(x)),
    istitle = function() any(is_upper_byte(x) | is_lower_byte(x)) && identical(bytes_title(x), x),
    split = function(sep = NULL, maxsplit = -1L) {
      if (!is.null(sep)) sep <- separator(sep)
      py_list(wrap_all(bytes_split(x, sep, as.integer(maxsplit))))
    },
    rsplit = function(sep = NULL, maxsplit = -1L) {
      if (!is.null(sep)) sep <- rev(separator(sep))
      py_list(wrap_all(rev(lapply(bytes_split(rev(x), sep, as.integer(maxsplit)), rev))))
    },
    splitlines = function(keepends = FALSE) {
      if (length(x) == 0L) return(py_list())
      is_cr <- x == as.raw(13L)
      is_lf <- x == as.raw(10L)
      crlf <- is_cr & c(is_lf[-1L], FALSE)
      ends <- which(is_lf | (is_cr & !crlf))
      width <- ifelse(is_lf[ends] & c(FALSE, crlf)[ends], 2L, 1L)
      starts <- c(0L, ends)
      if (starts[[length(starts)]] == length(x)) {
        starts <- starts[-length(starts)]
      } else {
        ends <- c(ends, length(x))
        width <- c(width, 0L)
      }
      if (!py_bool(keepends)) ends <- ends - width
      py_list(wrap_all(Map(function(s, e) bytes_mid(x, s, e - s), starts, ends)))
    },
    partition = function(sep) {
      sep <- separator(sep)
      hit <- bytes_find(x, sep)
      py_tuple(wrap_all(if (hit < 0L) list(x, raw(), raw()) else split_at(sep, hit)))
    },
    rpartition = function(sep) {
      sep <- separator(sep)
      hit <- bytes_find_last(x, sep)
      py_tuple(wrap_all(if (hit < 0L) list(raw(), raw(), x) else split_at(sep, hit)))
    },
    join = function(iterable_of_bytes) wrap(bytes_join(x, iterable_of_bytes)),
    upper = function() wrap(bytes_upper(x)),
    lower = function() wrap(bytes_lower(x)),
    swapcase = function() wrap(flip_case(x, is_upper_byte(x) | is_lower_byte(x))),
    title = function() wrap(bytes_title(x)),
    capitalize = function() wrap(c(bytes_upper(x[seq_len(min(1L, length(x)))]), bytes_lower(x[-1L]))),
    center = function(width, fillchar = as.raw(32L)) {
      pad(width, fillchar, "center", function(total, width) total %/% 2L + bitwAnd(bitwAnd(total, width), 1L))
    },
    ljust = function(width, fillchar = as.raw(32L)) pad(width, fillchar, "ljust", function(total, width) 0L),
    rjust = function(width, fillchar = as.raw(32L)) pad(width, fillchar, "rjust", function(total, width) total),
    zfill = function(width) {
      fill <- rep(as.raw(48L), max(0L, as.integer(width) - length(x)))
      signed <- length(x) > 0L && as.integer(x[[1L]]) %in% c(43L, 45L)
      wrap(if (signed) c(x[[1L]], fill, x[-1L]) else c(fill, x))
    },
    expandtabs = function(tabsize = 8L) wrap(bytes_expandtabs(x, as.integer(tabsize))),
    removeprefix = function(prefix) {
      prefix <- need_bytes_like(prefix)
      n <- length(prefix)
      wrap(if (n <= length(x) && identical(x[seq_len(n)], prefix)) bytes_mid(x, n, length(x) - n) else x)
    },
    removesuffix = function(suffix) {
      suffix <- need_bytes_like(suffix)
      keep <- length(x) - length(suffix)
      wrap(if (keep >= 0L && identical(bytes_mid(x, keep, length(suffix)), suffix)) x[seq_len(keep)] else x)
    }
  )
}

# `x + y` when `x` is `bytes` or a `bytearray`. `NULL` for other operands.
bytes_concat <- function(x, y) {
  if (!is_bytes(x) && !is_bytearray(x)) return(NULL)
  other <- bytes_of(y)
  if (is.null(other)) py_raise("TypeError", sprintf("can't concat %s to %s", type_label(y), type_label(x)))
  joined <- c(bytes_of(x), other)
  if (is_bytearray(x)) new_bytearray(joined) else joined
}

# `x * y` when one of them is `bytes` or a `bytearray`, else `NULL`.
bytes_repeat <- function(x, y) {
  is_plain <- function(z) is_bytes(z) || is_bytearray(z)
  if (!is_plain(x)) {
    if (!is_plain(y)) return(NULL)
    swap <- x
    x <- y
    y <- swap
  }
  if (!is_int_like(y) && !(is.logical(y) && length(y) == 1L)) {
    py_raise("TypeError", sprintf("can't multiply sequence by non-int of type '%s'", type_label(y)))
  }
  out <- rep(bytes_of(x), times = max(0L, as.integer(y)))
  if (is_bytearray(x)) new_bytearray(out) else out
}

# `x in y` for `bytes` and `bytearray`.
bytes_contain <- function(y, x) {
  bytes <- bytes_of(y)
  if (is_int_like(data_of(x)) || is.logical(x)) return(any(bytes == byte_value(x)))
  bytes_find(bytes, need_bytes_like(x)) >= 0L
}

# ---- `bytearray` ------------------------------------------------------------

new_bytearray <- function(bytes) {
  env <- new.env(parent = emptyenv())
  env$.bytes <- bytes
  class(env) <- c("pyrt_bytearray", "pyrt_buffer", "pyrt_container")
  env
}

py_builtin_bytearray <- function(source, encoding = NULL, errors = NULL) {
  new_bytearray(if (missing(source)) raw() else bytes_from(source, encoding, errors, "bytearray"))
}

bytearray_mutators <- c("append", "clear", "copy", "extend", "insert", "pop", "remove", "reverse")

# Attribute of a `bytearray` or a `memoryview`, or `NULL`.
buffer_attr <- function(x, attr) {
  if (is_memoryview(x)) return(memoryview_attr(x, attr))
  if (!(attr %in% bytearray_mutators)) return(bytes_attr(x, attr))
  assign_bytes <- function(bytes) {
    x$.bytes <- bytes
    invisible(py_none())
  }
  bytes <- function() .subset2(x, ".bytes")
  switch(attr,
    append = function(item) assign_bytes(c(bytes(), byte_value(item))),
    extend = function(iterable_of_ints) assign_bytes(c(bytes(), bytes_to_extend(iterable_of_ints))),
    insert = function(index, item) {
      at <- clamp_slice_bound(as_index(index, "bytearray indices"), length(bytes()))
      assign_bytes(append(bytes(), byte_value(item), after = at))
    },
    pop = function(index = -1L) {
      if (length(bytes()) == 0L) py_raise("IndexError", "pop from empty bytearray")
      at <- norm_index(as_index(index, "bytearray indices"), length(bytes()), "pop index out of range")
      out <- as.integer(bytes()[[at]])
      assign_bytes(bytes()[-at])
      out
    },
    remove = function(value) {
      at <- bytes_find(bytes(), byte_value(value))
      if (at < 0L) py_raise("ValueError", "value not found in bytearray")
      assign_bytes(bytes()[-(at + 1L)])
    },
    clear = function() assign_bytes(raw()),
    copy = function() new_bytearray(bytes()),
    reverse = function() assign_bytes(rev(bytes()))
  )
}

bytes_to_extend <- function(x) {
  bytes <- bytes_of(x)
  if (!is.null(bytes)) return(bytes)
  plain <- data_of(x)
  if (is.character(plain)) {
    py_raise("TypeError", sprintf("expected iterable of integers; got: '%s'", type_label(x)))
  }
  if (is.null(plain) || is_num_scalar(plain)) {
    py_raise("TypeError", sprintf("can't extend bytearray with %s", type_label(x)))
  }
  bytes_from_items(py_collect(x))
}

buffer_inplace <- function(op, x, y) {
  if (!is_bytearray(x)) return(NULL)
  if (op == "add") {
    x$.bytes <- c(.subset2(x, ".bytes"), need_bytes_like(y, "can't concat %s to bytearray"))
    return(x)
  }
  if (op != "mul") return(NULL)
  x$.bytes <- .subset2(bytes_repeat(x, y), ".bytes")
  x
}

buffer_getitem <- function(x, key) {
  if (is_memoryview(x)) return(view_getitem(x, key))
  bytes <- .subset2(x, ".bytes")
  if (inherits(key, "pyrt_slice")) return(new_bytearray(bytes[slice_r_positions(key, length(bytes))]))
  as.integer(bytes[[norm_index(as_index(key, "bytearray indices"), length(bytes), "bytearray index out of range")]])
}

buffer_setitem <- function(x, key, value) {
  if (is_memoryview(x)) return(view_setitem(x, key, value))
  bytes <- .subset2(x, ".bytes")
  n <- length(bytes)
  if (!inherits(key, "pyrt_slice")) {
    at <- norm_index(as_index(key, "bytearray indices"), n, "bytearray index out of range")
    bytes[[at]] <- byte_value(value)
    x$.bytes <- bytes
    return(invisible())
  }
  new <- bytes_of(value)
  if (is.null(new)) {
    plain <- data_of(value)
    if (is.character(plain) || is_num_scalar(plain) || is.null(plain)) {
      py_raise("TypeError", "can assign only bytes, buffers, or iterables of ints in range(0, 256)")
    }
    new <- bytes_from_items(py_collect(value))
  }
  bounds <- slice_indices_tuple(key$start, key$stop, key$step, n)
  if (bounds$step == 1L) {
    after <- max(bounds$start, bounds$stop)
    bytes <- c(bytes[seq_len(bounds$start)], new, bytes_mid(bytes, after, n - after))
  } else {
    pos <- slice_r_positions(key, n)
    if (length(pos) != length(new)) {
      py_raise("ValueError", sprintf(
        "attempt to assign bytes of size %d to extended slice of size %d", length(new), length(pos)
      ))
    }
    bytes[pos] <- new
  }
  x$.bytes <- bytes
  invisible()
}

buffer_delitem <- function(x, key) {
  if (is_memoryview(x)) py_raise("TypeError", "cannot delete memory")
  bytes <- .subset2(x, ".bytes")
  pos <- if (inherits(key, "pyrt_slice")) {
    slice_r_positions(key, length(bytes))
  } else {
    norm_index(as_index(key, "bytearray indices"), length(bytes), "bytearray index out of range")
  }
  if (length(pos) > 0L) x$.bytes <- bytes[-pos]
  invisible()
}

# ---- `memoryview` -----------------------------------------------------------

# A view of single bytes (format "B"). `positions` are 1-based.
new_memoryview <- function(owner, positions, readonly) {
  env <- new.env(parent = emptyenv())
  env$.owner <- owner
  env$.positions <- positions
  env$.owner_length <- length(bytes_of(owner))
  env$.readonly <- readonly
  env$.released <- FALSE
  class(env) <- c("pyrt_memoryview", "pyrt_buffer", "pyrt_container")
  env
}

py_builtin_memoryview <- function(object) {
  if (is_memoryview(object)) {
    check_view(object)
    return(new_memoryview(object$.owner, object$.positions, object$.readonly))
  }
  bytes <- need_bytes_like(object, "memoryview: a bytes-like object is required, not '%s'")
  new_memoryview(object, seq_along(bytes), is_bytes(data_of(object)))
}

# CPython refuses to resize a `bytearray` while a view of it exists. R cannot
# tell whether a view is still in use, so the view fails when it is used next.
check_view <- function(x) {
  if (.subset2(x, ".released")) py_raise("ValueError", "operation forbidden on released memoryview object")
  if (length(bytes_of(.subset2(x, ".owner"))) != .subset2(x, ".owner_length")) {
    py_raise("BufferError", "Existing exports of data: object cannot be re-sized")
  }
}

view_bytes <- function(x) {
  check_view(x)
  bytes_of(.subset2(x, ".owner"))[.subset2(x, ".positions")]
}

view_index <- function(x, key) {
  if (!is_int_like(data_of(key)) && !is.logical(key)) {
    if (!inherits(key, "pyrt_instance")) py_raise("TypeError", "memoryview: invalid slice key")
  }
  n <- length(.subset2(x, ".positions"))
  .subset2(x, ".positions")[[
    norm_index(as_index(key, "memoryview indices"), n, "index out of bounds on dimension 1")
  ]]
}

view_getitem <- function(x, key) {
  check_view(x)
  pos <- .subset2(x, ".positions")
  if (inherits(key, "pyrt_slice")) {
    return(new_memoryview(.subset2(x, ".owner"), pos[slice_r_positions(key, length(pos))], .subset2(x, ".readonly")))
  }
  at <- view_index(x, key)
  as.integer(bytes_of(.subset2(x, ".owner"))[[at]])
}

view_setitem <- function(x, key, value) {
  check_view(x)
  if (.subset2(x, ".readonly")) py_raise("TypeError", "cannot modify read-only memory")
  if (inherits(key, "pyrt_slice")) {
    all_pos <- .subset2(x, ".positions")
    pos <- all_pos[slice_r_positions(key, length(all_pos))]
    new <- need_bytes_like(value)
    if (length(new) != length(pos)) {
      py_raise("ValueError", "memoryview assignment: lvalue and rvalue have different structures")
    }
  } else {
    pos <- view_index(x, key)
    plain <- data_of(value)
    if (!is_int_like(plain) && !is.logical(plain)) {
      py_raise("TypeError", "memoryview: invalid type for format 'B'")
    }
    new <- byte_value(value, "memoryview: invalid value for format 'B'")
  }
  store <- data_of(.subset2(x, ".owner"))
  bytes <- .subset2(store, ".bytes")
  bytes[pos] <- new
  store$.bytes <- bytes
  invisible()
}

memoryview_attr <- function(x, attr) {
  release <- function() {
    x$.released <- TRUE
    invisible(py_none())
  }
  known <- c(
    "obj", "readonly", "itemsize", "nbytes", "format", "ndim", "shape", "strides", "contiguous", "c_contiguous",
    "f_contiguous", "tobytes", "tolist", "hex", "toreadonly", "release", "cast", "__enter__", "__exit__", "__len__"
  )
  if (!(attr %in% known)) return(NULL)
  if (attr == "release") return(release)
  if (attr == "__exit__") return(function(...) release())
  check_view(x)
  pos <- .subset2(x, ".positions")
  step <- if (length(pos) > 1L) pos[[2L]] - pos[[1L]] else 1L
  switch(attr,
    obj = .subset2(x, ".owner"),
    readonly = .subset2(x, ".readonly"),
    itemsize = , ndim = 1L,
    nbytes = length(pos),
    format = "B",
    shape = py_tuple(list(length(pos))),
    strides = py_tuple(list(step)),
    contiguous = , c_contiguous = , f_contiguous = step == 1L,
    tobytes = function(order = "C") view_bytes(x),
    tolist = function() py_list(as.list(as.integer(view_bytes(x)))),
    hex = function(sep = NULL, bytes_per_sep = 1L) bytes_hex(view_bytes(x), sep, bytes_per_sep),
    toreadonly = function() new_memoryview(.subset2(x, ".owner"), pos, TRUE),
    cast = function(format, shape = NULL) {
      if (!identical(format, "B") || !is.null(shape)) refuse_unsupported("memoryview.cast() to this format")
      new_memoryview(.subset2(x, ".owner"), pos, .subset2(x, ".readonly"))
    },
    `__enter__` = function() x,
    `__len__` = function() length(pos)
  )
}

buffer_length <- function(x) {
  if (is_bytearray(x)) return(length(.subset2(x, ".bytes")))
  check_view(x)
  length(.subset2(x, ".positions"))
}

# Iterates over the bytes as they are at each step, as CPython does.
buffer_iter <- function(x) {
  i <- 0L
  make_iterator(function() {
    if (i >= buffer_length(x)) return(list(stopped = TRUE, value = NULL))
    i <<- i + 1L
    list(stopped = FALSE, value = buffer_getitem(x, i - 1L))
  }, if (is_bytearray(x)) "bytearray_iterator" else "memory_iterator")
}

#' @export
`$.pyrt_buffer` <- function(x, name) {
  if (startsWith(name, ".")) .subset2(x, name) else py_getattr(x, name)
}

#' @export
format.pyrt_buffer <- function(x, ...) {
  if (is_memoryview(x)) {
    return(if (.subset2(x, ".released")) "<released memory>" else "<memory>")
  }
  bytes <- .subset2(x, ".bytes")
  paste0("bytearray(", fmt_py_bytes(bytes, escape_quote = TRUE), ")")
}

#' @export
print.pyrt_buffer <- function(x, ...) {
  cat(format(x), "\n", sep = "")
  invisible(x)
}
