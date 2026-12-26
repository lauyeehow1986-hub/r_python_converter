# `struct`: values as bytes. Integers go through two halves of 32 bits, which a
# double holds exactly.

struct_native_sizes <- function() {
  pointer <- .Machine$sizeof.pointer
  long <- .Machine$sizeof.long
  c(x = 1L, c = 1L, s = 1L, p = 1L, b = 1L, B = 1L, "?" = 1L, h = 2L, H = 2L, i = 4L, I = 4L, l = long, L = long,
    q = 8L, Q = 8L, n = pointer, N = pointer, P = pointer, e = 2L, f = 4L, d = 8L)
}

struct_standard_sizes <- c(
  x = 1L, c = 1L, s = 1L, p = 1L, b = 1L, B = 1L, "?" = 1L, h = 2L, H = 2L, i = 4L, I = 4L, l = 4L, L = 4L,
  q = 8L, Q = 8L, e = 2L, f = 4L, d = 8L
)

# Reads a format into a list with the byte order, the total size and one field
# per value: its code, offset and size.
parse_struct_format <- function(format, fail) {
  if (!is.null(bytes <- bytes_of(format))) format <- rawToChar(bytes)
  if (!is.character(data_of(format))) {
    py_raise("TypeError", sprintf("Struct() argument 1 must be a str or bytes object, not %s", type_label(format)))
  }
  format <- data_of(format)
  order <- if (grepl("^[@=<>!]", format)) substr(format, 1L, 1L) else "@"
  sizes <- if (order == "@") struct_native_sizes() else struct_standard_sizes
  rest <- sub("^[@=<>!]", "", format)
  items <- regmatches(rest, gregexpr("[0-9]*[^0-9]", rest, perl = TRUE))[[1L]]
  if (sum(nchar(items)) < nchar(rest)) fail("repeat count given without format specifier")

  offset <- 0L
  fields <- list()
  for (item in items) {
    digits <- sub("[^0-9]$", "", item)
    code <- substring(item, nchar(item))
    if (grepl("^\\s$", code) && !nzchar(digits)) next
    if (!(code %in% names(sizes))) fail("bad char in struct format")
    count <- if (nzchar(digits)) as.integer(digits) else 1L
    size <- sizes[[code]]
    if (order == "@") offset <- offset + (-offset) %% size
    if (code %in% c("s", "p")) {
      fields[[length(fields) + 1L]] <- list(code = code, offset = offset, size = count)
    } else if (code != "x") {
      for (i in seq_len(count)) {
        fields[[length(fields) + 1L]] <- list(code = code, offset = offset + (i - 1L) * size, size = size)
      }
    }
    offset <- offset + count * size
  }
  endian <- switch(order, "<" = "little", ">" = , "!" = "big", .Platform$endian)
  list(format = format, endian = endian, size = offset, fields = fields)
}

struct_is_signed <- function(code) code %in% c("b", "h", "i", "l", "q", "n")

struct_int_to_bytes <- function(value, field, fail) {
  value <- data_of(value)
  index <- if (is.logical(value) || is_int_like(value)) NULL else special_method(value, "__index__")
  if (!is.null(index)) value <- index()
  if (!is.logical(value) && !is_int_like(value)) fail("required argument is not an integer")
  value <- as_bigz_exact(value)
  bits <- 8L * field$size
  signed <- struct_is_signed(field$code)
  low <- if (signed) -gmp::pow.bigz(2L, bits - 1L) else gmp::as.bigz(0L)
  high <- gmp::pow.bigz(2L, if (signed) bits - 1L else bits) - 1L
  if (value < low || value > high) {
    fail(sprintf("'%s' format requires %s <= number <= %s", field$code, as.character(low), as.character(high)))
  }
  if (value < 0L) value <- value + gmp::pow.bigz(2L, bits)
  half <- gmp::pow.bigz(2L, 32L)
  words <- c(as.double(value %% half), as.double(value %/% half))
  bytes <- c(words[[1L]] %/% 256^(0:3), words[[2L]] %/% 256^(0:3)) %% 256
  as.raw(bytes[seq_len(field$size)])
}

struct_bytes_to_int <- function(bytes, code) {
  digits <- as.integer(bytes)
  negative <- struct_is_signed(code) && digits[[length(digits)]] >= 128L
  words <- c(digits, integer(8L - length(digits)))
  half <- 256^(0:3)
  value <- gmp::as.bigz(sum(words[5:8] * half)) * gmp::pow.bigz(2L, 32L) + gmp::as.bigz(sum(words[1:4] * half))
  if (negative) value <- value - gmp::pow.bigz(2L, 8L * length(digits))
  normalize_py_int(value)
}

struct_pack_field <- function(value, field, endian, fail) {
  if (field$code %in% c("c", "s", "p") && is_bytearray(data_of(value))) value <- bytes_of(value)
  switch(field$code,
    c = {
      if (!is_bytes(value) || length(value) != 1L) fail("char format requires a bytes object of length 1")
      value
    },
    s = , p = {
      if (!is_bytes(value)) fail(sprintf("argument for '%s' must be a bytes object", field$code))
      if (field$size == 0L) return(raw())
      if (field$code == "p") {
        value <- value[seq_len(min(length(value), field$size - 1L, 255L))]
        value <- c(as.raw(length(value)), value)
      }
      c(value, raw(field$size))[seq_len(field$size)]
    },
    "?" = as.raw(py_bool(value)),
    e = refuse_unsupported("the 'e' format of the struct module"),
    f = , d = {
      if (!is_num_scalar(data_of(value)) && !is.logical(value)) fail("required argument is not a float")
      number <- as.double(data_of(value))
      bytes <- writeBin(number, raw(), size = field$size, endian = endian)
      if (field$code == "f" && is.finite(number) && is.infinite(readBin(bytes, "double", size = 4L, endian = endian))) {
        py_raise("OverflowError", "float too large to pack with f format")
      }
      bytes
    },
    {
      bytes <- struct_int_to_bytes(value, field, fail)
      if (endian == "big") rev(bytes) else bytes
    }
  )
}

struct_unpack_field <- function(bytes, code, endian) {
  switch(code,
    c = , s = bytes,
    p = if (length(bytes) == 0L) raw() else bytes[-1L][seq_len(min(as.integer(bytes[[1L]]), length(bytes) - 1L))],
    "?" = bytes != as.raw(0L),
    e = refuse_unsupported("the 'e' format of the struct module"),
    f = , d = readBin(bytes, "double", size = length(bytes), endian = endian),
    struct_bytes_to_int(if (endian == "big") rev(bytes) else bytes, code)
  )
}

build_struct_module <- function() {
  error_class <- py_class("error", list(make_builtin_exc_class("Exception")))
  fail <- function(msg) py_raise(error_class(msg))

  pack_layout <- function(layout, values) {
    if (length(values) != length(layout$fields)) {
      fail(sprintf("pack expected %d items for packing (got %d)", length(layout$fields), length(values)))
    }
    out <- raw(layout$size)
    for (i in seq_along(values)) {
      field <- layout$fields[[i]]
      out[field$offset + seq_len(field$size)] <- struct_pack_field(values[[i]], field, layout$endian, fail)
    }
    out
  }
  pack_into <- function(layout, buffer, offset, values) {
    view <- py_builtin_memoryview(buffer)
    if (.subset2(view, ".readonly")) {
      py_raise("TypeError", sprintf("argument must be read-write bytes-like object, not %s", type_label(buffer)))
    }
    packed <- pack_layout(layout, values)
    size <- buffer_length(view)
    if (offset < 0L) {
      if (offset + size < 0L) fail(sprintf("offset %d out of range for %d-byte buffer", offset, size))
      if (offset + layout$size > 0L) fail(sprintf("no space to pack %d bytes at offset %d", layout$size, offset))
      offset <- offset + size
    }
    if (size - offset < layout$size) {
      fail(sprintf(
        paste("pack_into requires a buffer of at least %d bytes for packing %d bytes at offset %d",
              "(actual buffer size is %d)"),
        layout$size + offset, layout$size, offset, size
      ))
    }
    view_setitem(view, py_slice(offset, offset + layout$size), packed)
    py_none()
  }
  unpack_layout <- function(layout, buffer, offset = 0L) {
    py_tuple(lapply(layout$fields, function(field) {
      struct_unpack_field(buffer[offset + field$offset + seq_len(field$size)], field$code, layout$endian)
    }))
  }
  unpack_exactly <- function(layout, buffer) {
    buffer <- need_bytes(buffer)
    if (length(buffer) != layout$size) fail(sprintf("unpack requires a buffer of %d bytes", layout$size))
    unpack_layout(layout, buffer)
  }
  unpack_at <- function(layout, buffer, offset) {
    buffer <- need_bytes(buffer)
    size <- length(buffer)
    if (offset < 0L) {
      if (offset + size < 0L) fail(sprintf("offset %d out of range for %d-byte buffer", offset, size))
      if (offset + layout$size > 0L) {
        fail(sprintf("not enough data to unpack %d bytes at offset %d", layout$size, offset))
      }
      offset <- offset + size
    }
    if (size - offset < layout$size) {
      fail(sprintf(
        paste("unpack_from requires a buffer of at least %d bytes for unpacking %d bytes at offset %d",
              "(actual buffer size is %d)"),
        layout$size + offset, layout$size, offset, size
      ))
    }
    unpack_layout(layout, buffer, offset)
  }
  unpack_each <- function(layout, buffer) {
    buffer <- need_bytes(buffer)
    if (layout$size == 0L) fail("cannot iteratively unpack with a struct of length 0")
    if (length(buffer) %% layout$size != 0L) {
      fail(sprintf("iterative unpacking requires a buffer of a multiple of %d bytes", layout$size))
    }
    starts <- (seq_len(length(buffer) %/% layout$size) - 1L) * layout$size
    py_iter(py_list(lapply(starts, function(start) unpack_layout(layout, buffer, start))))
  }

  parsed <- new.env(hash = TRUE, parent = emptyenv())
  layout_of <- function(format) {
    key <- if (is.character(format) && nzchar(format)) format
    if (is.null(key)) return(parse_struct_format(format, fail))
    if (is.null(parsed[[key]])) parsed[[key]] <- parse_struct_format(format, fail)
    parsed[[key]]
  }
  own_layout <- function(self) .subset2(.subset2(self, "__dict__"), ".layout")
  struct_class <- py_class("Struct", dict = list(
    `__init__` = function(self, format) {
      layout <- layout_of(format)
      py_setattr(self, ".layout", layout)
      py_setattr(self, "format", layout$format)
      py_setattr(self, "size", layout$size)
      py_none()
    },
    pack = function(.self, ...) pack_layout(own_layout(.self), list(...)),
    pack_into = function(.self, .buffer, .offset, ...) {
      pack_into(own_layout(.self), .buffer, as_index(.offset, "offset"), list(...))
    },
    unpack = function(self, buffer) unpack_exactly(own_layout(self), buffer),
    unpack_from = function(self, buffer, offset = 0L) unpack_at(own_layout(self), buffer, offset),
    iter_unpack = function(self, buffer) unpack_each(own_layout(self), buffer),
    `__repr__` = function(self) sprintf("Struct(%s)", py_repr(own_layout(self)$format))
  ))

  make_mod_env(
    error = error_class,
    Struct = struct_class,
    calcsize = function(format) layout_of(format)$size,
    pack = function(.format, ...) pack_layout(layout_of(.format), list(...)),
    pack_into = function(.format, .buffer, .offset, ...) {
      pack_into(layout_of(.format), .buffer, as_index(.offset, "offset"), list(...))
    },
    unpack = function(format, buffer) unpack_exactly(layout_of(format), buffer),
    unpack_from = function(format, buffer, offset = 0L) unpack_at(layout_of(format), buffer, offset),
    iter_unpack = function(format, buffer) unpack_each(layout_of(format), buffer)
  )
}
