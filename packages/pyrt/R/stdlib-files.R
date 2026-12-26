# `open()`, the classes of the `io` module and `input()`.
#
# Layers, as in CPython: a *store* reads and writes bytes at a position (a file
# or memory), a *binary* object adds a position and a read buffer, and
# `TextIOWrapper` decodes lines on top of a binary object. Each object keeps its
# state in an environment under `.io` in its attributes.
#
# Differences from CPython: the default encoding is always UTF-8, and data is
# written at once, so a file that was never closed is complete.

io_chunk <- 65536L

# The current value of a class of the `io` module.
io_class <- function(name) shared_io()[[name]]

shared_io <- function() {
  if (is.null(stdlib_cache$.io)) stdlib_cache$.io <- io_classes()
  stdlib_cache$.io
}

io_unsupported <- function(what) py_raise(io_class("UnsupportedOperation")(what))

raise_os_error <- function(type, errno, strerror, path = NULL) {
  if (is.null(path)) py_raise(type, errno, strerror) else py_raise(type, errno, strerror, path)
}

io_state <- function(self) get0(".io", envir = .subset2(self, "__dict__"), inherits = FALSE)

need_state <- function(self) {
  st <- io_state(self)
  if (is.null(st)) py_raise("ValueError", "I/O operation on uninitialized object")
  st
}

set_state <- function(self, st) {
  assign(".io", st, envir = .subset2(self, "__dict__"))
  py_none()
}

# A size argument: `NULL` for "all".
size_argument <- function(size) {
  if (is.null(size)) return(NULL)
  value <- data_of(size)
  if (!is_int_like(value) && !is.logical(value)) {
    if (!inherits(value, "pyrt_instance")) {
      py_raise("TypeError", sprintf("argument should be integer or None, not '%s'", type_label(size)))
    }
    value <- index_value(value)
  }
  if (value < 0L) NULL else as.double(value)
}

# File positions may be larger than an R integer.
io_position <- function(x) if (x <= .Machine$integer.max) as.integer(x) else gmp::as.bigz(x)

# ---- Stores ------------------------------------------------------------------

memory_store <- function(initial) {
  data <- initial
  n <- length(initial)
  list(
    size = function() n,
    read = function(at, count) {
      count <- max(0, min(count, n - at))
      data[at + seq_len(count)]
    },
    write = function(at, bytes) {
      end <- at + length(bytes)
      # Room for more, so that many small writes stay fast.
      if (end > length(data)) data <<- c(data, raw(max(end - length(data), length(data))))
      if (at > n) data[seq.int(n + 1, at)] <<- as.raw(0L)
      data[at + seq_along(bytes)] <<- bytes
      n <<- max(n, end)
      at + length(bytes)
    },
    truncate = function(size) n <<- min(n, size),
    close = function() NULL
  )
}

# R gives names such as "stdin", "clipboard" and "~" a meaning of their own.
plain_path <- function(path) {
  if (grepl("^([/\\\\]|[A-Za-z]:)", path)) path else paste0("./", path)
}

# Size of the file behind an open connection. Elsewhere than on Windows, a program
# may delete the name of a file that it still uses, as `tempfile` does. This moves
# the position in the file.
connection_size <- function(con, reads) {
  rw <- if (reads) "read" else "write"
  seek(con, 0, "end", rw)
  seek(con, NA, rw = rw)
}

file_store <- function(path, flags) {
  con <- open_connection(path, flags)
  appends <- startsWith(flags, "a")
  can_read <- startsWith(flags, "r") || grepl("+", flags, fixed = TRUE)
  can_write <- !startsWith(flags, "r") || grepl("+", flags, fixed = TRUE)
  # Where the next read or write of the connection happens, if that is known.
  read_at <- if (startsWith(flags, "r")) 0 else -1
  write_at <- if (startsWith(flags, "w")) 0 else -1
  size <- function() {
    if (on_windows()) return(file.size(plain_path(path)))
    read_at <<- -1
    write_at <<- -1
    connection_size(con, can_read)
  }
  list(
    size = size,
    read = function(at, count) {
      if (!can_read) return(raw())
      if (at != read_at) seek(con, at, "start", "read")
      out <- readBin(con, "raw", count)
      read_at <<- at + length(out)
      write_at <<- -1
      out
    },
    write = function(at, bytes) {
      if (appends) {
        at <- size()
      } else if (at != write_at) {
        if (at > size()) {
          bytes <- c(raw(at - size()), bytes)
          at <- size()
        }
        seek(con, at, "start", "write")
      }
      writeBin(bytes, con)
      flush(con)
      read_at <<- -1
      write_at <<- at + length(bytes)
      write_at
    },
    truncate = function(new_size) {
      now <- size()
      if (new_size < now) {
        seek(con, new_size, "start", "write")
        # `truncate()` uses the position of the descriptor, which the C library
        # may only move to that of the stream in a flush.
        flush(con)
        truncate(con)
        flush(con)
      } else if (new_size > now) {
        seek(con, now, "start", "write")
        writeBin(raw(new_size - now), con)
        flush(con)
      }
      read_at <<- -1
      write_at <<- -1
    },
    close = function() {
      if (!is.null(con)) close(con)
      con <<- NULL
    }
  )
}

open_connection <- function(path, flags) {
  is_dir <- dir.exists(path)
  exists <- is_dir || file.exists(path)
  kind <- substr(flags, 1L, 1L)
  if (kind == "x" && exists) os_error_exists(path)
  if (is_dir) {
    if (on_windows()) raise_os_error("PermissionError", 13L, "Permission denied", path)
    raise_os_error("IsADirectoryError", 21L, "Is a directory", path)
  }
  need_path(if (kind == "r") exists else dir.exists(dirname(plain_path(path))), path)
  mode <- paste0(if (kind == "x") "w" else kind, if (grepl("+", flags, fixed = TRUE)) "+", "b")
  connect <- function() {
    tryCatch(suppressWarnings(file(plain_path(path), mode)), error = function(e) NULL)
  }
  con <- connect()
  if (is.null(con)) {
    # R has few connections. Files that are no longer in use may hold some.
    gc()
    con <- connect()
  }
  if (is.null(con)) raise_os_error("PermissionError", 13L, "Permission denied", path)
  con
}

# A stream over an object with `readinto()` and `write()`, such as a socket. It
# is read no further than needed, because more data may never come.
raw_stream <- function(raw) {
  st <- binary_state(NULL, mode = "r+", kind = "raw")
  st$raw <- raw
  st
}

# One read of at most `count` bytes. `NULL`: there is no data yet.
raw_read_once <- function(st, count) {
  if (!is.null(st$pipe)) return(pipe_read_once(st$pipe, count))
  target <- new_bytearray(raw(count))
  got <- py_getattr(st$raw, "readinto")(target)
  if (!is.null(got)) bytes_of(target)[seq_len(as.integer(got))]
}

# Reads until `count` bytes more are ready, or to the end.
raw_fill <- function(st, count) {
  pieces <- list(st$buf[st$off + seq_len(buffered(st))])
  have <- 0
  while (have < count) {
    piece <- raw_read_once(st, max(io_chunk, min(count - have, 2^24)))
    if (length(piece) == 0L) break
    pieces[[length(pieces) + 1L]] <- piece
    have <- have + length(piece)
  }
  st$buf <- joined_bytes(pieces)
  st$off <- 0
}

raw_write <- function(st, bytes) {
  if (!is.null(st$pipe)) return(pipe_write_all(st$pipe, bytes))
  sent <- 0
  while (sent < length(bytes)) {
    count <- py_getattr(st$raw, "write")(if (sent == 0) bytes else bytes_mid(bytes, sent, length(bytes) - sent))
    if (is.null(count)) py_raise("BlockingIOError", 11L, "write could not complete without blocking")
    sent <- sent + as.double(count)
  }
  st$pos <- st$pos + length(bytes)
  length(bytes)
}

raw_position <- function(st) as.double(py_getattr(st$raw, "tell")()) - buffered(st)

# ---- Binary objects ----------------------------------------------------------

# `pos` is the position of the caller, `buf[off + 1]` the byte at `pos`.
binary_state <- function(store, name = NULL, mode = "rb+", kind = "file", pos = 0) {
  st <- new.env(parent = emptyenv())
  st$store <- store
  st$name <- name
  st$mode <- mode
  st$kind <- kind
  st$pos <- pos
  st$buf <- raw()
  st$off <- 0
  st$closed <- FALSE
  if (kind == "file") reg.finalizer(st, function(st) if (!st$closed) st$store$close(), onexit = TRUE)
  st
}

can_read <- function(st) grepl("[r+]", st$mode)
can_write <- function(st) grepl("[wax+]", st$mode)

check_file_open <- function(st, action = "I/O operation on", end = ".") {
  if (!st$closed) return(invisible())
  if (st$kind == "memory") action <- "I/O operation on"
  if (action != "I/O operation on") end <- ""
  py_raise("ValueError", sprintf("%s closed file%s", if (action == "I/O operation on") action else paste(action, "of"), end))
}

buffered <- function(st) length(st$buf) - st$off

drop_buffer <- function(st) {
  st$buf <- raw()
  st$off <- 0
}

# Makes at least `count` bytes ready, fewer at the end of the file.
fill_buffer <- function(st, count) {
  ready <- buffered(st)
  if (ready >= count) return(invisible())
  if (st$kind == "raw") return(raw_fill(st, count - ready))
  more <- st$store$read(st$pos + ready, max(count - ready, io_chunk))
  st$buf <- c(st$buf[st$off + seq_len(ready)], more)
  st$off <- 0
}

take_bytes <- function(st, count) {
  out <- st$buf[st$off + seq_len(count)]
  st$off <- st$off + count
  st$pos <- st$pos + count
  if (buffered(st) == 0) drop_buffer(st)
  out
}

binary_read <- function(st, size = NULL) {
  if (is.null(size) && st$kind == "raw") {
    fill_buffer(st, Inf)
    size <- buffered(st)
  }
  if (is.null(size)) size <- max(0, st$store$size() - st$pos)
  fill_buffer(st, size)
  take_bytes(st, min(size, buffered(st)))
}

binary_readline <- function(st, limit = NULL) {
  want <- io_chunk
  seen <- 0
  repeat {
    if (buffered(st) <= seen) fill_buffer(st, seen + 1)
    ready <- buffered(st)
    # Search in steps, so that short lines do not scan the whole buffer.
    upto <- min(ready, seen + 512)
    hit <- match(as.raw(10L), st$buf[st$off + seen + seq_len(upto - seen)])
    if (!is.na(hit)) {
      size <- seen + hit
      break
    }
    size <- upto
    if (upto == seen || (!is.null(limit) && upto >= limit)) break
    seen <- upto
  }
  take_bytes(st, if (is.null(limit)) size else min(size, limit))
}

binary_write <- function(st, bytes) {
  if (st$kind == "raw") return(raw_write(st, bytes))
  drop_buffer(st)
  if (length(bytes) > 0L) st$pos <- st$store$write(st$pos, bytes)
  length(bytes)
}

binary_seek <- function(st, offset, whence = 0L) {
  if (!(whence %in% 0:2)) {
    py_raise("ValueError", sprintf(
      if (st$kind == "memory") "invalid whence (%d, should be 0, 1 or 2)" else "whence value %d unsupported", whence
    ))
  }
  if (st$kind == "raw") {
    if (whence == 1L) offset <- offset - buffered(st)
    drop_buffer(st)
    st$pos <- as.double(py_getattr(st$raw, "seek")(io_position(offset), whence))
    return(io_position(st$pos))
  }
  target <- offset + switch(whence + 1L, 0, st$pos, st$store$size())
  if (target < 0) {
    if (st$kind != "memory") raise_os_error("OSError", 22L, "Invalid argument")
    if (whence == 0L) py_raise("ValueError", sprintf("negative seek value %s", format(offset)))
    target <- 0
  }
  ahead <- target - st$pos
  if (ahead >= 0 && ahead <= buffered(st)) st$off <- st$off + ahead else drop_buffer(st)
  st$pos <- target
  io_position(target)
}

binary_truncate <- function(st, size) {
  if (st$kind == "raw") return(py_getattr(st$raw, "truncate")(size))
  size <- if (is.null(size)) st$pos else as.double(index_value(size))
  if (size < 0) {
    if (st$kind != "memory") raise_os_error("OSError", 22L, "Invalid argument")
    py_raise("ValueError", sprintf("negative size value %s", format(size)))
  }
  drop_buffer(st)
  st$store$truncate(size)
  io_position(size)
}

close_state <- function(st) {
  forget_descriptor(st)
  if (!st$closed) if (st$kind == "raw") py_getattr(st$raw, "close")() else st$store$close()
  if (!st$closed && isTRUE(st$temporary)) suppressWarnings(file.remove(st$path))
  st$closed <- TRUE
  py_none()
}

# ---- Text objects ------------------------------------------------------------

# A text layer over the binary object `buffer`. `buf[off + 1]` is the next byte
# to decode; `ends` holds the positions in `buf` where a line ends.
text_state <- function(buffer, encoding, errors, newline) {
  st <- new.env(parent = emptyenv())
  st$buffer <- buffer
  # Text goes straight to the data of the buffer, unless its class has methods of its own.
  if (!has_own_io_methods(buffer)) st$inner <- io_state(buffer)
  st$encoding <- if (is.null(encoding) || identical(encoding, "locale")) "utf-8" else encoding
  st$codec <- norm_codec(st$encoding)
  st$active <- codec_without_bom(raw(), st$codec)$codec
  st$errors <- if (is.null(errors)) "strict" else errors
  st$newline <- newline
  st$closed <- FALSE
  st$telling <- TRUE
  clear_text(st)
  st
}

has_own_io_methods <- function(buffer) {
  if (!inherits(buffer, "pyrt_instance")) return(FALSE)
  known <- lapply(stdlib_cache$.io, unwrap_cls)
  is_known <- function(cls) any(vapply(known, identical, logical(1), cls))
  mro <- cls_field(buffer$`__class__`, "mro")
  if (is_known(mro[[1L]])) return(FALSE)
  methods <- c(
    "read", "read1", "readinto", "write", "flush", "seek", "tell", "truncate", "close", "readable", "writable",
    "seekable"
  )
  for (name in methods) {
    hit <- find_in_mro(mro, name)
    if (hit$found && !is_known(hit$owner)) return(TRUE)
  }
  FALSE
}

clear_text <- function(st) {
  st$buf <- raw()
  st$off <- 0
  st$ends <- integer()
  st$next_end <- 1L
  st$at_end <- FALSE
}

text_width <- function(st) if (startsWith(st$active, "utf-16")) 2L else 1L

# Values of the code units of `buf`.
text_units <- function(st, buf) {
  if (text_width(st) == 1L) return(as.integer(buf))
  odd <- as.integer(buf[c(TRUE, FALSE)])
  even <- as.integer(buf[c(FALSE, TRUE)])
  length(even) <- length(odd)
  even[is.na(even)] <- 0L
  if (st$active == "utf-16-le") odd + 256L * even else odd * 256L + even
}

# Positions of the last byte of every line in `buf`. A "\r" at the end may be
# half of "\r\n", so it only counts at the end of the file.
line_ends <- function(st, buf, at_end) {
  units <- text_units(st, buf)
  is_lf <- units == 10L
  is_cr <- units == 13L
  n <- length(units)
  after_cr <- c(FALSE, is_cr[-n])[seq_len(n)]
  newline <- st$newline
  ends <- if (is.null(newline) || newline == "") {
    before_lf <- c(is_lf[-1L], !at_end)[seq_len(n)]
    which(is_lf | (is_cr & !before_lf))
  } else if (newline == "\n") {
    which(is_lf)
  } else if (newline == "\r") {
    which(is_cr)
  } else {
    which(is_lf & after_cr)
  }
  ends * text_width(st)
}

inner_read <- function(st, size) {
  if (!is.null(st$inner)) {
    if (st$inner$kind != "raw" || is.null(size)) return(binary_read(st$inner, size))
    if (buffered(st$inner) == 0) fill_buffer(st$inner, 1)
    return(take_bytes(st$inner, min(size, buffered(st$inner))))
  }
  need_bytes_like(py_getattr(st$buffer, "read")(if (is.null(size)) -1L else as.integer(size)))
}

inner_write <- function(st, bytes) {
  if (is.null(st$inner)) py_getattr(st$buffer, "write")(bytes) else binary_write(st$inner, bytes)
}

inner_position <- function(st) {
  if (is.null(st$inner)) as.double(py_getattr(st$buffer, "tell")()) else st$inner$pos
}

# Reads `size` more bytes (`NULL` for all of them) into the text buffer.
fill_text <- function(st, size) {
  at_start <- length(st$buf) == 0L && (is.null(st$inner) || st$inner$pos == 0)
  more <- inner_read(st, size)
  if (length(more) == 0L || is.null(size)) st$at_end <- TRUE
  if (at_start) {
    start <- codec_without_bom(more, st$codec)
    st$active <- start$codec
    if (start$skip > 0L) more <- more[-seq_len(start$skip)]
  }
  st$buf <- c(bytes_mid(st$buf, st$off, length(st$buf) - st$off), more)
  st$off <- 0
  st$ends <- line_ends(st, st$buf, st$at_end)
  st$next_end <- 1L
}

# Decodes the next `count` bytes.
take_text <- function(st, count) {
  text <- bytes_decode(bytes_mid(st$buf, st$off, count), st$active, st$errors)
  st$off <- st$off + count
  if (is.null(st$newline)) text <- gsub("\r\n?", "\n", text)
  text
}

chunk_size <- function(st) if (!is.null(st$inner) && can_write(st$inner)) 8192L else io_chunk

text_read <- function(st, size = NULL) {
  if (is.null(size)) {
    if (!st$at_end) fill_text(st, NULL)
    return(take_text(st, length(st$buf) - st$off))
  }
  if (size == 0) return("")
  # A character has at most four bytes, and "\r\n" may count as one.
  window <- 5 * size + 8
  while (length(st$buf) - st$off < window && !st$at_end) fill_text(st, max(window, chunk_size(st)))
  ready <- min(window, length(st$buf) - st$off)
  units <- text_units(st, bytes_mid(st$buf, st$off, ready))
  is_start <- switch(st$active,
    "utf-8" = units < 0x80L | units >= 0xc0L,
    "utf-16-le" = , "utf-16-be" = units < 0xdc00L | units >= 0xe000L,
    rep(TRUE, length(units))
  )
  if (is.null(st$newline)) is_start <- is_start & !(units == 10L & c(FALSE, units[-length(units)] == 13L)[seq_along(units)])
  starts <- which(is_start)
  count <- if (length(starts) > size) (starts[[size + 1]] - 1L) * text_width(st) else ready
  text <- take_text(st, count)
  if (nchar(text) > size) refuse_unsupported("read(n) on bytes that are not valid text")
  text
}

text_readline <- function(st, limit = NULL) {
  repeat {
    # Skip the ends that `read(n)` has passed.
    while (st$next_end <= length(st$ends) && st$ends[[st$next_end]] <= st$off) st$next_end <- st$next_end + 1L
    if (st$next_end <= length(st$ends) || st$at_end) break
    fill_text(st, max(chunk_size(st), length(st$buf) - st$off))
  }
  end <- if (st$next_end <= length(st$ends)) st$ends[[st$next_end]] else length(st$buf)
  if (!is.null(limit)) {
    before <- st$off
    text <- take_text(st, end - st$off)
    if (nchar(text) <= limit) return(text)
    st$off <- before
    return(text_read(st, limit))
  }
  st$next_end <- st$next_end + 1L
  take_text(st, end - st$off)
}

text_write <- function(st, text) {
  clear_text(st)
  line_end <- if (is.null(st$newline)) if (on_windows()) "\r\n" else "\n" else st$newline
  out <- if (line_end %in% c("", "\n")) text else gsub("\n", line_end, text, fixed = TRUE)
  if (nzchar(out)) {
    at_start <- if (is.null(st$inner)) !isTRUE(st$has_written) else st$inner$pos == 0
    st$has_written <- TRUE
    inner_write(st, str_encode(out, if (at_start) st$codec else st$active, st$errors))
  }
  nchar(text)
}

text_seek <- function(st, offset, whence = 0L) {
  whence <- as.integer(index_value(whence))
  offset <- as.double(index_value(offset))
  if (whence == 1L) {
    if (offset != 0) io_unsupported("can't do nonzero cur-relative seeks")
    offset <- text_tell(st)
  } else if (whence == 2L) {
    if (offset != 0) io_unsupported("can't do nonzero end-relative seeks")
  } else if (whence != 0L) {
    py_raise("ValueError", sprintf("invalid whence (%d, should be 0, 1 or 2)", whence))
  }
  if (offset < 0) py_raise("ValueError", sprintf("negative seek position %s", format(offset)))
  clear_text(st)
  whence <- if (whence == 2L) 2L else 0L
  if (is.null(st$inner)) return(py_getattr(st$buffer, "seek")(as.integer(offset), whence))
  binary_seek(st$inner, offset, whence)
}

text_tell <- function(st) {
  if (!st$telling) py_raise("OSError", "telling position disabled by next() call")
  inner_position(st) - (length(st$buf) - st$off)
}

need_text <- function(s, message) {
  text <- data_of(s)
  if (!is.character(text)) py_raise("TypeError", sprintf(message, type_label(s)))
  text
}

check_newline <- function(newline) {
  if (is.null(newline)) return(NULL)
  text <- need_text(newline, "open() argument 'newline' must be str or None, not %s")
  if (!(text %in% c("", "\n", "\r", "\r\n"))) py_raise("ValueError", sprintf("illegal newline value: %s", text))
  text
}

# ---- `io.StringIO` -----------------------------------------------------------

# `text` with `pos` characters before the current position. Text that is written
# at the end waits in `parts`, so that many small writes stay fast.
string_state <- function(newline) {
  st <- new.env(parent = emptyenv())
  st$text <- ""
  st$parts <- list()
  st$size <- 0L
  st$pos <- 0L
  st$newline <- newline
  st$closed <- FALSE
  st
}

string_value <- function(st) {
  if (length(st$parts) > 0L) {
    st$text <- paste0(c(st$text, unlist(st$parts)), collapse = "")
    st$parts <- list()
  }
  st$text
}

string_write <- function(st, s) {
  count <- nchar(s)
  out <- if (is.null(st$newline)) {
    gsub("\r\n?", "\n", s)
  } else if (st$newline %in% c("", "\n")) {
    s
  } else {
    gsub("\n", st$newline, s, fixed = TRUE)
  }
  added <- nchar(out)
  if (added == 0L) return(count)
  if (st$pos == st$size) {
    st$parts[[length(st$parts) + 1L]] <- out
    st$size <- st$size + added
  } else {
    text <- paste0(string_value(st), strrep(held_nul, max(0L, st$pos - st$size)))
    st$text <- paste0(substr(text, 1L, st$pos), out, substring(text, st$pos + added + 1L))
    st$size <- max(st$size, st$pos + added)
  }
  st$pos <- st$pos + added
  count
}

string_read <- function(st, size = NULL) {
  end <- if (is.null(size)) st$size else min(st$size, st$pos + size)
  if (end <= st$pos) return("")
  out <- substr(string_value(st), st$pos + 1L, end)
  st$pos <- as.integer(end)
  out
}

string_readline <- function(st, limit = NULL) {
  if (st$pos >= st$size) return("")
  pattern <- if (is.null(st$newline) || st$newline == "\n") "\n" else if (st$newline == "") "\r\n?|\n" else st$newline
  hit <- regexpr(pattern, substring(string_value(st), st$pos + 1L), perl = TRUE)
  size <- if (hit > 0L) hit[[1L]] + attr(hit, "match.length") - 1L
  string_read(st, if (is.null(limit)) size else min(limit, size))
}

string_seek <- function(st, offset, whence) {
  whence <- as.integer(index_value(whence))
  offset <- as.integer(index_value(offset))
  if (!(whence %in% 0:2)) py_raise("ValueError", sprintf("Invalid whence (%d, should be 0, 1 or 2)", whence))
  if (whence == 0L && offset < 0L) py_raise("ValueError", sprintf("Negative seek position %d", offset))
  if (whence != 0L && offset != 0L) py_raise("OSError", "Can't do nonzero cur-relative seeks")
  st$pos <- switch(whence + 1L, offset, st$pos, st$size)
  st$pos
}

# ---- Classes -----------------------------------------------------------------

io_is_closed <- function(self) {
  st <- io_state(self)
  if (is.null(st)) isTRUE(get0(".closed", envir = .subset2(self, "__dict__"), inherits = FALSE)) else st$closed
}

io_base_methods <- function() {
  refuse <- function(what) function(self, ...) io_unsupported(what)
  check_open <- function(self) {
    if (py_bool(py_getattr(self, "closed"))) py_raise("ValueError", "I/O operation on closed file.")
  }
  check_can <- function(name) {
    force(name)
    function(self, msg = NULL) {
      if (!py_bool(py_getattr(self, name)())) io_unsupported(sprintf("File or stream is not %s.", name))
      TRUE
    }
  }
  list(
    `_checkClosed` = function(self, msg = NULL) {
      check_open(self)
      py_none()
    },
    `_checkReadable` = check_can("readable"),
    `_checkWritable` = check_can("writable"),
    `_checkSeekable` = check_can("seekable"),
    closed = py_property(io_is_closed),
    close = function(self) {
      if (!io_is_closed(self)) {
        py_getattr(self, "flush")()
        assign(".closed", TRUE, envir = .subset2(self, "__dict__"))
      }
      py_none()
    },
    flush = function(self) {
      check_open(self)
      py_none()
    },
    readable = function(self) FALSE,
    writable = function(self) FALSE,
    seekable = function(self) FALSE,
    isatty = function(self) {
      check_open(self)
      FALSE
    },
    fileno = refuse("fileno"),
    seek = refuse("seek"),
    truncate = refuse("truncate"),
    tell = function(self) py_getattr(self, "seek")(0L, 1L),
    readline = function(self, size = -1L) {
      read <- py_getattr(self, "read")
      limit <- size_argument(size)
      out <- raw()
      peek <- py_getattr_default(self, "peek", NULL)
      while (is.null(limit) || length(out) < limit) {
        count <- 1L
        if (!is.null(peek)) {
          ahead <- need_bytes_like(peek(1L))
          count <- match(as.raw(10L), ahead, nomatch = max(1L, length(ahead)))
          if (!is.null(limit)) count <- min(count, limit - length(out))
        }
        byte <- need_bytes_like(read(as.integer(count)))
        out <- c(out, byte)
        if (length(byte) == 0L || byte[[length(byte)]] == as.raw(10L)) break
      }
      out
    },
    readlines = function(self, hint = -1L) {
      limit <- size_argument(hint)
      lines <- list()
      total <- 0
      readline <- py_getattr(self, "readline")
      repeat {
        line <- readline()
        size <- if (is.character(line)) nchar(line) else length(line)
        if (size == 0L) break
        lines[[length(lines) + 1L]] <- line
        total <- total + size
        if (!is.null(limit) && limit > 0 && total >= limit) break
      }
      py_list(lines)
    },
    writelines = function(self, lines) {
      check_open(self)
      write <- py_getattr(self, "write")
      for (line in py_collect(lines)) write(line)
      py_none()
    },
    `__iter__` = function(self) {
      check_open(self)
      self
    },
    `__next__` = function(self) {
      line <- py_getattr(self, "readline")()
      if (py_len(line) == 0L) py_raise("StopIteration")
      line
    },
    `__enter__` = function(self) {
      check_open(self)
      self
    },
    `__exit__` = function(self, ...) {
      py_getattr(self, "close")()
      py_none()
    }
  )
}

raw_methods <- function() {
  read_all <- function(self) {
    out <- list()
    repeat {
      piece <- py_getattr(self, "read")(io_chunk)
      if (length(piece) == 0L) break
      out[[length(out) + 1L]] <- piece
    }
    joined_bytes(out)
  }
  list(
    read = function(self, size = -1L) {
      count <- size_argument(size)
      if (is.null(count)) return(py_getattr(self, "readall")())
      target <- new_bytearray(raw(count))
      got <- py_getattr(self, "readinto")(target)
      if (is.null(got)) NULL else bytes_of(target)[seq_len(as.integer(got))]
    },
    readall = read_all,
    readinto = function(self, b) py_raise("NotImplementedError"),
    write = function(self, b) py_raise("NotImplementedError")
  )
}

buffered_methods <- function() {
  refuse <- function(what) function(self, ...) io_unsupported(what)
  into <- function(name) {
    force(name)
    function(self, b) {
      view <- py_builtin_memoryview(b)
      bytes <- need_bytes_like(py_getattr(self, name)(buffer_length(view)))
      view_setitem(view, py_slice(0L, length(bytes)), bytes)
      length(bytes)
    }
  }
  list(
    read = refuse("read"), read1 = refuse("read1"), write = refuse("write"), detach = refuse("detach"),
    readinto = into("read"), readinto1 = into("read1")
  )
}

# `BufferedRWPair`: reads from one object and writes to another.
rw_pair_methods <- function() {
  part <- function(self, name) get(name, envir = .subset2(self, "__dict__"), inherits = FALSE)
  forward <- function(name, to) {
    force(name)
    force(to)
    function(self, ...) py_getattr(part(self, to), name)(...)
  }
  from_reader <- c("read", "read1", "readinto", "readinto1", "readline", "peek", "readable")
  from_writer <- c("write", "flush", "writable")
  c(
    list(
      `__init__` = function(self, reader, writer, buffer_size = 8192L) {
        classes <- shared_io()
        assign(".reader", classes$BufferedReader(reader, buffer_size), envir = .subset2(self, "__dict__"))
        assign(".writer", classes$BufferedWriter(writer, buffer_size), envir = .subset2(self, "__dict__"))
        py_none()
      },
      close = function(self) {
        py_getattr(part(self, ".writer"), "close")()
        py_getattr(part(self, ".reader"), "close")()
      },
      closed = py_property(function(self) py_getattr(part(self, ".writer"), "closed"))
    ),
    stats::setNames(lapply(from_reader, forward, to = ".reader"), from_reader),
    stats::setNames(lapply(from_writer, forward, to = ".writer"), from_writer)
  )
}

# Methods of the binary files and of `BytesIO`.
binary_methods <- function(reads, writes) {
  method <- function(action, fn) {
    function(self, ...) {
      st <- need_state(self)
      check_file_open(st, action)
      fn(st, ...)
    }
  }
  into <- function(st, b) {
    view <- py_builtin_memoryview(b)
    if (.subset2(view, ".readonly")) {
      py_raise("TypeError", sprintf("readinto() argument must be read-write bytes-like object, not %s", type_label(b)))
    }
    bytes <- binary_read(st, buffer_length(view))
    view_setitem(view, py_slice(0L, length(bytes)), bytes)
    length(bytes)
  }
  answer <- function(value, method) {
    function(self) {
      st <- need_state(self)
      check_file_open(st, end = "")
      if (st$kind == "raw" && value) py_getattr(st$raw, method)() else value
    }
  }
  out <- list(
    close = function(self) close_state(need_state(self)),
    flush = method("flush", function(st) {
      if (st$kind == "raw") py_getattr(st$raw, "flush")()
      py_none()
    }),
    seek = method("seek", function(st, offset, whence = 0L) {
      binary_seek(st, as.double(index_value(offset)), as.integer(index_value(whence)))
    }),
    tell = function(self) {
      st <- need_state(self)
      check_file_open(st, end = if (st$kind == "memory") "." else "")
      if (st$kind == "raw") return(io_position(raw_position(st)))
      io_position(st$pos)
    },
    truncate = method("truncate", function(st, pos = NULL) {
      if (!can_write(st)) io_unsupported("truncate")
      binary_truncate(st, pos)
    }),
    fileno = function(self) {
      st <- need_state(self)
      check_file_open(st, end = "")
      if (st$kind == "raw") return(py_getattr(st$raw, "fileno")())
      if (st$kind != "file") io_unsupported("fileno")
      new_descriptor(st)
    },
    readable = answer(reads, "readable"),
    writable = answer(writes, "writable"),
    seekable = answer(TRUE, "seekable"),
    read = function(self, size = -1L) io_unsupported("read"),
    write = function(self, b) io_unsupported("write"),
    name = py_property(function(self) {
      st <- need_state(self)
      if (st$kind == "memory") io_no_attribute(self, "name")
      if (st$kind == "raw" && is.null(st$pipe)) py_getattr(st$raw, "name") else st$name
    }, function(self, value) {
      st <- need_state(self)
      if (st$kind != "file") io_no_attribute(self, "name")
      st$name <- value
      py_none()
    }),
    mode = py_property(function(self) {
      st <- need_state(self)
      if (st$kind == "memory") io_no_attribute(self, "mode")
      if (st$kind == "raw" && is.null(st$pipe)) py_getattr(st$raw, "mode") else st$mode
    }),
    `__repr__` = function(self) {
      st <- need_state(self)
      name <- cls_field(self$`__class__`, "name")
      if (st$kind == "raw" && is.null(st$pipe)) return(sprintf("<_io.%s>", name))
      if (st$kind == "memory") return(sprintf("<_io.%s object>", name))
      sprintf("<_io.%s name=%s>", name, py_repr(st$name))
    }
  )
  if (reads) {
    out$read <- method("read", function(st, size = -1L) {
      count <- size_argument(size)
      if (is.null(count) && !is.null(size) && st$kind != "memory" && size < -1L) {
        py_raise("ValueError", "read length must be non-negative or -1")
      }
      binary_read(st, count)
    })
    out$read1 <- method("read", function(st, size = -1L) {
      count <- size_argument(size)
      if (buffered(st) == 0) fill_buffer(st, 1)
      take_bytes(st, min(count, buffered(st)))
    })
    out$readline <- method("readline", function(st, size = -1L) binary_readline(st, size_argument(size)))
    out$readinto <- method("readinto", into)
    out$readinto1 <- out$readinto
    out$`__next__` <- function(self) {
      st <- need_state(self)
      check_file_open(st)
      line <- if (identical(cls_field(self$`__class__`, "module"), "_io")) {
        binary_readline(st)
      } else {
        py_getattr(self, "readline")()
      }
      if (length(line) == 0L) py_raise("StopIteration")
      line
    }
  }
  if (writes) {
    out$write <- method("write", function(st, b) {
      binary_write(st, need_bytes_like(b))
    })
  }
  out
}

peek_method <- function(self, size = 0L) {
  st <- need_state(self)
  check_file_open(st, "peek")
  if (buffered(st) == 0) fill_buffer(st, 1)
  st$buf[st$off + seq_len(buffered(st))]
}

io_no_attribute <- function(self, name) raise_no_attribute(unwrap_cls(self$`__class__`), name)

text_methods <- function() {
  text_of <- function(self) {
    st <- need_state(self)
    if (is.null(st$buffer)) py_raise("ValueError", "underlying buffer has been detached")
    st
  }
  is_closed <- function(st) st$closed || (!is.null(st$inner) && st$inner$closed)
  method <- function(fn) {
    function(self, ...) {
      st <- text_of(self)
      if (is_closed(st)) py_raise("ValueError", "I/O operation on closed file.")
      fn(st, ...)
    }
  }
  reading <- function(fn) {
    method(function(st, ...) {
      if (!is.null(st$inner) && !can_read(st$inner)) io_unsupported("not readable")
      fn(st, ...)
    })
  }
  field <- function(name) py_property(function(self) text_of(self)[[name]])
  ask_buffer <- function(name) {
    function(self) {
      st <- text_of(self)
      if (name == "readable" && is_closed(st)) py_raise("ValueError", "I/O operation on closed file")
      if (is.null(st$inner)) return(py_getattr(st$buffer, name)())
      switch(
        name,
        readable = can_read(st$inner), writable = !is_closed(st) && can_write(st$inner),
        seekable = is.null(st$inner$pipe)
      )
    }
  }
  list(
    `__init__` = function(self, buffer, encoding = NULL, errors = NULL, newline = NULL, line_buffering = FALSE,
                          write_through = FALSE) {
      option <- function(value, name) {
        if (is.null(value)) return(NULL)
        need_text(value, paste0("TextIOWrapper() argument '", name, "' must be str or None, not %s"))
      }
      set_state(self, text_state(buffer, option(encoding, "encoding"), option(errors, "errors"), check_newline(newline)))
    },
    read = reading(function(st, size = -1L) text_read(st, size_argument(size))),
    readline = reading(function(st, size = -1L) {
      if (is.null(size)) py_raise("TypeError", "'NoneType' object cannot be interpreted as an integer")
      text_readline(st, size_argument(size))
    }),
    write = method(function(st, s) {
      if (is.null(s)) py_raise("TypeError", "write() argument must be str, not None")
      text <- need_text(s, "write() argument must be str, not %s")
      if (!is.null(st$inner) && !can_write(st$inner)) io_unsupported("not writable")
      text_write(st, text)
    }),
    seek = method(text_seek),
    tell = method(function(st) io_position(text_tell(st))),
    truncate = method(function(st, pos = NULL) {
      if (is.null(st$inner)) return(py_getattr(st$buffer, "truncate")(pos))
      if (!can_write(st$inner)) io_unsupported("truncate")
      if (is.null(pos)) pos <- io_position(text_tell(st))
      binary_truncate(st$inner, pos)
    }),
    fileno = method(function(st) py_getattr(st$buffer, "fileno")()),
    flush = method(function(st) {
      if (is.null(st$inner)) py_getattr(st$buffer, "flush")()
      py_none()
    }),
    close = function(self) {
      st <- need_state(self)
      if (!is.null(st$buffer) && !is_closed(st)) {
        if (is.null(st$inner)) py_getattr(st$buffer, "close")() else close_state(st$inner)
      }
      st$closed <- TRUE
      py_none()
    },
    detach = function(self) {
      st <- text_of(self)
      buffer <- st$buffer
      if (!is.null(st$inner)) st$inner$pos <- text_tell(st)
      st$buffer <- NULL
      buffer
    },
    reconfigure = function(self, encoding = NULL, errors = NULL, newline = missing_sentinel, line_buffering = NULL,
                           write_through = NULL) {
      st <- text_of(self)
      if (!is.null(encoding)) {
        if (length(st$buf) > 0L) io_unsupported("It is not possible to set the encoding or newline of stream after the first read")
        st$codec <- norm_codec(encoding)
        st$active <- codec_without_bom(raw(), st$codec)$codec
        st$encoding <- encoding
      }
      if (!is.null(errors)) st$errors <- errors
      if (!inherits(newline, "pyrt_missing")) st$newline <- check_newline(newline)
      py_none()
    },
    closed = py_property(function(self) is_closed(text_of(self))),
    readable = ask_buffer("readable"),
    writable = ask_buffer("writable"),
    seekable = ask_buffer("seekable"),
    `__next__` = function(self) {
      st <- text_of(self)
      if (is_closed(st)) py_raise("ValueError", "I/O operation on closed file.")
      if (!is.null(st$inner) && !can_read(st$inner)) io_unsupported("not readable")
      st$telling <- FALSE
      line <- if (identical(cls_field(self$`__class__`, "module"), "_io")) {
        text_readline(st)
      } else {
        py_getattr(self, "readline")()
      }
      if (nzchar(line)) return(line)
      st$telling <- TRUE
      py_raise("StopIteration")
    },
    buffer = field("buffer"),
    encoding = field("encoding"),
    errors = field("errors"),
    newlines = py_property(function(self) refuse_unsupported("TextIOWrapper.newlines")),
    line_buffering = FALSE,
    write_through = FALSE,
    name = py_property(function(self) py_getattr(text_of(self)$buffer, "name")),
    mode = py_property(function(self) {
      st <- text_of(self)
      if (is.null(st$mode)) io_no_attribute(self, "mode")
      st$mode
    }, function(self, value) {
      st <- text_of(self)
      st$mode <- value
    }),
    `__repr__` = function(self) {
      st <- text_of(self)
      name <- py_getattr_default(self, "name", NULL)
      sprintf(
        "<_io.TextIOWrapper%s%s encoding=%s>",
        if (is.null(name)) "" else paste0(" name=", py_repr(name)),
        if (is.null(st$mode)) "" else paste0(" mode=", py_repr(st$mode)), py_repr(st$encoding)
      )
    }
  )
}

string_io_methods <- function() {
  method <- function(fn) {
    function(self, ...) {
      st <- need_state(self)
      if (st$closed) py_raise("ValueError", "I/O operation on closed file")
      fn(st, ...)
    }
  }
  yes <- method(function(st) TRUE)
  list(
    `__init__` = function(self, initial_value = "", newline = "\n") {
      st <- string_state(check_newline(newline))
      if (!is.null(initial_value)) {
        string_write(st, need_text(initial_value, "initial_value must be str or None, not %s"))
        st$pos <- 0L
      }
      set_state(self, st)
    },
    getvalue = method(string_value),
    read = method(function(st, size = -1L) string_read(st, size_argument(size))),
    readline = method(function(st, size = -1L) string_readline(st, size_argument(size))),
    write = method(function(st, s) string_write(st, need_text(s, "string argument expected, got '%s'"))),
    seek = method(function(st, offset, whence = 0L) string_seek(st, offset, whence)),
    tell = method(function(st) st$pos),
    truncate = method(function(st, pos = NULL) {
      size <- if (is.null(pos)) st$pos else as.integer(index_value(pos))
      if (size < 0L) py_raise("ValueError", sprintf("Negative size value %d", size))
      if (size < st$size) {
        st$text <- substr(string_value(st), 1L, size)
        st$size <- size
      }
      size
    }),
    close = function(self) {
      st <- need_state(self)
      st$closed <- TRUE
      py_none()
    },
    readable = yes,
    writable = yes,
    seekable = yes,
    encoding = NULL,
    errors = NULL,
    line_buffering = FALSE
  )
}

io_classes <- function() {
  define <- function(name, bases, dict = list()) {
    cls <- py_class(name, bases, dict)
    assign("module", "_io", envir = unwrap_cls(cls))
    cls
  }
  builtin_file <- function(name, base, reads, writes, extra = list()) {
    define(name, list(base), c(utils::modifyList(binary_methods(reads, writes), extra), list(
      `__init__` = function(self, raw, buffer_size = NULL) {
        is_ours <- inherits(raw, "pyrt_instance") && identical(cls_field(raw$`__class__`, "module"), "_io")
        inner <- if (is_ours) io_state(raw)
        if (is.null(inner)) {
          if (reads && !writes && !py_bool(py_getattr(raw, "readable")())) py_raise("OSError", "File or stream is not readable.")
          if (writes && !py_bool(py_getattr(raw, "writable")())) py_raise("OSError", "File or stream is not writable.")
          inner <- raw_stream(raw)
        }
        set_state(self, inner)
      },
      raw = py_property(function(self) {
        st <- need_state(self)
        if (is.null(st$raw) || !is.null(st$pipe)) new_io_object("FileIO", st) else st$raw
      }),
      detach = function(self) {
        st <- need_state(self)
        out <- py_getattr(self, "raw")
        py_delattr(self, ".io")
        out
      }
    )))
  }
  base <- define("IOBase", list(), io_base_methods())
  raw_base <- define("RawIOBase", list(base), raw_methods())
  buffered_base <- define("BufferedIOBase", list(base), buffered_methods())
  pair <- define("BufferedRWPair", list(buffered_base), rw_pair_methods())
  text <- define("TextIOBase", list(base))
  for (cls in list(base, raw_base, buffered_base, text)) assign("module", "io", envir = unwrap_cls(cls))
  peek <- list(peek = peek_method)
  list(
    IOBase = base,
    RawIOBase = raw_base,
    BufferedIOBase = buffered_base,
    TextIOBase = text,
    UnsupportedOperation = py_class(
      "UnsupportedOperation", list(make_builtin_exc_class("OSError"), make_builtin_exc_class("ValueError"))
    ),
    FileIO = builtin_file("FileIO", raw_base, TRUE, TRUE),
    BufferedReader = builtin_file("BufferedReader", buffered_base, TRUE, FALSE, peek),
    BufferedWriter = builtin_file("BufferedWriter", buffered_base, FALSE, TRUE),
    BufferedRandom = builtin_file("BufferedRandom", buffered_base, TRUE, TRUE, peek),
    BufferedRWPair = pair,
    BytesIO = define("BytesIO", list(buffered_base), utils::modifyList(binary_methods(TRUE, TRUE), list(
      `__init__` = function(self, initial_bytes = raw()) {
        bytes <- if (is.null(initial_bytes)) raw() else need_bytes_like(initial_bytes)
        set_state(self, binary_state(memory_store(bytes), kind = "memory"))
      },
      getvalue = function(self) {
        st <- need_state(self)
        check_file_open(st)
        st$store$read(0, st$store$size())
      },
      getbuffer = function(self) {
        st <- need_state(self)
        check_file_open(st)
        # A view that cannot write, because it would not change the file.
        new_memoryview(st$store$read(0, st$store$size()), seq_len(st$store$size()), TRUE)
      }
    ))),
    StringIO = define("StringIO", list(text), string_io_methods()),
    TextIOWrapper = define("TextIOWrapper", list(text), text_methods())
  )
}

build_io_module <- function() {
  module_from_list(c(shared_io(), list(
    open = py_builtin("open"),
    text_encoding = function(encoding, stacklevel = 2L) if (is.null(encoding)) "locale" else encoding,
    DEFAULT_BUFFER_SIZE = 8192L,
    SEEK_SET = 0L, SEEK_CUR = 1L, SEEK_END = 2L
  )))
}

# ---- `open()` ----------------------------------------------------------------

parse_open_mode <- function(mode) {
  letters <- strsplit(mode, "")[[1L]]
  if (anyDuplicated(letters) || !all(letters %in% c("r", "w", "x", "a", "+", "t", "b"))) {
    py_raise("ValueError", sprintf("invalid mode: %s", py_repr(mode)))
  }
  binary <- "b" %in% letters
  if (binary && "t" %in% letters) py_raise("ValueError", "can't have text and binary mode at once")
  kind <- intersect(letters, c("r", "w", "x", "a"))
  if (length(kind) > 1L) py_raise("ValueError", "must have exactly one of create/read/write/append mode")
  list(kind = kind, plus = "+" %in% letters, binary = binary)
}

py_builtin_open <- function(file, mode = "r", buffering = -1L, encoding = NULL, errors = NULL, newline = NULL,
                            closefd = TRUE, opener = NULL) {
  descriptor <- if (is_int_like(data_of(file)) || is.logical(file)) as.integer(data_of(file))
  if (is.null(descriptor)) {
    if (!py_bool(closefd)) py_raise("ValueError", "Cannot use closefd=False with file name")
    name <- fs_path(file)
    path <- native_text(name)
  } else if (descriptor %in% 0:2) {
    refuse_unsupported("open() with the descriptor of a standard stream")
  }
  mode <- need_text(mode, "open() argument 'mode' must be str, not %s")
  option <- function(value, what) {
    if (is.null(value)) NULL else need_text(value, paste0("open() argument '", what, "' must be str or None, not %s"))
  }
  encoding <- option(encoding, "encoding")
  errors <- option(errors, "errors")
  parsed <- parse_open_mode(mode)
  if (parsed$binary) {
    for (extra in c("encoding", "errors", "newline")) {
      if (!is.null(get(extra))) {
        article <- if (extra == "newline") "a" else "an"
        py_raise("ValueError", sprintf("binary mode doesn't take %s %s argument", article, extra))
      }
    }
  }
  if (length(parsed$kind) == 0L) {
    py_raise("ValueError", "Must have exactly one of create/read/write/append mode and at most one plus")
  }
  if (buffering == 0L && !parsed$binary) py_raise("ValueError", "can't have unbuffered text I/O")

  flags <- paste0(parsed$kind, if (parsed$plus) "+")
  raw_mode <- paste0(if (parsed$kind == "w" && parsed$plus) "r" else parsed$kind, "b", if (parsed$plus) "+")
  if (is.null(descriptor) && !is.null(opener)) descriptor <- opener(name, opener_flags(parsed))
  if (is.null(descriptor)) {
    store <- file_store(path, flags)
    st <- binary_state(store, name, raw_mode, pos = if (parsed$kind == "a") store$size() else 0)
    st$path <- path
  } else {
    st <- state_of_descriptor(descriptor, raw_mode, closefd)
    if (is.null(opener)) st$name <- descriptor else st$name <- name
  }
  class_name <- if (buffering == 0L) {
    "FileIO"
  } else if (parsed$plus) {
    "BufferedRandom"
  } else if (parsed$kind == "r") {
    "BufferedReader"
  } else {
    "BufferedWriter"
  }
  binary <- new_io_object(class_name, st)
  if (parsed$binary) return(binary)
  text <- tryCatch(
    text_state(binary, encoding, errors, check_newline(newline)),
    error = function(e) {
      close_state(st)
      stop(e)
    }
  )
  text$mode <- mode
  new_io_object("TextIOWrapper", text)
}

# Flags with which `open()` calls an opener.
opener_flags <- function(parsed) {
  known <- open_flags()
  flags <- if (parsed$plus) known$O_RDWR else if (parsed$kind == "r") known$O_RDONLY else known$O_WRONLY
  extra <- switch(parsed$kind, r = character(), w = c("O_CREAT", "O_TRUNC"), a = c("O_CREAT", "O_APPEND"), x = c("O_CREAT", "O_EXCL"))
  for (flag in c(extra, if (on_windows()) c("O_BINARY", "O_NOINHERIT"))) flags <- bitwOr(flags, known[[flag]])
  flags
}

new_io_object <- function(class_name, st) {
  self <- new_instance(unwrap_cls(io_class(class_name)))
  set_state(self, st)
  self
}

# ---- `input()` and `sys.stdin` -----------------------------------------------

# `sys.stdin` reads the console in an interactive session and the standard input
# of the process otherwise.
console <- new.env(parent = emptyenv())

read_console_line <- function(prompt = "") {
  if (interactive()) return(paste0(readline(prompt), "\n"))
  if (nzchar(prompt)) cat(prompt)
  if (is.null(console$stdin)) console$stdin <- file("stdin", "r")
  line <- readLines(console$stdin, n = 1L, warn = FALSE)
  if (length(line) == 0L) "" else paste0(enc2utf8(line), "\n")
}

stdin_stream <- function() {
  readline <- function(self, size = -1L) read_console_line()
  cls <- py_class("TextIOWrapper", list(io_class("TextIOBase")), list(
    readline = readline,
    read = function(self, size = -1L) {
      if (!is.null(size_argument(size))) refuse_unsupported("sys.stdin.read(n)")
      paste(unlist(py_collect(self)), collapse = "")
    },
    readable = function(self) TRUE,
    isatty = function(self) interactive(),
    fileno = function(self) 0L,
    encoding = "utf-8",
    errors = "strict",
    name = "<stdin>",
    mode = "r"
  ))
  console$stream <- cls()
  console$stream
}

py_builtin_input <- function(prompt = "") {
  prompt <- py_str(prompt)
  sys_module <- py_stdlib("sys")
  stream <- sys_module$stdin
  line <- if (identical(stream, console$stream)) {
    read_console_line(prompt)
  } else {
    if (is.null(stream)) py_raise("RuntimeError", "input(): lost sys.stdin")
    if (nzchar(prompt)) py_builtin("print")(prompt, end = "")
    py_getattr(stream, "readline")()
  }
  if (!nzchar(line)) py_raise("EOFError", "EOF when reading a line")
  sub("\n$", "", line)
}
