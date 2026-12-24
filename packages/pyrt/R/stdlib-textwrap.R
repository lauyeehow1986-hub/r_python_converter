# The `textwrap` module.

# Splits text into words, the parts of hyphenated words, dashes and white space.
wrap_chunks_of <- function(text, break_on_hyphens) {
  if (!nzchar(text)) return(character())
  space <- "[\t\n\v\f\r ]"
  pattern <- if (break_on_hyphens) {
    word <- "[^\t\n\v\f\r ]"
    letter <- "[^\\d\\W]"
    punct <- "[\\w!\"'&.,?]"
    paste0(
      "(*UCP)(?:", space, "+|(?<=", punct, ")-{2,}(?=\\w)|", word, "+?(?:-(?:(?<=", letter, "{2}-)|(?<=",
      letter, "-", letter, "-))(?=", letter, "-?", letter, ")|(?=", space, "|\\z)|(?<=", punct, ")(?=-{2,}\\w)))"
    )
  } else {
    paste0(space, "+")
  }
  text <- enc2utf8(text)
  found <- gregexpr(pattern, text, perl = TRUE)[[1L]]
  if (found[[1L]] == -1L) return(text)
  chunks <- regmatches(text, list(found))[[1L]]
  between <- regmatches(text, list(found), invert = TRUE)[[1L]]
  chunks <- c(rbind(between, c(chunks, "")))
  chunks[nzchar(chunks)]
}

is_blank <- function(x) !nzchar(py_str_method(x, "strip")())

wrap_lines <- function(chunks, options) {
  width <- options$width
  placeholder <- options$placeholder
  max_lines <- options$max_lines
  if (width <= 0L) py_raise("ValueError", sprintf("invalid width %s (must be > 0)", py_repr(width)))
  if (!is.null(max_lines)) {
    indent <- if (max_lines > 1L) options$subsequent_indent else options$initial_indent
    if (nchar(indent) + nchar(py_str_method(placeholder, "lstrip")()) > width) {
      py_raise("ValueError", "placeholder too large for max width")
    }
  }

  lines <- character()
  while (length(chunks) > 0L) {
    indent <- if (length(lines) > 0L) options$subsequent_indent else options$initial_indent
    room <- width - nchar(indent)
    if (options$drop_whitespace && length(lines) > 0L && is_blank(chunks[[1L]])) chunks <- chunks[-1L]
    fits <- sum(cumprod(cumsum(nchar(chunks)) <= room))
    line <- chunks[seq_len(fits)]
    if (fits > 0L) chunks <- chunks[-seq_len(fits)]
    used <- sum(nchar(line))

    # The next chunk does not fit on any line.
    if (length(chunks) > 0L && nchar(chunks[[1L]]) > room) {
      left <- if (room < 1L) 1L else room - used
      if (options$break_long_words && left > 0L) {
        chunk <- chunks[[1L]]
        end <- left
        if (options$break_on_hyphens) {
          hyphens <- gregexpr("-", substr(chunk, 1L, left), fixed = TRUE)[[1L]]
          last <- hyphens[[length(hyphens)]]
          if (last > 1L && grepl("[^-]", substr(chunk, 1L, last - 1L))) end <- last
        }
        line <- c(line, substr(chunk, 1L, end))
        chunks[[1L]] <- substr(chunk, end + 1L, nchar(chunk))
      } else if (length(line) == 0L) {
        line <- chunks[[1L]]
        chunks <- chunks[-1L]
      }
    }
    if (options$drop_whitespace && length(line) > 0L && is_blank(line[[length(line)]])) line <- line[-length(line)]
    if (length(line) == 0L) next

    is_last <- length(chunks) == 0L || (options$drop_whitespace && length(chunks) == 1L && is_blank(chunks[[1L]]))
    if (is.null(max_lines) || length(lines) + 1L < max_lines || (is_last && sum(nchar(line)) <= room)) {
      lines <- c(lines, paste0(indent, paste(line, collapse = "")))
      next
    }
    # The text ends here, with the placeholder after the last word that fits.
    while (length(line) > 0L &&
             (is_blank(line[[length(line)]]) || sum(nchar(line)) + nchar(placeholder) > room)) {
      line <- line[-length(line)]
    }
    if (length(line) > 0L) return(c(lines, paste0(indent, paste(line, collapse = ""), placeholder)))
    if (length(lines) > 0L) {
      previous <- py_str_method(lines[[length(lines)]], "rstrip")()
      if (nchar(previous) + nchar(placeholder) <= width) {
        lines[[length(lines)]] <- paste0(previous, placeholder)
        return(lines)
      }
    }
    return(c(lines, paste0(indent, py_str_method(placeholder, "lstrip")())))
  }
  lines
}

text_wrapper_class <- function() {
  flags <- c(
    "expand_tabs", "replace_whitespace", "fix_sentence_endings", "break_long_words", "drop_whitespace",
    "break_on_hyphens"
  )
  settings <- c("width", "initial_indent", "subsequent_indent", flags, "tabsize", "max_lines", "placeholder")
  options_of <- function(self) {
    options <- lapply(stats::setNames(settings, settings), function(name) py_getattr(self, name))
    options[flags] <- lapply(options[flags], py_bool)
    options
  }

  py_class("TextWrapper", list(), list(
    `__init__` = function(self, width = 70L, initial_indent = "", subsequent_indent = "", expand_tabs = TRUE,
                          replace_whitespace = TRUE, fix_sentence_endings = FALSE, break_long_words = TRUE,
                          drop_whitespace = TRUE, break_on_hyphens = TRUE, tabsize = 8L, max_lines = NULL,
                          placeholder = " [...]") {
      for (name in settings) py_setattr(self, name, get(name, inherits = FALSE))
      py_none()
    },
    `_munge_whitespace` = function(self, text) {
      options <- options_of(self)
      if (options$expand_tabs) text <- py_str_method(text, "expandtabs")(options$tabsize)
      if (options$replace_whitespace) text <- gsub("[\t\n\v\f\r]", " ", text)
      text
    },
    `_split` = function(self, text) {
      py_list(as.list(wrap_chunks_of(text, options_of(self)$break_on_hyphens)))
    },
    `_split_chunks` = function(self, text) {
      py_getattr(self, "_split")(py_getattr(self, "_munge_whitespace")(text))
    },
    wrap = function(self, text) {
      options <- options_of(self)
      chunks <- vapply(py_collect(py_getattr(self, "_split_chunks")(data_of(text))), identity, character(1))
      if (options$fix_sentence_endings) {
        ends <- which(grepl("[a-z][.!?][\"']?$", chunks))
        after <- ends[ends < length(chunks)] + 1L
        after <- after[chunks[after] == " "]
        chunks[after] <- "  "
      }
      py_list(as.list(wrap_lines(chunks, options)))
    },
    fill = function(self, text) {
      paste(vapply(py_collect(py_getattr(self, "wrap")(text)), identity, character(1)), collapse = "\n")
    }
  ))
}

text_wrap <- function(text, width, ..., run, class) run(class(width = width, ...), text)

build_textwrap_module <- function() {
  split_lines <- function(text) py_collect(py_str_method(text, "splitlines")(TRUE))
  wrapper <- text_wrapper_class()
  make_mod_env(
    TextWrapper = wrapper,
    wrap = function(text, width = 70L, ...) {
      text_wrap(text, width, ..., run = function(object, text) py_getattr(object, "wrap")(text), class = wrapper)
    },
    fill = function(text, width = 70L, ...) {
      text_wrap(text, width, ..., run = function(object, text) py_getattr(object, "fill")(text), class = wrapper)
    },
    shorten = function(text, width, ...) {
      words <- py_str_method(text, "split")()
      text_wrap(
        paste(vapply(py_collect(words), identity, character(1)), collapse = " "), width, max_lines = 1L, ...,
        run = function(object, text) py_getattr(object, "fill")(text), class = wrapper
      )
    },
    dedent = function(text) {
      text <- data_of(text)
      if (!nzchar(text)) return("")
      lines <- strsplit(paste0(text, "\n"), "\n", fixed = TRUE)[[1L]]
      blank <- grepl("^[ \t\r\f\v]*$", lines)
      lines[blank] <- ""
      margins <- regmatches(lines[!blank], regexpr("^[ \t]*", lines[!blank]))
      if (length(margins) == 0L) return(paste(lines, collapse = "\n"))
      margin <- margins[[1L]]
      while (!all(startsWith(margins, margin))) margin <- substr(margin, 1L, nchar(margin) - 1L)
      lines[!blank] <- substring(lines[!blank], nchar(margin) + 1L)
      paste(lines, collapse = "\n")
    },
    indent = function(text, prefix, predicate = NULL) {
      if (is.null(predicate)) predicate <- function(line) grepl("[^[:space:]]", line)
      lines <- vapply(split_lines(text), function(line) {
        if (py_bool(predicate(line))) paste0(prefix, line) else line
      }, character(1))
      paste(lines, collapse = "")
    }
  )
}
