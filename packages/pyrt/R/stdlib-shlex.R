# The `shlex` module: splitting text in the way a Unix shell does.

shlex_word_chars <- function(posix) {
  basic <- c(letters, LETTERS, 0:9, "_")
  # The letters of Latin-1, which leave out the signs for "times" and "divide".
  latin <- if (posix) intToUtf8(c(0xdf:0xf6, 0xf8:0xff, 0xc0:0xd6, 0xd8:0xde), multiple = TRUE)
  paste(c(basic, latin), collapse = "")
}

# Reads one token. `lex` holds the attributes of the `shlex` object. Its `state`
# is `NULL` at the end of the input, " " between tokens, "a" in a word, "c" in a
# run of punctuation, or the quote or escape character that is open.
shlex_read_token <- function(lex) {
  among <- function(char, set) grepl(char, set, fixed = TRUE)
  posix <- py_bool(lex$posix)
  punctuation <- lex$`_punctuation_chars`
  has_punctuation <- nzchar(punctuation)
  quoted <- FALSE
  before_escape <- " "
  has_token <- function() nzchar(lex$token) || (posix && quoted)
  add <- function(char) lex$token <- paste0(lex$token, char)
  skip_comment <- function() {
    py_getattr(lex$instream, "readline")()
    lex$lineno <- py_add(lex$lineno, 1L)
  }

  repeat {
    char <- if (has_punctuation && py_bool(lex$`_pushback_chars`)) {
      py_getattr(lex$`_pushback_chars`, "pop")()
    } else {
      py_getattr(lex$instream, "read")(1L)
    }
    if (char == "\n") lex$lineno <- py_add(lex$lineno, 1L)
    state <- lex$state
    if (is.null(state)) {
      lex$token <- ""
      break
    }
    at_end <- !nzchar(char)

    if (state == " ") {
      if (at_end) {
        lex$state <- NULL
        break
      }
      if (among(char, lex$whitespace)) {
        if (has_token()) break
      } else if (among(char, lex$commenters)) {
        skip_comment()
      } else if (posix && among(char, lex$escape)) {
        before_escape <- "a"
        lex$state <- char
      } else if (among(char, lex$wordchars)) {
        lex$token <- char
        lex$state <- "a"
      } else if (among(char, punctuation)) {
        lex$token <- char
        lex$state <- "c"
      } else if (among(char, lex$quotes)) {
        if (!posix) lex$token <- char
        lex$state <- char
      } else {
        lex$token <- char
        if (!py_bool(lex$whitespace_split)) break
        lex$state <- "a"
      }
    } else if (among(state, lex$quotes)) {
      quoted <- TRUE
      if (at_end) py_raise("ValueError", "No closing quotation")
      if (char == state) {
        if (!posix) {
          add(char)
          lex$state <- " "
          break
        }
        lex$state <- "a"
      } else if (posix && among(char, lex$escape) && among(state, lex$escapedquotes)) {
        before_escape <- state
        lex$state <- char
      } else {
        add(char)
      }
    } else if (among(state, lex$escape)) {
      if (at_end) py_raise("ValueError", "No escaped character")
      # Within quotes, only the quote and the escape character can be escaped.
      if (among(before_escape, lex$quotes) && char != state && char != before_escape) add(state)
      add(char)
      lex$state <- before_escape
    } else {
      if (at_end) {
        lex$state <- NULL
        break
      }
      if (among(char, lex$whitespace)) {
        lex$state <- " "
        if (has_token()) break
      } else if (among(char, lex$commenters)) {
        skip_comment()
        if (posix) {
          lex$state <- " "
          if (has_token()) break
        }
      } else if (state == "c") {
        if (!among(char, punctuation)) {
          py_getattr(lex$`_pushback_chars`, "append")(char)
          lex$state <- " "
          break
        }
        add(char)
      } else if (posix && among(char, lex$quotes)) {
        lex$state <- char
      } else if (posix && among(char, lex$escape)) {
        before_escape <- "a"
        lex$state <- char
      } else if (among(char, lex$wordchars) || among(char, lex$quotes) ||
                 (py_bool(lex$whitespace_split) && !among(char, punctuation))) {
        add(char)
      } else {
        if (has_punctuation) {
          py_getattr(lex$`_pushback_chars`, "append")(char)
        } else {
          py_getattr(lex$pushback, "appendleft")(char)
        }
        lex$state <- " "
        if (has_token()) break
      }
    }
  }

  token <- lex$token
  lex$token <- ""
  if (posix && !quoted && !nzchar(token)) NULL else token
}

build_shlex_module <- function() {
  attributes_of <- function(self) .subset2(self, "__dict__")
  deque <- function() py_call(py_stdlib("collections")$deque)
  text_stream <- function(stream) if (is.character(stream)) io_class("StringIO")(stream) else stream

  shlex <- py_class("shlex", list(), list(
    `__init__` = function(self, instream = NULL, infile = NULL, posix = FALSE, punctuation_chars = FALSE) {
      lex <- attributes_of(self)
      lex$instream <- if (is.null(instream)) stdin_stream() else text_stream(instream)
      lex$infile <- if (is.null(instream)) NULL else infile
      lex$posix <- posix
      posix <- py_bool(posix)
      lex$eof <- if (posix) NULL else ""
      lex$commenters <- "#"
      lex$whitespace <- " \t\r\n"
      lex$whitespace_split <- FALSE
      lex$quotes <- "'\""
      lex$escape <- "\\"
      lex$escapedquotes <- "\""
      lex$state <- " "
      lex$pushback <- deque()
      lex$lineno <- 1L
      lex$debug <- 0L
      lex$token <- ""
      lex$filestack <- deque()
      lex$source <- NULL
      punctuation <- if (isTRUE(punctuation_chars)) "();<>|&" else punctuation_chars
      if (!py_bool(punctuation)) punctuation <- ""
      lex$`_punctuation_chars` <- punctuation
      words <- shlex_word_chars(posix)
      if (nzchar(punctuation)) {
        lex$`_pushback_chars` <- deque()
        words <- paste0(words, "~-./*?=")
        words <- paste(setdiff(str_chars(words), str_chars(punctuation)), collapse = "")
      }
      lex$wordchars <- words
      py_none()
    },
    punctuation_chars = py_property(function(self) attributes_of(self)$`_punctuation_chars`),
    push_token = function(self, tok) {
      py_getattr(attributes_of(self)$pushback, "appendleft")(tok)
      py_none()
    },
    push_source = function(self, newstream, newfile = NULL) {
      lex <- attributes_of(self)
      py_getattr(lex$filestack, "appendleft")(py_tuple(list(lex$infile, lex$instream, lex$lineno)))
      lex$infile <- newfile
      lex$instream <- text_stream(newstream)
      lex$lineno <- 1L
      py_none()
    },
    pop_source = function(self) {
      lex <- attributes_of(self)
      py_getattr(lex$instream, "close")()
      previous <- coerce_items(py_getattr(lex$filestack, "popleft")())
      lex$infile <- previous[[1L]]
      lex$instream <- previous[[2L]]
      lex$lineno <- previous[[3L]]
      lex$state <- " "
      py_none()
    },
    get_token = function(self) {
      lex <- attributes_of(self)
      if (py_bool(lex$pushback)) return(py_getattr(lex$pushback, "popleft")())
      token <- py_getattr(self, "read_token")()
      while (!is.null(lex$source) && py_eq(token, lex$source)) {
        included <- py_getattr(self, "sourcehook")(py_getattr(self, "read_token")())
        if (py_bool(included)) {
          included <- coerce_items(included)
          py_getattr(self, "push_source")(included[[2L]], included[[1L]])
        }
        token <- py_getattr(self, "get_token")()
      }
      while (py_eq(token, lex$eof)) {
        if (!py_bool(lex$filestack)) return(lex$eof)
        py_getattr(self, "pop_source")()
        token <- py_getattr(self, "get_token")()
      }
      token
    },
    read_token = function(self) shlex_read_token(attributes_of(self)),
    sourcehook = function(self, newfile) {
      if (startsWith(newfile, "\"")) newfile <- substr(newfile, 2L, nchar(newfile) - 1L)
      path <- py_stdlib("os")$path
      infile <- attributes_of(self)$infile
      if (is.character(infile) && !path$isabs(newfile)) newfile <- path$join(path$dirname(infile), newfile)
      py_tuple(list(newfile, py_builtin_open(newfile, "r")))
    },
    error_leader = function(self, infile = NULL, lineno = NULL) {
      lex <- attributes_of(self)
      sprintf(
        "\"%s\", line %s: ", py_str(if (is.null(infile)) lex$infile else infile),
        py_str(if (is.null(lineno)) lex$lineno else lineno)
      )
    },
    `__iter__` = function(self) self,
    `__next__` = function(self) {
      token <- py_getattr(self, "get_token")()
      if (py_eq(token, attributes_of(self)$eof)) py_raise("StopIteration")
      token
    }
  ))

  quote <- function(s) {
    if (!nzchar(s)) return("''")
    if (!grepl("[^A-Za-z0-9_@%+=:,./-]", s, perl = TRUE)) return(s)
    paste0("'", gsub("'", "'\"'\"'", s, fixed = TRUE), "'")
  }

  make_mod_env(
    shlex = shlex,
    split = function(s, comments = FALSE, posix = TRUE) {
      if (is.null(s)) py_raise("ValueError", "s argument must not be None")
      lexer <- shlex(s, posix = posix)
      lex <- attributes_of(lexer)
      lex$whitespace_split <- TRUE
      if (!py_bool(comments)) lex$commenters <- ""
      py_list(py_collect(lexer))
    },
    quote = quote,
    join = function(split_command) paste(vapply(py_collect(split_command), quote, character(1)), collapse = " ")
  )
}
