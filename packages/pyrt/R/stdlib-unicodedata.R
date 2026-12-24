# The `unicodedata` module. Its tables are in `sysdata.rda`, which
# tools/unicode-data.R makes from CPython's.

unicode_cache <- new.env(parent = emptyenv())

unicode_table <- function(name, make) {
  if (is.null(unicode_cache[[name]])) assign(name, make(), envir = unicode_cache)
  unicode_cache[[name]]
}

unicode_names <- function() {
  unicode_table("names", function() strsplit(unicode_data$names, "\n", fixed = TRUE)[[1L]])
}

# Value of a property for each code point.
unicode_property <- function(property, points) {
  runs <- unicode_data$runs[[property]]
  runs$levels[runs$level[findInterval(points, runs$start)]]
}

hangul <- list(
  first = 0xac00L, last = 0xd7a3L, lead = 0x1100L, vowel = 0x1161L, tail = 0x11a7L,
  leads = c("G", "GG", "N", "D", "DD", "R", "M", "B", "BB", "S", "SS", "", "J", "JJ", "C", "K", "T", "P", "H"),
  vowels = c("A", "AE", "YA", "YAE", "EO", "E", "YEO", "YE", "O", "WA", "WAE", "OE", "YO", "U", "WEO", "WE", "WI",
             "YU", "EU", "YI", "I"),
  tails = c("", "G", "GG", "GS", "N", "NJ", "NH", "D", "L", "LG", "LM", "LB", "LS", "LT", "LP", "LH", "M", "B", "BS",
            "S", "SS", "NG", "J", "C", "K", "T", "P", "H")
)

is_hangul <- function(point) point >= hangul$first && point <= hangul$last

# Zero-based numbers of the lead, vowel and tail of a Hangul syllable.
hangul_parts <- function(point) {
  index <- point - hangul$first
  c(index %/% 588L, index %% 588L %/% 28L, index %% 28L)
}

is_ideograph <- function(point) {
  i <- findInterval(point, unicode_data$ideographs$first)
  i > 0L && point <= unicode_data$ideographs$last[[i]]
}

# Name of a code point, or `NULL`.
unicode_name <- function(point) {
  if (is_hangul(point)) {
    parts <- hangul_parts(point) + 1L
    return(paste0("HANGUL SYLLABLE ", hangul$leads[[parts[[1L]]]], hangul$vowels[[parts[[2L]]]], hangul$tails[[parts[[3L]]]]))
  }
  if (is_ideograph(point)) return(sprintf("CJK UNIFIED IDEOGRAPH-%X", point))
  i <- match(point, unicode_data$name_points)
  if (!is.na(i)) unicode_names()[[i]]
}

# Code point with a name, or `NA`. Aliases and named sequences are not known.
unicode_lookup <- function(name) {
  name <- toupper(name)
  if (grepl("^CJK UNIFIED IDEOGRAPH-[0-9A-F]{4,5}$", name)) {
    point <- strtoi(sub(".*-", "", name), 16L)
    return(if (is_ideograph(point)) point else NA_integer_)
  }
  if (startsWith(name, "HANGUL SYLLABLE ")) {
    syllables <- unicode_table("syllables", function() {
      as.vector(outer(hangul$tails, as.vector(outer(hangul$vowels, hangul$leads, function(v, l) paste0(l, v))),
                      function(t, lv) paste0(lv, t)))
    })
    return(hangul$first + match(sub("HANGUL SYLLABLE ", "", name, fixed = TRUE), syllables) - 1L)
  }
  unicode_data$name_points[match(name, unicode_names())]
}

unicode_decomposition <- function(point) {
  if (is_hangul(point)) {
    parts <- hangul_parts(point) + c(hangul$lead, hangul$vowel, hangul$tail)
    return(paste(sprintf("%04X", parts[parts != hangul$tail]), collapse = " "))
  }
  i <- match(point, unicode_data$decomposition_points)
  if (is.na(i)) return("")
  unicode_table("decompositions", function() strsplit(unicode_data$decompositions, "\n", fixed = TRUE)[[1L]])[[i]]
}

# The code points that `point` stands for, taken apart as far as possible.
decompose_point <- function(point, compatible) {
  text <- unicode_decomposition(point)
  if (!nzchar(text) || (startsWith(text, "<") && !compatible)) return(point)
  parts <- strtoi(strsplit(sub("^<[^>]*> ", "", text), " ", fixed = TRUE)[[1L]], 16L)
  unlist(lapply(parts, decompose_point, compatible = compatible))
}

decompose_points <- function(points, compatible) {
  apart <- points %in% unicode_data$decomposition_points | (points >= hangul$first & points <= hangul$last)
  if (any(apart)) {
    pieces <- as.list(points)
    pieces[apart] <- lapply(points[apart], decompose_point, compatible = compatible)
    points <- unlist(pieces)
  }
  # Each run of combining characters is sorted by its combining class.
  class <- as.integer(unicode_property("combining", points))
  if (all(class == 0L)) return(points)
  points[order(cumsum(class == 0L), class)]
}

join_points <- function(first, second) {
  lead <- first - hangul$lead
  vowel <- second - hangul$vowel
  if (lead >= 0L && lead < 19L && vowel >= 0L && vowel < 21L) return(hangul$first + (lead * 21L + vowel) * 28L)
  tail <- second - hangul$tail
  if (is_hangul(first) && (first - hangul$first) %% 28L == 0L && tail > 0L && tail < 28L) return(first + tail)
  pairs <- unicode_table("pairs", function() {
    joined <- as.list(unicode_data$compositions$joined)
    names(joined) <- paste(unicode_data$compositions$first, unicode_data$compositions$second)
    list2env(joined, parent = emptyenv())
  })
  pairs[[paste(first, second)]]
}

compose_points <- function(points) {
  if (length(points) < 2L) return(points)
  class <- as.integer(unicode_property("combining", points))
  keep <- rep(TRUE, length(points))
  starter <- if (class[[1L]] == 0L) 1L else 0L
  last_class <- if (starter > 0L) 0L else 256L
  for (i in seq_along(points)[-1L]) {
    if (starter > 0L && (last_class < class[[i]] || last_class == 0L)) {
      joined <- join_points(points[[starter]], points[[i]])
      if (!is.null(joined)) {
        points[[starter]] <- joined
        keep[[i]] <- FALSE
        next
      }
    }
    if (class[[i]] == 0L) starter <- i
    last_class <- class[[i]]
  }
  points[keep]
}

unicode_normalize <- function(form, text) {
  form <- data_of(form)
  if (!form %in% c("NFC", "NFD", "NFKC", "NFKD")) py_raise("ValueError", "invalid normalization form")
  text <- enc2utf8(data_of(text))
  if (!grepl("[^\\x01-\\x7f]", text, perl = TRUE)) return(text)
  points <- decompose_points(utf8ToInt(text), compatible = grepl("K", form, fixed = TRUE))
  if (endsWith(form, "C")) points <- compose_points(points)
  intToUtf8(points)
}

build_unicodedata_module <- function() {
  point_of <- function(fn, chr) {
    chr <- data_of(chr)
    if (!is.character(chr)) {
      py_raise("TypeError", sprintf("%s() argument%s must be a unicode character, not %s", fn,
                                    if (fn %in% c("name", "decimal", "digit", "numeric")) " 1" else "", type_label(chr)))
    }
    point <- utf8ToInt(enc2utf8(chr))
    if (length(point) != 1L) {
      py_raise("TypeError", sprintf(
        "%s(): argument%s must be a unicode character, not a string of length %d", fn,
        if (fn %in% c("name", "decimal", "digit", "numeric")) " 1" else "", length(point)
      ))
    }
    point
  }
  property <- function(name, convert = identity) {
    function(chr) convert(unicode_property(name, point_of(name, chr)))
  }
  number <- function(name, convert, message) {
    function(chr, default = missing_sentinel) {
      value <- unicode_property(name, point_of(name, chr))
      if (nzchar(value)) return(convert(value))
      if (inherits(default, "pyrt_missing")) py_raise("ValueError", message)
      default
    }
  }

  make_mod_env(
    unidata_version = unicode_data$version,
    name = function(chr, default = missing_sentinel) {
      name <- unicode_name(point_of("name", chr))
      if (!is.null(name)) return(name)
      if (inherits(default, "pyrt_missing")) py_raise("ValueError", "no such name")
      default
    },
    lookup = function(name) {
      point <- unicode_lookup(data_of(name))
      if (is.na(point)) py_raise("KeyError", sprintf("undefined character name '%s'", name))
      intToUtf8(point)
    },
    category = property("category"),
    bidirectional = property("bidirectional"),
    combining = property("combining", as.integer),
    mirrored = property("mirrored", as.integer),
    east_asian_width = property("east_asian_width"),
    decomposition = function(chr) unicode_decomposition(point_of("decomposition", chr)),
    decimal = number("decimal", as.integer, "not a decimal"),
    digit = number("digit", as.integer, "not a digit"),
    numeric = number("numeric", as.numeric, "not a numeric character"),
    normalize = function(form, unistr) unicode_normalize(form, unistr),
    is_normalized = function(form, unistr) identical(unicode_normalize(form, unistr), enc2utf8(data_of(unistr)))
  )
}
