# `datetime`. A moment is stored as a day number, a second and a microsecond.
# One count of microseconds would not fit a double exactly.

us_per_day <- 86400000000

is_leap_year <- function(year) {
  (year %% 4L == 0L && year %% 100L != 0L) || year %% 400L == 0L
}

days_in_month <- function(year, month) {
  if (month == 2L && is_leap_year(year)) return(29L)
  c(31L, 28L, 31L, 30L, 31L, 30L, 31L, 31L, 30L, 31L, 30L, 31L)[[month]]
}

# Day number in the proleptic Gregorian calendar, in which 0001-01-01 is day 1.
ymd_to_ordinal <- function(year, month, day) {
  before <- year - 1L
  days <- before * 365L + before %/% 4L - before %/% 100L + before %/% 400L
  for (m in seq_len(month - 1L)) days <- days + days_in_month(year, m)
  as.integer(days + day)
}

ordinal_to_ymd <- function(ordinal) {
  if (ordinal < 1 || ordinal > 3652059) py_raise("OverflowError", "date value out of range")
  parts <- as.POSIXlt(as.Date(ordinal - 719163, origin = "1970-01-01"))
  list(as.integer(parts$year + 1900L), as.integer(parts$mon + 1L), as.integer(parts$mday))
}

weekday_names <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")

date_field <- function(obj, name, default = NULL) {
  get0(name, envir = .subset2(obj, "__dict__"), inherits = FALSE, ifnotfound = default)
}

set_fields <- function(obj, ...) {
  values <- list(...)
  for (name in names(values)) py_setattr(obj, name, values[[name]])
  py_none()
}

# Checks that `value` is a whole number from `low` to `high`.
date_part <- function(value, name, low, high) {
  if (inherits(value, "pyrt_instance")) value <- index_value(value)
  if (!(is.logical(value) || is_int_like(value) || (is.numeric(value) && isTRUE(value == trunc(value))))) {
    py_raise("TypeError", sprintf("'%s' object cannot be interpreted as an integer", type_label(value)))
  }
  if (value < low || value > high) {
    py_raise("ValueError", sprintf("%s must be in %s..%s, not %s", name, low, high, py_str(value)))
  }
  as.integer(value)
}

# Which of two equal local times is meant, when clocks were set back in between.
need_fold <- function(fold) {
  if (inherits(fold, "pyrt_instance")) fold <- index_value(fold)
  if (!is_int_like(fold) && !is.logical(fold)) {
    py_raise("TypeError", sprintf("'%s' object cannot be interpreted as an integer", type_label(fold)))
  }
  if (!fold %in% 0:1) py_raise("ValueError", paste("fold must be either 0 or 1, not", py_str(fold)))
  as.integer(fold)
}

# "datetime.date", or the plain name for a subclass.
datetime_type_name <- function(obj, builtin) {
  name <- py_getattr(py_type(obj), "__name__")
  if (name == builtin) paste0("datetime.", name) else name
}

# The six comparison methods and `__hash__`. `sort_key(x, other)` returns the
# numbers to compare, or `NULL` if `x` and `other` have no common order.
# `never_equal(x, other)` is true for moments that equal none in another time zone.
comparison_methods <- function(comparable, sort_key, mixed_error = NULL, never_equal = function(x, other) FALSE) {
  difference <- function(self, other) {
    keys <- list(sort_key(self, other), sort_key(other, self))
    if (is.null(keys[[1L]]) || is.null(keys[[2L]])) return(NULL)
    unequal <- which(keys[[1L]] != keys[[2L]])
    if (length(unequal) == 0L) 0 else sign(keys[[1L]][[unequal[[1L]]]] - keys[[2L]][[unequal[[1L]]]])
  }
  ordering <- function(test) {
    force(test)
    function(self, other) {
      if (!comparable(self, other)) return(not_implemented)
      diff <- difference(self, other)
      if (is.null(diff)) py_raise("TypeError", mixed_error)
      test(diff)
    }
  }
  list(
    `__eq__` = function(self, other) {
      if (!comparable(self, other)) return(not_implemented)
      !never_equal(self, other) && identical(difference(self, other), 0)
    },
    `__lt__` = ordering(function(diff) diff < 0),
    `__le__` = ordering(function(diff) diff <= 0),
    `__gt__` = ordering(function(diff) diff > 0),
    `__ge__` = ordering(function(diff) diff >= 0),
    `__hash__` = function(self) py_builtin_hash(py_tuple(as.list(sort_key(self, self, TRUE))))
  )
}

# The parts of a moment as `pickle` stores them: the class, the fields as bytes,
# and the time zone if there is one.
packed_reduce <- function(self, fields) {
  zone <- date_field(self, "tzinfo")
  py_tuple(list(py_type(self), py_tuple(c(list(as.raw(fields)), if (!is.null(zone)) list(zone)))))
}

packed_year <- function(self) {
  year <- date_field(self, "year")
  c(year %/% 256L, year %% 256L, date_field(self, "month"), date_field(self, "day"))
}

packed_clock <- function(self) {
  us <- date_field(self, "microsecond")
  c(
    date_field(self, "hour"), date_field(self, "minute"), date_field(self, "second"),
    us %/% 65536L, us %/% 256L %% 256L, us %% 256L
  )
}

# Older protocols of `pickle` cannot store the fold.
fold_mark <- function(self, protocol) if (index_value(protocol) > 3L) 128L * date_field(self, "fold") else 0L

# The fields in the bytes that `packed_reduce()` made, or `NULL` if `x` is
# something else. Python 2 stored the bytes as a string.
unpacked_fields <- function(x, size) {
  bytes <- if (is.character(x)) as.raw(utf8ToInt(x)) else if (is_bytes(x)) bytes_of(x)
  if (length(bytes) != size) return(NULL)
  as.integer(bytes)
}

unpacked_us <- function(x) x[[1L]] * 65536L + x[[2L]] * 256L + x[[3L]]

round_half_even <- function(ratio) {
  num <- gmp::numerator(ratio)
  den <- gmp::denominator(ratio)
  below <- as_bigz_exact(py_floordiv(num, den))
  twice <- (num - below * den) * 2L
  if (twice > den || (twice == den && as.integer(below %% 2L) == 1L)) below + 1L else below
}

build_timedelta_class <- function() {
  is_delta <- function(x) py_isinstance(x, cls)
  is_number <- function(x) is.logical(x) || is_num_scalar(x)
  as_us <- function(delta) {
    gmp::as.bigz(date_field(delta, "days")) * gmp::as.bigz(us_per_day) +
      gmp::as.bigz(date_field(delta, "seconds")) * 1000000L + date_field(delta, "microseconds")
  }
  as_ratio <- function(x) {
    if (is.double(x)) gmp::as.bigq(x) else gmp::as.bigq(as_bigz_exact(x))
  }
  from_us <- function(us) {
    parts <- py_divmod(normalize_py_int(as_bigz_exact(us)), normalize_py_int(gmp::as.bigz(us_per_day)))$items
    py_call(cls, list(days = parts[[1L]], microseconds = parts[[2L]]))
  }
  divide_by_zero <- function() py_raise("ZeroDivisionError", "division by zero")
  scale <- function(self, other) {
    if (!is_number(other)) return(not_implemented)
    from_us(round_half_even(as_ratio(other) * as_us(self)))
  }

  cls <- py_class("timedelta", dict = c(
    list(
      `__reduce__` = function(self) {
        py_tuple(list(py_type(self), py_tuple(lapply(
          c("days", "seconds", "microseconds"), function(name) date_field(self, name)
        ))))
      },
      `__init__` = function(self, days = 0L, seconds = 0L, microseconds = 0L, milliseconds = 0L,
                            minutes = 0L, hours = 0L, weeks = 0L) {
        units <- lapply(
          list(days, seconds, microseconds, milliseconds, minutes, hours, weeks),
          function(x) {
            if (!is_number(x)) {
              py_raise("TypeError", sprintf("unsupported type for timedelta component: %s", type_label(x)))
            }
            as.double(x)
          }
        )
        d <- units[[1L]] + units[[7L]] * 7
        s <- units[[2L]] + units[[5L]] * 60 + units[[6L]] * 3600
        us <- units[[3L]] + units[[4L]] * 1000
        day_seconds <- (d - floor(d)) * 86400
        us <- round(us + (s - floor(s) + day_seconds - floor(day_seconds)) * 1e6)
        s <- floor(s) + floor(day_seconds) + us %/% 1e6
        d <- floor(d) + s %/% 86400
        if (abs(d) > 999999999) {
          py_raise("OverflowError", sprintf("days=%.0f; must have magnitude <= 999999999", d))
        }
        set_fields(
          self, days = as.integer(d), seconds = as.integer(s %% 86400), microseconds = as.integer(us %% 1e6)
        )
      },
      total_seconds = function(self) py_truediv(normalize_py_int(as_us(self)), 1000000L),
      `__add__` = function(self, other) {
        if (is_delta(other)) from_us(as_us(self) + as_us(other)) else not_implemented
      },
      `__sub__` = function(self, other) {
        if (is_delta(other)) from_us(as_us(self) - as_us(other)) else not_implemented
      },
      `__neg__` = function(self) from_us(-as_us(self)),
      `__pos__` = function(self) self,
      `__abs__` = function(self) from_us(abs(as_us(self))),
      `__mul__` = scale,
      `__rmul__` = scale,
      `__truediv__` = function(self, other) {
        if (is_delta(other)) {
          if (as_us(other) == 0L) divide_by_zero()
          return(py_truediv(normalize_py_int(as_us(self)), normalize_py_int(as_us(other))))
        }
        if (!is_number(other)) return(not_implemented)
        if (other == 0L) divide_by_zero()
        from_us(round_half_even(gmp::as.bigq(as_us(self)) / as_ratio(other)))
      },
      `__floordiv__` = function(self, other) {
        divisor <- if (is_delta(other)) as_us(other) else if (is_int_like(other)) as_bigz_exact(other)
        if (is.null(divisor)) return(not_implemented)
        if (divisor == 0L) divide_by_zero()
        quotient <- py_floordiv(as_us(self), divisor)
        if (is_delta(other)) normalize_py_int(as_bigz_exact(quotient)) else from_us(quotient)
      },
      `__mod__` = function(self, other) {
        if (!is_delta(other)) return(not_implemented)
        if (as_us(other) == 0L) divide_by_zero()
        from_us(as_us(self) - as_bigz_exact(py_floordiv(as_us(self), as_us(other))) * as_us(other))
      },
      `__divmod__` = function(self, other) {
        if (!is_delta(other)) return(not_implemented)
        py_tuple(list(py_floordiv(self, other), py_mod(self, other)))
      },
      `__bool__` = function(self) as_us(self) != 0L,
      `__str__` = function(self) {
        days <- date_field(self, "days")
        seconds <- date_field(self, "seconds")
        us <- date_field(self, "microseconds")
        paste0(
          if (days != 0L) sprintf("%d day%s, ", days, if (abs(days) == 1L) "" else "s"),
          sprintf("%d:%02d:%02d", seconds %/% 3600L, seconds %/% 60L %% 60L, seconds %% 60L),
          if (us > 0L) sprintf(".%06d", us)
        )
      },
      `__repr__` = function(self) {
        units <- c("days", "seconds", "microseconds")
        values <- vapply(units, function(unit) date_field(self, unit), integer(1))
        shown <- if (any(values != 0L)) paste0(units, "=", values)[values != 0L] else "0"
        sprintf("%s(%s)", datetime_type_name(self, "timedelta"), paste(shown, collapse = ", "))
      }
    ),
    comparison_methods(
      function(self, other) is_delta(other),
      function(x, other, hashing) c(date_field(x, "days"), date_field(x, "seconds"), date_field(x, "microseconds"))
    )
  ))
  py_setattr(cls, "min", py_call(cls, list(days = -999999999L)))
  py_setattr(cls, "max", py_call(cls, list(days = 999999999L, seconds = 86399L, microseconds = 999999L)))
  py_setattr(cls, "resolution", py_call(cls, list(microseconds = 1L)))
  cls
}

# Whole seconds of an offset from UTC. `us` receives the rest.
offset_seconds <- function(offset) {
  if (is_py_none(offset)) return(NULL)
  date_field(offset, "days") * 86400 + date_field(offset, "seconds") + date_field(offset, "microseconds") / 1e6
}

format_offset <- function(offset, separator = ":") {
  seconds <- offset_seconds(offset)
  if (is.null(seconds)) return("")
  size <- abs(seconds)
  whole <- as.integer(floor(size))
  us <- as.integer(round((size - whole) * 1e6))
  paste0(
    if (seconds < 0) "-" else "+",
    sprintf("%02d%s%02d", whole %/% 3600L, separator, whole %/% 60L %% 60L),
    if (whole %% 60L > 0L || us > 0L) sprintf("%s%02d", separator, whole %% 60L),
    if (us > 0L) sprintf(".%06d", us)
  )
}

build_timezone_classes <- function(timedelta) {
  not_overridden <- function(method) {
    force(method)
    function(self, dt) py_raise("NotImplementedError", sprintf("a tzinfo subclass must implement %s()", method))
  }
  tzinfo <- py_class("tzinfo", dict = list(
    utcoffset = not_overridden("utcoffset"),
    dst = not_overridden("dst"),
    tzname = not_overridden("tzname"),
    fromutc = function(self, dt) {
      offset <- py_getattr(dt, "utcoffset")()
      dst <- py_getattr(dt, "dst")()
      if (is_py_none(offset)) py_raise("ValueError", "fromutc() requires a non-None utcoffset() result")
      if (is_py_none(dst)) py_raise("ValueError", "fromutc() requires a non-None dst() result")
      standard <- py_add(dt, py_sub(offset, dst))
      dst <- py_getattr(standard, "dst")()
      if (is_py_none(dst)) py_raise("ValueError", "fromutc(): dt.dst gave inconsistent results; cannot convert")
      py_add(standard, dst)
    }
  ))
  offset_of <- function(zone) date_field(zone, ".offset")
  name_of <- function(zone) {
    name <- date_field(zone, ".name")
    if (!is.null(name)) return(name)
    if (!py_bool(offset_of(zone))) "UTC" else paste0("UTC", format_offset(offset_of(zone)))
  }
  timezone <- py_class("timezone", bases = list(tzinfo), dict = list(
    `__reduce__` = function(self) {
      name <- date_field(self, ".name")
      py_tuple(list(py_type(self), py_tuple(c(list(offset_of(self)), if (!is.null(name)) list(name)))))
    },
    `__init__` = function(self, offset, name = NULL) {
      if (!py_isinstance(offset, timedelta)) {
        py_raise("TypeError", sprintf(
          "timezone() argument 1 must be datetime.timedelta, not %s", type_label(offset)
        ))
      }
      if (abs(offset_seconds(offset)) >= 86400) {
        py_raise("ValueError", sprintf(
          "offset must be a timedelta strictly between -timedelta(hours=24) and timedelta(hours=24), not %s",
          py_repr(offset)
        ))
      }
      set_fields(self, .offset = offset)
      py_setattr(self, ".name", name)
      py_none()
    },
    utcoffset = function(self, dt) offset_of(self),
    dst = function(self, dt) py_none(),
    tzname = function(self, dt) name_of(self),
    fromutc = function(self, dt) py_add(dt, offset_of(self)),
    `__eq__` = function(self, other) {
      if (py_isinstance(other, timezone)) py_eq(offset_of(self), offset_of(other)) else not_implemented
    },
    `__hash__` = function(self) py_builtin_hash(offset_of(self)),
    `__str__` = function(self) name_of(self),
    `__repr__` = function(self) {
      name <- date_field(self, ".name")
      if (is.null(name) && !py_bool(offset_of(self))) return("datetime.timezone.utc")
      sprintf(
        "datetime.timezone(%s%s)", py_repr(offset_of(self)),
        if (is.null(name)) "" else paste0(", ", py_repr(name))
      )
    }
  ))
  py_setattr(timezone, "utc", py_call(timezone, list(py_call(timedelta, list(0L)))))
  list(tzinfo = tzinfo, timezone = timezone)
}

iso_calendar <- function(ordinal) {
  weekday <- (ordinal + 6L) %% 7L
  thursday <- ordinal - weekday + 3L
  # The first days of year 1 belong to a week whose Thursday is in year 1 too.
  year <- ordinal_to_ymd(min(thursday, 3652059))[[1L]]
  if (thursday > 3652059) year <- 10000L
  list(year, (thursday - ymd_to_ordinal(year, 1L, 1L)) %/% 7L + 1L, weekday + 1L)
}

# Always in English, like CPython in its default locale.
date_strftime <- function(self, format) {
  part <- function(name, default = 0L) date_field(self, name, default)
  year <- part("year", 1900L)
  month <- part("month", 1L)
  day <- part("day", 1L)
  hour <- part("hour")
  ordinal <- ymd_to_ordinal(year, month, day)
  weekday <- (ordinal + 6L) %% 7L
  yday <- ordinal - ymd_to_ordinal(year, 1L, 1L) + 1L
  # A time tuple states these itself.
  weekday <- part(".weekday", weekday)
  yday <- part(".yday", yday)
  zone <- function(method) if (!is.null(part("tzinfo", NULL))) py_getattr(self, method)()
  expand <- function(code) {
    switch(substring(code, 2L),
      Y = sprintf("%04d", year), y = sprintf("%02d", year %% 100L), C = sprintf("%02d", year %/% 100L),
      m = sprintf("%02d", month), d = sprintf("%02d", day), e = sprintf("%2d", day),
      H = sprintf("%02d", hour), I = sprintf("%02d", (hour + 11L) %% 12L + 1L),
      M = sprintf("%02d", part("minute")), S = sprintf("%02d", part("second")),
      f = sprintf("%06d", part("microsecond")), j = sprintf("%03d", yday),
      p = if (hour < 12L) "AM" else "PM",
      A = weekday_names[[weekday + 1L]], a = substr(weekday_names[[weekday + 1L]], 1L, 3L),
      B = month.name[[month]], b = , h = month.abb[[month]],
      w = as.character((weekday + 1L) %% 7L), u = as.character(weekday + 1L),
      F = date_strftime(self, "%Y-%m-%d"), T = , X = date_strftime(self, "%H:%M:%S"),
      D = , x = date_strftime(self, "%m/%d/%y"), R = date_strftime(self, "%H:%M"),
      c = date_strftime(self, "%a %b %e %H:%M:%S %Y"),
      U = sprintf("%02d", (yday + 6L - (weekday + 1L) %% 7L) %/% 7L),
      W = sprintf("%02d", (yday + 6L - weekday) %/% 7L),
      G = sprintf("%04d", iso_calendar(ordinal)[[1L]]), V = sprintf("%02d", iso_calendar(ordinal)[[2L]]),
      z = format_offset(zone("utcoffset"), ""),
      Z = {
        name <- part(".zone", zone("tzname"))
        if (is.null(name)) "" else name
      },
      "%" = "%",
      py_raise("ValueError", sprintf("pyrt does not support the strftime directive '%s'", code))
    )
  }
  codes <- gregexpr("%.", format, perl = TRUE)
  regmatches(format, codes) <- list(vapply(regmatches(format, codes)[[1L]], expand, character(1), USE.NAMES = FALSE))
  format
}

strptime_patterns <- c(
  Y = "([0-9]{4})", y = "([0-9]{2})", m = "(1[0-2]|0?[1-9])", d = "(3[01]|[12][0-9]|0?[1-9])",
  H = "(2[0-3]|[01]?[0-9])", I = "(1[0-2]|0?[1-9])", M = "([0-5]?[0-9])", S = "(6[01]|[0-5]?[0-9])",
  f = "([0-9]{1,6})", p = "([AaPp][Mm])", z = "([+-][0-9]{2}:?[0-5][0-9](?::?[0-5][0-9])?|Z)",
  B = paste0("(", paste(month.name, collapse = "|"), ")"),
  b = paste0("(", paste(month.abb, collapse = "|"), ")"),
  A = paste0("(", paste(weekday_names, collapse = "|"), ")"),
  a = paste0("(", paste(substr(weekday_names, 1L, 3L), collapse = "|"), ")")
)

# Reads `text` and returns the arguments for `datetime()`. The offset is a
# string.
date_strptime <- function(text, format) {
  fields <- character()
  as_regex <- function(piece) {
    code <- substring(piece, 2L)
    if (!startsWith(piece, "%")) {
      return(gsub("\\s+", "\\\\s+", gsub("([^\\w\\s])", "\\\\\\1", piece, perl = TRUE), perl = TRUE))
    }
    if (code == "%") return("%")
    if (!(code %in% names(strptime_patterns))) {
      py_raise("ValueError", sprintf("pyrt does not support the strptime directive '%s'", piece))
    }
    fields <<- c(fields, code)
    strptime_patterns[[code]]
  }
  pieces <- regmatches(format, gregexpr("%.|[^%]+", format, perl = TRUE))[[1L]]
  regex <- paste0("^", paste(vapply(pieces, as_regex, character(1)), collapse = ""))
  match <- regmatches(text, regexec(regex, text, ignore.case = TRUE, perl = TRUE))[[1L]]
  if (length(match) == 0L) {
    py_raise("ValueError", sprintf("time data %s does not match format %s", py_repr(text), py_repr(format)))
  }
  if (nchar(match[[1L]]) < nchar(text)) {
    py_raise("ValueError", paste("unconverted data remains:", substring(text, nchar(match[[1L]]) + 1L)))
  }

  got <- stats::setNames(as.list(match[-1L]), fields)
  int <- function(code, default) if (is.null(got[[code]])) default else as.integer(got[[code]])
  year <- int("Y", 1900L)
  if (!is.null(got$y)) year <- int("y") + if (int("y") < 69L) 2000L else 1900L
  month <- int("m", 1L)
  if (!is.null(got$B)) month <- match(tolower(got$B), tolower(month.name))
  if (!is.null(got$b)) month <- match(tolower(got$b), tolower(month.abb))
  hour <- int("H", 0L)
  if (!is.null(got$I)) hour <- int("I") %% 12L + if (identical(toupper(got$p), "PM")) 12L else 0L
  us <- if (is.null(got$f)) 0L else as.integer(paste0(got$f, strrep("0", 6L - nchar(got$f))))
  list(
    values = list(year, month, int("d", 1L), hour, int("M", 0L), int("S", 0L), us),
    offset = got$z
  )
}

invalid_isoformat <- function(text) {
  py_raise("ValueError", sprintf("Invalid isoformat string: %s", py_repr(text)))
}

parse_iso_date <- function(text, whole = text) {
  if (!is.character(text)) py_raise("TypeError", "fromisoformat: argument must be str")
  if (grepl("^[0-9]{4}-?W[0-9]{2}", text)) refuse_unsupported("ISO week dates in 'fromisoformat'")
  parts <- regmatches(text, regexec("^([0-9]{4})(-?)([0-9]{2})\\2([0-9]{2})$", text, perl = TRUE))[[1L]]
  if (length(parts) == 0L) invalid_isoformat(whole)
  as.list(as.integer(parts[c(2L, 4L, 5L)]))
}

# Hour, minute, second and microsecond, and the offset as a string.
parse_iso_time <- function(text, whole = text) {
  pattern <- paste0(
    "^([0-9]{2})(?:(:?)([0-9]{2})(?:\\2([0-9]{2})(?:[.,]([0-9]+))?)?)?",
    "(Z|[+-][0-9]{2}(?::?[0-9]{2}(?::?[0-9]{2}(?:\\.[0-9]+)?)?)?)?$"
  )
  parts <- regmatches(text, regexec(pattern, text, perl = TRUE))[[1L]]
  if (length(parts) == 0L) invalid_isoformat(whole)
  int <- function(x) if (nzchar(x)) as.integer(x) else 0L
  list(
    values = list(
      int(parts[[2L]]), int(parts[[4L]]), int(parts[[5L]]),
      int(substr(paste0(parts[[6L]], if (nzchar(parts[[6L]])) "000000"), 1L, 6L))
    ),
    offset = if (nzchar(parts[[7L]])) parts[[7L]]
  )
}

# Seconds since 1970 of a local time, which is given as the seconds since the start
# of 1970 in local time. This is how CPython treats a time that clocks show twice
# or never.
local_to_epoch <- function(time, fold = 0L) {
  local <- function(epoch) epoch + local_offset(epoch)
  a <- local_offset(time)
  first <- time - a
  shown <- local(first)
  if (shown == time) {
    b <- local_offset(first + if (fold == 1L) 86400 else -86400)
    if (a == b) return(first)
  } else {
    b <- shown - first
  }
  second <- time - b
  if (local(second) == time) return(second)
  if (shown == time) return(first)
  if (fold == 1L) min(first, second) else max(first, second)
}

local_offset <- function(epoch) {
  text <- format(as.POSIXct(epoch, origin = "1970-01-01", tz = ""), "%Y-%m-%d %H:%M:%S")
  as.numeric(as.POSIXct(text, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")) - epoch
}

build_datetime_module <- function() {
  timedelta <- build_timedelta_class()
  zones <- build_timezone_classes(timedelta)
  utc <- py_getattr(zones$timezone, "utc")
  delta <- function(...) py_call(timedelta, list(...))
  same_type <- function(self, args) py_call(py_type(self), args)
  ordinal_of <- function(x) date_field(x, ".ordinal")
  seconds_of <- function(x) date_field(x, "hour") * 3600L + date_field(x, "minute") * 60L + date_field(x, "second")
  check_zone <- function(zone) {
    if (!is_py_none(zone) && !py_isinstance(zone, zones$tzinfo)) {
      py_raise("TypeError", sprintf(
        "tzinfo argument must be None or of a tzinfo subclass, not type '%s'", type_label(zone)
      ))
    }
  }
  zone_from_text <- function(text) {
    if (is.null(text)) return(NULL)
    digits <- gsub("[^0-9.]", "", text)
    if (toupper(text) == "Z" || as.numeric(digits) == 0) return(utc)
    part <- function(from, to) {
      piece <- substr(digits, from, to)
      if (nzchar(piece)) as.numeric(piece) else 0
    }
    seconds <- part(1L, 2L) * 3600 + part(3L, 4L) * 60 + part(5L, 13L)
    py_call(zones$timezone, list(delta(seconds = if (startsWith(text, "-")) -seconds else seconds)))
  }
  # `None` if there is no time zone, or if it does not know the offset.
  zone_method <- function(name, argument) {
    force(name)
    force(argument)
    function(self) {
      zone <- date_field(self, "tzinfo")
      if (is.null(zone)) py_none() else py_getattr(zone, name)(argument(self))
    }
  }
  utc_offset <- function(x) offset_seconds(py_getattr(x, "utcoffset")())
  clock_text <- function(self, timespec) {
    us <- date_field(self, "microsecond")
    if (timespec == "auto") timespec <- if (us > 0L) "microseconds" else "seconds"
    h <- sprintf("%02d", date_field(self, "hour"))
    hm <- sprintf("%s:%02d", h, date_field(self, "minute"))
    hms <- sprintf("%s:%02d", hm, date_field(self, "second"))
    text <- switch(timespec,
      hours = h, minutes = hm, seconds = hms,
      milliseconds = sprintf("%s.%03d", hms, us %/% 1000L),
      microseconds = sprintf("%s.%06d", hms, us),
      py_raise("ValueError", "Unknown timespec value")
    )
    paste0(text, format_offset(py_getattr(self, "utcoffset")()))
  }
  # Seconds and microseconds are left out of a `repr` when they are zero.
  clock_repr <- function(self) {
    values <- c(date_field(self, "hour"), date_field(self, "minute"), date_field(self, "second"),
                date_field(self, "microsecond"))
    shown <- if (values[[4L]] != 0L) 4L else if (values[[3L]] != 0L) 3L else 2L
    fold <- date_field(self, "fold")
    zone <- date_field(self, "tzinfo")
    c(values[seq_len(shown)], if (fold == 1L) "fold=1", if (!is.null(zone)) paste0("tzinfo=", py_repr(zone)))
  }
  set_clock <- function(self, hour, minute, second, microsecond, tzinfo, fold) {
    set_fields(
      self, hour = date_part(hour, "hour", 0L, 23L), minute = date_part(minute, "minute", 0L, 59L),
      second = date_part(second, "second", 0L, 59L),
      microsecond = date_part(microsecond, "microsecond", 0L, 999999L)
    )
    check_zone(tzinfo)
    set_fields(self, tzinfo = tzinfo, fold = need_fold(fold))
  }
  set_date <- function(self, year, month, day) {
    year <- date_part(year, "year", 1L, 9999L)
    month <- date_part(month, "month", 1L, 12L)
    last <- days_in_month(year, month)
    if (is_num_scalar(day) && (day < 1L || day > last)) {
      py_raise("ValueError", sprintf(
        "day %s must be in range 1..%d for month %d in year %d", py_str(day), last, month, year
      ))
    }
    day <- date_part(day, "day", 1L, last)
    set_fields(self, year = year, month = month, day = day, .ordinal = ymd_to_ordinal(year, month, day))
  }
  # An instance of the same class. Only a fold of 1 is passed on, as in CPython.
  with_fold <- function(self, fold, args) {
    fold <- need_fold(fold)
    same_type(self, c(args, if (fold == 1L) list(fold = fold)))
  }
  text_format <- function(self, spec) if (nzchar(spec)) date_strftime(self, spec) else py_str(self)
  kept <- function(self, name, changed) if (is.null(changed)) date_field(self, name) else changed
  is_datetime <- function(x) py_isinstance(x, datetime)
  only_date <- function(x) py_isinstance(x, date) && !is_datetime(x)
  add_to_date <- function(self, days) same_type(self, ordinal_to_ymd(ordinal_of(self) + days))
  now <- function() as.numeric(Sys.time())

  date <- py_class("date", dict = c(
    list(
      `__init__` = function(self, year, month, day) {
        if (missing(month) && !is.null(packed <- unpacked_fields(year, 4L))) {
          year <- packed[[1L]] * 256L + packed[[2L]]
          month <- packed[[3L]]
          day <- packed[[4L]]
        }
        set_date(self, year, month, day)
      },
      `__reduce__` = function(self) py_tuple(list(py_type(self), py_tuple(list(as.raw(packed_year(self)))))),
      today = py_classmethod(function(cls) {
        py_getattr(cls, "fromtimestamp")(now())
      }),
      fromtimestamp = py_classmethod(function(cls, timestamp) {
        epoch <- floor(as.double(timestamp))
        py_call(cls, ordinal_to_ymd(719163 + (epoch + local_offset(epoch)) %/% 86400))
      }),
      fromordinal = py_classmethod(function(cls, n) {
        if (n < 1L) py_raise("ValueError", "ordinal must be >= 1")
        py_call(cls, ordinal_to_ymd(as.integer(n)))
      }),
      fromisoformat = py_classmethod(function(cls, date_string) py_call(cls, parse_iso_date(date_string))),
      isoformat = function(self) {
        sprintf("%04d-%02d-%02d", date_field(self, "year"), date_field(self, "month"), date_field(self, "day"))
      },
      ctime = function(self) date_strftime(self, "%c"),
      strftime = date_strftime,
      toordinal = function(self) ordinal_of(self),
      timetuple = function(self) time_tuple(self, -1L),
      weekday = function(self) (ordinal_of(self) + 6L) %% 7L,
      isoweekday = function(self) (ordinal_of(self) + 6L) %% 7L + 1L,
      isocalendar = function(self) {
        do.call(make_namedtuple("datetime.IsoCalendarDate", c("year", "week", "weekday")),
                iso_calendar(ordinal_of(self)))
      },
      replace = function(self, year = NULL, month = NULL, day = NULL) {
        same_type(self, list(kept(self, "year", year), kept(self, "month", month), kept(self, "day", day)))
      },
      `__add__` = function(self, other) {
        if (py_isinstance(other, timedelta)) add_to_date(self, date_field(other, "days")) else not_implemented
      },
      `__sub__` = function(self, other) {
        if (py_isinstance(other, timedelta)) return(add_to_date(self, -date_field(other, "days")))
        if (only_date(other)) delta(days = ordinal_of(self) - ordinal_of(other)) else not_implemented
      },
      `__format__` = text_format,
      `__str__` = function(self) py_getattr(self, "isoformat")(),
      `__repr__` = function(self) {
        sprintf("%s(%d, %d, %d)", datetime_type_name(self, "date"), date_field(self, "year"),
                date_field(self, "month"), date_field(self, "day"))
      }
    ),
    comparison_methods(function(self, other) only_date(other), function(x, other, hashing) ordinal_of(x))
  ))
  # The `struct_time` of a date, or of a moment with a time.
  time_tuple <- function(self, is_dst) {
    clock <- if (only_date(self)) {
      list(0L, 0L, 0L)
    } else {
      list(date_field(self, "hour"), date_field(self, "minute"), date_field(self, "second"))
    }
    year <- date_field(self, "year")
    ordinal <- ordinal_of(self)
    struct_time_class()(py_tuple(c(
      list(year, date_field(self, "month"), date_field(self, "day")), clock,
      list(as.integer((ordinal + 6L) %% 7L), as.integer(ordinal - ordinal_of(date(year, 1L, 1L)) + 1L), is_dst)
    )))
  }
  date_radd <- function(self, other) py_add(self, other)
  py_setattr(date, "__radd__", date_radd)

  # The offsets of two moments, which do not count between moments of the same
  # time zone. The hash is that of the first of two equal local times.
  both_offsets <- function(x, other, hashing) {
    if (hashing) {
      if (date_field(x, "fold") == 1L) x <- py_getattr(x, "replace")(fold = 0L)
      offset <- utc_offset(x)
      return(list(offset, offset))
    }
    if (identical(date_field(x, "tzinfo"), date_field(other, "tzinfo"))) return(list(NULL, NULL))
    list(utc_offset(x), utc_offset(other))
  }
  time_key <- function(x, other, hashing = FALSE) {
    offsets <- both_offsets(x, other, hashing)
    if (is.null(offsets[[1L]]) != is.null(offsets[[2L]])) return(NULL)
    c(seconds_of(x) - if (is.null(offsets[[1L]])) 0 else offsets[[1L]], date_field(x, "microsecond"))
  }
  time <- py_class("time", dict = c(
    list(
      `__init__` = function(self, hour = 0L, minute = 0L, second = 0L, microsecond = 0L, tzinfo = NULL, fold = 0L) {
        if (!is.null(packed <- unpacked_fields(hour, 6L))) {
          if (!missing(minute)) tzinfo <- minute
          fold <- packed[[1L]] %/% 128L
          hour <- packed[[1L]] %% 128L
          minute <- packed[[2L]]
          second <- packed[[3L]]
          microsecond <- unpacked_us(packed[4:6])
        }
        set_clock(self, hour, minute, second, microsecond, tzinfo, fold)
        py_none()
      },
      `__reduce__` = function(self) packed_reduce(self, packed_clock(self)),
      `__reduce_ex__` = function(self, protocol) {
        packed_reduce(self, packed_clock(self) + c(fold_mark(self, protocol), rep(0L, 5L)))
      },
      fromisoformat = py_classmethod(function(cls, time_string) {
        parsed <- parse_iso_time(sub("^T", "", time_string), time_string)
        py_call(cls, c(parsed$values, list(zone_from_text(parsed$offset))))
      }),
      isoformat = function(self, timespec = "auto") clock_text(self, timespec),
      strftime = date_strftime,
      utcoffset = zone_method("utcoffset", function(self) py_none()),
      dst = zone_method("dst", function(self) py_none()),
      tzname = zone_method("tzname", function(self) py_none()),
      replace = function(self, hour = NULL, minute = NULL, second = NULL, microsecond = NULL, tzinfo, fold = NULL) {
        with_fold(self, kept(self, "fold", fold), list(
          kept(self, "hour", hour), kept(self, "minute", minute), kept(self, "second", second),
          kept(self, "microsecond", microsecond), if (missing(tzinfo)) date_field(self, "tzinfo") else tzinfo
        ))
      },
      `__format__` = text_format,
      `__str__` = function(self) py_getattr(self, "isoformat")(),
      `__repr__` = function(self) {
        sprintf("%s(%s)", datetime_type_name(self, "time"), paste(clock_repr(self), collapse = ", "))
      }
    ),
    comparison_methods(
      function(self, other) py_isinstance(other, time), time_key, "can't compare offset-naive and offset-aware times"
    )
  ))

  # A moment as day number, second and microsecond, shifted by whole seconds.
  from_moment <- function(cls, ordinal, seconds, us = 0, zone = NULL) {
    seconds <- seconds + us %/% 1e6
    ordinal <- ordinal + seconds %/% 86400
    seconds <- as.integer(seconds %% 86400)
    py_call(cls, c(
      ordinal_to_ymd(ordinal),
      list(seconds %/% 3600L, seconds %/% 60L %% 60L, seconds %% 60L, as.integer(us %% 1e6), zone)
    ))
  }
  # Splits an offset, which may hold fractions of a second.
  shift <- function(self, offset, zone) {
    whole <- floor(offset)
    from_moment(
      py_type(self), ordinal_of(self), seconds_of(self) + whole,
      date_field(self, "microsecond") + round((offset - whole) * 1e6), zone
    )
  }
  moment_key <- function(x, other, hashing = FALSE) {
    offsets <- both_offsets(x, other, hashing)
    if (is.null(offsets[[1L]]) != is.null(offsets[[2L]])) return(NULL)
    seconds <- seconds_of(x) - if (is.null(offsets[[1L]])) 0 else offsets[[1L]]
    us <- date_field(x, "microsecond") + round((seconds - floor(seconds)) * 1e6)
    seconds <- floor(seconds) + us %/% 1e6
    c(ordinal_of(x) + seconds %/% 86400, seconds %% 86400, us %% 1e6)
  }
  # Is this local time one that a change of the offset repeats or skips?
  depends_on_fold <- function(x) {
    if (is.null(date_field(x, "tzinfo"))) return(FALSE)
    !identical(utc_offset(x), utc_offset(py_getattr(x, "replace")(fold = 1L - date_field(x, "fold"))))
  }
  # Seconds since 1970, without the microseconds.
  epoch_of <- function(self) {
    offset <- utc_offset(self)
    if (!is.null(offset)) return((ordinal_of(self) - 719163) * 86400 + seconds_of(self) - offset)
    local_to_epoch((ordinal_of(self) - 719163) * 86400 + seconds_of(self), date_field(self, "fold"))
  }
  from_timestamp <- function(cls, timestamp, tz = NULL) {
    check_zone(tz)
    timestamp <- as.double(timestamp)
    epoch <- floor(timestamp)
    us <- round((timestamp - epoch) * 1e6)
    if (is.null(tz)) {
      offset <- local_offset(epoch)
      out <- from_moment(cls, 719163, epoch + offset, us)
      # Did clocks already show this time, before they were set back?
      back <- local_offset(epoch - 86400) - offset
      if (back > 0 && local_offset(epoch - back) == offset + back) out <- py_getattr(out, "replace")(fold = 1L)
      return(out)
    }
    py_getattr(tz, "fromutc")(from_moment(cls, 719163, epoch, us, tz))
  }
  self_itself <- function(self) self

  datetime <- py_class("datetime", bases = list(date), dict = c(
    list(
      `__init__` = function(self, year, month, day, hour = 0L, minute = 0L, second = 0L, microsecond = 0L,
                            tzinfo = NULL, fold = 0L) {
        if (missing(day) && !is.null(packed <- unpacked_fields(year, 10L))) {
          if (!missing(month)) tzinfo <- month
          year <- packed[[1L]] * 256L + packed[[2L]]
          fold <- packed[[3L]] %/% 128L
          month <- packed[[3L]] %% 128L
          day <- packed[[4L]]
          hour <- packed[[5L]]
          minute <- packed[[6L]]
          second <- packed[[7L]]
          microsecond <- unpacked_us(packed[8:10])
        }
        set_date(self, year, month, day)
        set_clock(self, hour, minute, second, microsecond, tzinfo, fold)
        py_none()
      },
      `__reduce__` = function(self) packed_reduce(self, c(packed_year(self), packed_clock(self))),
      `__reduce_ex__` = function(self, protocol) {
        year <- packed_year(self) + c(0L, 0L, fold_mark(self, protocol), 0L)
        packed_reduce(self, c(year, packed_clock(self)))
      },
      now = py_classmethod(function(cls, tz = NULL) from_timestamp(cls, now(), tz)),
      today = py_classmethod(function(cls) from_timestamp(cls, now())),
      utcnow = py_classmethod(function(cls) {
        py_getattr(from_timestamp(cls, now(), utc), "replace")(tzinfo = NULL)
      }),
      fromtimestamp = py_classmethod(from_timestamp),
      utcfromtimestamp = py_classmethod(function(cls, timestamp) {
        py_getattr(from_timestamp(cls, timestamp, utc), "replace")(tzinfo = NULL)
      }),
      combine = py_classmethod(function(cls, date, time, tzinfo) {
        py_call(cls, list(
          date_field(date, "year"), date_field(date, "month"), date_field(date, "day"),
          date_field(time, "hour"), date_field(time, "minute"), date_field(time, "second"),
          date_field(time, "microsecond"), if (missing(tzinfo)) date_field(time, "tzinfo") else tzinfo,
          fold = date_field(time, "fold")
        ))
      }),
      fromisoformat = py_classmethod(function(cls, date_string) {
        if (!is.character(date_string)) py_raise("TypeError", "fromisoformat: argument must be str")
        size <- if (grepl("^[0-9]{8}", date_string)) 8L else 10L
        day <- parse_iso_date(substr(date_string, 1L, size), date_string)
        if (nchar(date_string) <= size) return(py_call(cls, day))
        clock <- parse_iso_time(substring(date_string, size + 2L), date_string)
        py_call(cls, c(day, clock$values, list(zone_from_text(clock$offset))))
      }),
      strptime = py_classmethod(function(cls, date_string, format) {
        parsed <- date_strptime(date_string, format)
        py_call(cls, c(parsed$values, list(zone_from_text(parsed$offset))))
      }),
      date = function(self) {
        py_call(date, list(date_field(self, "year"), date_field(self, "month"), date_field(self, "day")))
      },
      time = function(self) {
        py_getattr(py_getattr(self, "timetz")(), "replace")(tzinfo = NULL)
      },
      timetz = function(self) {
        py_call(time, list(
          date_field(self, "hour"), date_field(self, "minute"), date_field(self, "second"),
          date_field(self, "microsecond"), date_field(self, "tzinfo"), fold = date_field(self, "fold")
        ))
      },
      utcoffset = zone_method("utcoffset", self_itself),
      dst = zone_method("dst", self_itself),
      tzname = zone_method("tzname", self_itself),
      timestamp = function(self) epoch_of(self) + date_field(self, "microsecond") / 1e6,
      astimezone = function(self, tz = NULL) {
        check_zone(tz)
        epoch <- epoch_of(self)
        if (is.null(tz)) {
          name <- format(as.POSIXct(epoch, origin = "1970-01-01", tz = ""), "%Z")
          tz <- py_call(zones$timezone, list(delta(seconds = local_offset(epoch)), name))
        }
        moment <- from_moment(
          py_type(self), 719163, floor(epoch),
          date_field(self, "microsecond") + round((epoch - floor(epoch)) * 1e6), tz
        )
        py_getattr(tz, "fromutc")(moment)
      },
      isoformat = function(self, sep = "T", timespec = "auto") {
        paste0(date_strftime(self, "%Y-%m-%d"), sep, clock_text(self, timespec))
      },
      replace = function(self, year = NULL, month = NULL, day = NULL, hour = NULL, minute = NULL, second = NULL,
                         microsecond = NULL, tzinfo, fold = NULL) {
        with_fold(self, kept(self, "fold", fold), list(
          kept(self, "year", year), kept(self, "month", month), kept(self, "day", day),
          kept(self, "hour", hour), kept(self, "minute", minute), kept(self, "second", second),
          kept(self, "microsecond", microsecond), if (missing(tzinfo)) date_field(self, "tzinfo") else tzinfo
        ))
      },
      `__add__` = function(self, other) {
        if (!py_isinstance(other, timedelta)) return(not_implemented)
        from_moment(
          py_type(self), ordinal_of(self) + date_field(other, "days"),
          seconds_of(self) + date_field(other, "seconds"),
          date_field(self, "microsecond") + date_field(other, "microseconds"), date_field(self, "tzinfo")
        )
      },
      `__radd__` = date_radd,
      `__sub__` = function(self, other) {
        if (py_isinstance(other, timedelta)) return(py_add(self, py_neg(other)))
        if (!is_datetime(other)) return(not_implemented)
        keys <- list(moment_key(self, other), moment_key(other, self))
        if (is.null(keys[[1L]])) {
          py_raise("TypeError", "can't subtract offset-naive and offset-aware datetimes")
        }
        gap <- keys[[1L]] - keys[[2L]]
        delta(days = gap[[1L]], seconds = gap[[2L]], microseconds = gap[[3L]])
      },
      `__str__` = function(self) py_getattr(self, "isoformat")(" "),
      `__repr__` = function(self) {
        parts <- c(date_field(self, "year"), date_field(self, "month"), date_field(self, "day"), clock_repr(self))
        sprintf("%s(%s)", datetime_type_name(self, "datetime"), paste(parts, collapse = ", "))
      }
    ),
    comparison_methods(
      function(self, other) is_datetime(other), moment_key,
      "can't compare offset-naive and offset-aware datetimes",
      function(self, other) {
        if (identical(date_field(self, "tzinfo"), date_field(other, "tzinfo"))) return(FALSE)
        depends_on_fold(self) || depends_on_fold(other)
      }
    )
  ))

  last_second <- list(23L, 59L, 59L, 999999L)
  first_day <- list(1L, 1L, 1L)
  last_day <- list(9999L, 12L, 31L)
  py_setattr(date, "min", py_call(date, first_day))
  py_setattr(date, "max", py_call(date, last_day))
  py_setattr(date, "resolution", delta(days = 1L))
  py_setattr(time, "min", py_call(time, list()))
  py_setattr(time, "max", py_call(time, last_second))
  py_setattr(datetime, "min", py_call(datetime, first_day))
  py_setattr(datetime, "max", py_call(datetime, c(last_day, last_second)))
  for (cls in list(time, datetime)) py_setattr(cls, "resolution", delta(microseconds = 1L))

  make_mod_env(
    date = date, time = time, datetime = datetime, timedelta = timedelta,
    tzinfo = zones$tzinfo, timezone = zones$timezone, UTC = utc, MINYEAR = 1L, MAXYEAR = 9999L
  )
}
