# The `time` and `locale` modules. The text of dates is always in English, as
# in CPython's "C" locale.

struct_time_fields <- c("tm_year", "tm_mon", "tm_mday", "tm_hour", "tm_min", "tm_sec", "tm_wday", "tm_yday", "tm_isdst")

struct_time_class <- function() {
  if (is.null(stdlib_cache$.struct_time)) {
    stdlib_cache$.struct_time <- record_class("struct_time", "time", struct_time_fields, c("tm_zone", "tm_gmtoff"))
  }
  stdlib_cache$.struct_time
}

# The fields of a time in seconds since 1970, in UTC or in local time.
time_fields <- function(seconds, utc) {
  if (is.null(seconds)) seconds <- as.numeric(Sys.time())
  seconds <- as.numeric(data_of(seconds))
  if (is.na(seconds) || abs(seconds) > 67767976233532799) py_raise("OverflowError", "timestamp out of range for platform time_t")
  parts <- as.POSIXlt(as.POSIXct(floor(seconds), origin = "1970-01-01"), tz = if (utc) "UTC" else "")
  offset <- if (utc) 0L else as.integer(local_offset(floor(seconds)))
  struct_time_class()(py_tuple(list(
    as.integer(parts$year + 1900), as.integer(parts$mon + 1), as.integer(parts$mday), as.integer(parts$hour),
    as.integer(parts$min), as.integer(parts$sec), as.integer((parts$wday + 6L) %% 7L), as.integer(parts$yday + 1),
    max(as.integer(parts$isdst), 0L), if (utc) "UTC" else format(parts, "%Z"), offset
  )))
}

# An object that `date_strftime()` can read, from the nine numbers of a time.
time_as_date <- function(t) {
  if (is.null(t)) t <- time_fields(NULL, FALSE)
  values <- if (inherits(data_of(t), "pyrt_tuple")) py_collect(t)
  if (is.null(values)) py_raise("TypeError", "Tuple or struct_time argument required")
  if (length(values) != 9L) {
    py_raise("TypeError", sprintf("time tuple must have exactly 9 elements, not %d", length(values)))
  }
  numbers <- vapply(values, function(x) as.integer(index_value(x)), integer(1))
  at_least_one <- function(i) max(numbers[[i]], 1L)
  limits <- list(
    list(2L, 12L, "month"), list(3L, 31L, "day of month"), list(4L, 23L, "hour"), list(5L, 59L, "minute"),
    list(6L, 61L, "seconds")
  )
  for (limit in limits) {
    if (numbers[[limit[[1L]]]] < 0L || numbers[[limit[[1L]]]] > limit[[2L]]) {
      py_raise("ValueError", paste(limit[[3L]], "out of range"))
    }
  }
  attrs <- list2env(list(
    year = numbers[[1L]], month = at_least_one(2L), day = at_least_one(3L), hour = numbers[[4L]],
    minute = numbers[[5L]], second = numbers[[6L]], .weekday = (numbers[[7L]] + 7L) %% 7L, .yday = at_least_one(8L),
    .zone = zone_names()[[if (numbers[[9L]] > 0L) 2L else 1L]]
  ), parent = emptyenv())
  zone <- if (inherits(t, "pyrt_instance")) get0(".tm_zone", envir = .subset2(t, "__dict__"), ifnotfound = list(NULL))[[1L]]
  if (!is.null(zone)) attrs$.zone <- zone
  list2env(list(`__dict__` = attrs), parent = emptyenv())
}

# Names and offsets of the local zone in winter and in summer.
zone_offsets <- function() {
  year <- as.integer(format(Sys.time(), "%Y"))
  days <- as.POSIXlt(sprintf("%d-%02d-01 12:00:00", year, c(1L, 7L)), tz = "")
  offsets <- vapply(1:2, function(i) local_offset(as.numeric(as.POSIXct(days[i]))), numeric(1))
  names <- format(days, "%Z")
  winter <- which.min(offsets)
  list(offsets = offsets[c(winter, 3L - winter)], names = names[c(winter, 3L - winter)])
}

zone_names <- function() zone_offsets()$names

time_text <- function(t) {
  date <- time_as_date(t)
  attrs <- date$`__dict__`
  sprintf(
    "%s %s %2d %02d:%02d:%02d %d", substr(weekday_names[[attrs$.weekday + 1L]], 1L, 3L), month.abb[[attrs$month]],
    attrs$day, attrs$hour, attrs$minute, attrs$second, attrs$year
  )
}

# R rounds the times of `proc.time()` to hundredths of a second on Windows.
clock_info <- function(name) {
  name <- need_text(name, "get_clock_info() argument 1 must be str, not %s")
  if (!name %in% c("time", "monotonic", "perf_counter", "process_time")) py_raise("ValueError", "unknown clock")
  is_wall <- name == "time"
  build_types_module()$SimpleNamespace(
    implementation = if (is_wall) "Sys.time()" else "proc.time()", monotonic = !is_wall, adjustable = is_wall,
    resolution = if (is_wall) 1e-6 else 0.01
  )
}

build_time_module <- function() {
  elapsed <- function() as.double(proc.time()[["elapsed"]])
  cpu <- function() sum(proc.time()[c("user.self", "sys.self")])
  nanoseconds <- function(seconds) py_int(gmp::as.bigz(seconds * 1e9))
  zone <- zone_offsets()
  make_mod_env(
    time = function() as.numeric(Sys.time()),
    time_ns = function() nanoseconds(as.numeric(Sys.time())),
    monotonic = elapsed,
    monotonic_ns = function() nanoseconds(elapsed()),
    perf_counter = elapsed,
    perf_counter_ns = function() nanoseconds(elapsed()),
    process_time = cpu,
    process_time_ns = function() nanoseconds(cpu()),
    get_clock_info = clock_info,
    sleep = function(secs) {
      secs <- real_number(secs)
      if (secs < 0) py_raise("ValueError", "sleep length must be non-negative")
      sleep_with_threads(secs)
      py_none()
    },
    struct_time = struct_time_class(),
    gmtime = function(secs = NULL) time_fields(secs, TRUE),
    localtime = function(secs = NULL) time_fields(secs, FALSE),
    mktime = function(t) {
      values <- vapply(py_collect(t), function(x) as.numeric(data_of(x)), numeric(1))
      if (length(values) != 9L) py_raise("TypeError", "mktime(): illegal time tuple argument")
      # Months, days, hours and so on may be beyond their usual ranges.
      month <- values[[1L]] * 12 + values[[2L]] - 1
      ordinal <- ymd_to_ordinal(as.integer(month %/% 12), as.integer(month %% 12) + 1L, 1L) + values[[3L]] - 1
      seconds <- values[[4L]] * 3600 + values[[5L]] * 60 + values[[6L]]
      out <- local_to_epoch((ordinal - 719163) * 86400 + seconds, if (values[[9L]] == 0L) 1L else 0L)
      if (is.na(out)) py_raise("OverflowError", "mktime argument out of range")
      out
    },
    strftime = function(format, t = NULL) date_strftime(time_as_date(t), need_text(format, "strftime() argument 1 must be str, not %s")),
    strptime = function(string, format = "%a %b %d %H:%M:%S %Y") {
      got <- date_strptime(string, format)
      v <- got$values
      ordinal <- ymd_to_ordinal(v[[1L]], v[[2L]], v[[3L]])
      if (!identical(as.integer(ordinal_to_ymd(ordinal)), as.integer(v[1:3]))) py_raise("ValueError", "day is out of range for month")
      struct_time_class()(py_tuple(c(v[1:6], list(
        as.integer((ordinal + 6L) %% 7L), as.integer(ordinal - ymd_to_ordinal(v[[1L]], 1L, 1L) + 1L), -1L
      ))))
    },
    asctime = function(t = NULL) time_text(t),
    ctime = function(secs = NULL) time_text(time_fields(secs, FALSE)),
    timezone = -as.integer(zone$offsets[[1L]]),
    altzone = -as.integer(zone$offsets[[2L]]),
    daylight = as.integer(zone$offsets[[1L]] != zone$offsets[[2L]]),
    tzname = py_tuple(as.list(zone$names))
  )
}

# Only the "C" locale, whose rules the rest of pyrt follows.
build_locale_module <- function() {
  error <- py_class("Error", list(make_builtin_exc_class("Exception")))
  assign("module", "locale", envir = unwrap_cls(error))
  conventions <- function() {
    empty <- c(
      "int_curr_symbol", "currency_symbol", "mon_decimal_point", "mon_thousands_sep", "positive_sign", "negative_sign",
      "thousands_sep"
    )
    unset <- c(
      "int_frac_digits", "frac_digits", "p_cs_precedes", "p_sep_by_space", "n_cs_precedes", "n_sep_by_space",
      "p_sign_posn", "n_sign_posn"
    )
    out <- py_dict()
    for (name in empty) out$set(name, "")
    for (name in unset) out$set(name, 127L)
    out$set("decimal_point", ".")
    out$set("grouping", py_list())
    out$set("mon_grouping", py_list())
    out
  }
  categories <- if (on_windows()) {
    list(LC_ALL = 0L, LC_COLLATE = 1L, LC_CTYPE = 2L, LC_MONETARY = 3L, LC_NUMERIC = 4L, LC_TIME = 5L)
  } else if (Sys.info()[["sysname"]] == "Darwin") {
    list(LC_ALL = 0L, LC_COLLATE = 1L, LC_CTYPE = 2L, LC_MONETARY = 3L, LC_NUMERIC = 4L, LC_TIME = 5L, LC_MESSAGES = 6L)
  } else {
    list(LC_CTYPE = 0L, LC_NUMERIC = 1L, LC_TIME = 2L, LC_COLLATE = 3L, LC_MONETARY = 4L, LC_MESSAGES = 5L, LC_ALL = 6L)
  }
  compare <- function(a, b) py_gt(a, b) - py_lt(a, b)
  module_from_list(c(categories, list(
    Error = error,
    CHAR_MAX = 127L,
    setlocale = function(category, locale = NULL) {
      if (is.null(locale)) return("C")
      name <- data_of(locale)
      if (!is.character(name)) name <- py_collect(locale)[[1L]]
      if (!is.null(name) && !(name %in% c("", "C", "POSIX"))) py_raise(error("unsupported locale setting"))
      "C"
    },
    getlocale = function(category = NULL) py_tuple(list(NULL, NULL)),
    getdefaultlocale = function(...) py_tuple(list("en_US", "UTF-8")),
    getencoding = function() "utf-8",
    getpreferredencoding = function(do_setlocale = TRUE) "utf-8",
    localeconv = conventions,
    atof = function(string, func = py_builtin("float")) func(string),
    atoi = function(string) py_int(string),
    delocalize = function(string) string,
    str = function(val) py_mod("%.12g", val),
    format_string = function(f, val, grouping = FALSE, monetary = FALSE) py_mod(f, val),
    strxfrm = function(string) string,
    strcoll = function(a, b) as.integer(compare(a, b))
  )))
}
