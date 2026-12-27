# pyrt has a small part of pandas. What it lacks has to stop with an error.

pandas_list <- function(...) py_list(list(...))

pandas_frame <- function() {
  py_stdlib("pandas")$DataFrame(py_builtin_dict(a = pandas_list(1L, 2L), b = pandas_list("x", "y")))
}

expect_missing <- function(code) {
  expect_error(code, "is not available in pyrt", fixed = TRUE, class = "NotImplementedError")
}

test_that("a Series refuses data it cannot hold", {
  pd <- py_stdlib("pandas")
  expect_missing(pd$Series(pandas_list(1L, NULL)))
  expect_missing(pd$Series(pandas_list("a", NULL)))
  expect_missing(pd$Series(pandas_list(TRUE, NULL)))
  expect_missing(pd$Series(pandas_list(1L, "a")))
  expect_missing(pd$Series(pandas_list(TRUE, 2L)))
  expect_missing(pd$Series(pandas_list(gmp::as.bigz("1180591620717411303424"))))
  expect_missing(pd$Series(pandas_list(pandas_list(1L, 2L), pandas_list(3L, 4L))))
  expect_missing(pd$Series(py_builtin_dict(a = 1L)))
  expect_missing(pd$Series(pandas_list(1L, 2L), index = pandas_list("a", "a")))
  expect_missing(pd$Series(pandas_list(1L, 2L), index = pandas_list("a", 1L)))
  expect_error(pd$Series(py_stdlib("numpy")$eye(2L)), "Data must be 1-dimensional", class = "ValueError")
  expect_error(
    pd$Series(pandas_list(1L, 2L), index = pandas_list(1L, 2L, 3L)),
    "Length of values (2) does not match length of index (3)", fixed = TRUE, class = "ValueError"
  )
})

test_that("a Series has the right values and labels", {
  pd <- py_stdlib("pandas")
  expect_identical(pd$Series(5L, index = pandas_list(0L, 1L, 2L))$tolist()$as_r_list(), list(5L, 5L, 5L))
  expect_identical(py_len(pd$Series(pandas_list())), 0L)
  expect_identical(pd$Series(pandas_list(1L, 2.5))$tolist()$as_r_list(), list(1, 2.5))
  s <- pd$Series(pandas_list(3L, 1L), index = pandas_list(5L, 6L))
  expect_identical(py_getitem(s, 6L), 1L)
  expect_error(py_getitem(s, 0L), "0", class = "KeyError")
  expect_true(py_in(5L, s))
  expect_false(py_in(3L, s))
  named <- pd$Series(pandas_list(1L, 2L), index = pandas_list("p", "q"))
  expect_true(py_in("p", named))
  expect_identical(py_getitem(named, "q"), 2L)
  expect_error(py_getitem(named, "z"), "z", class = "KeyError")
  expect_missing(py_getitem(named, py_slice(0L, 1L, NULL)))
})

test_that("a Series shares its values with the array it is made from", {
  a <- py_stdlib("numpy")$array(pandas_list(1L, 2L, 3L))
  s <- py_stdlib("pandas")$Series(a)
  py_setitem(a, 0L, 9L)
  expect_equal(s$tolist()$as_r_list(), list(9, 2, 3))
  py_setitem(s$values, 1L, 8L)
  expect_equal(s$sum(), 20)
})

test_that("statistics of a Series are those of pandas", {
  pd <- py_stdlib("pandas")
  words <- pd$Series(pandas_list("b", "B", "a"))
  expect_identical(words$min(), "B")
  expect_identical(words$max(), "b")
  expect_missing(words$sum())
  expect_missing(words$mean())
  expect_missing(words$std())
  expect_equal(pd$Series(pandas_list(2147483647L, 5L))$sum(), 2147483652)
  expect_identical(pd$Series(pandas_list(TRUE, FALSE))$max(), TRUE)
  expect_silent(lowest <- pd$Series(pandas_list(NaN))$min())
  expect_true(is.nan(lowest))
})

test_that("arithmetic with a Series refuses what it would get wrong", {
  pd <- py_stdlib("pandas")
  s <- pd$Series(pandas_list(1L, 2L), index = pandas_list("p", "q"))
  other <- pd$Series(pandas_list(1L, 2L), index = pandas_list("q", "r"))
  flags <- pd$Series(pandas_list(TRUE, FALSE))
  expect_missing(py_add(s, other))
  expect_missing(py_add(s, "x"))
  expect_missing(py_mul(s, NULL))
  expect_missing(py_add(s, pandas_list(1L, 2L)))
  expect_missing(py_add(flags, flags))
  expect_missing(py_add(pd$Series(pandas_list("a", "b")), "x"))
  expect_missing(py_add(pd$Series(pandas_list(2147483647L)), 1L))
  expect_identical(py_sub(s, 1L)$tolist()$as_r_list(), list(0L, 1L))
  numbers <- pd$DataFrame(py_builtin_dict(a = pandas_list(1L, 2L), b = pandas_list(3L, 4L)))
  a <- py_getitem(numbers, "a")
  expect_true(is_py_none(py_add(a, py_getitem(numbers, "b"))$name))
  expect_identical(py_add(a, 1L)$name, "a")
})

test_that("pandas objects refuse comparison, truth value and text", {
  s <- py_stdlib("pandas")$Series(pandas_list(1L, 2L))
  df <- pandas_frame()
  for (x in list(s, df, df$columns)) {
    expect_missing(py_eq(x, 1L))
    expect_missing(py_ne(x, x))
    expect_missing(py_str(x))
    expect_missing(py_repr(x))
    expect_error(py_bool(x), "is ambiguous", class = "ValueError")
  }
  expect_missing(py_eq(df, df))
})

test_that("pandas types work with isinstance() and type()", {
  pd <- py_stdlib("pandas")
  s <- pd$Series(pandas_list(1L, 2L))
  df <- pandas_frame()
  expect_true(py_isinstance(s, pd$Series))
  expect_true(py_isinstance(df, pd$DataFrame))
  expect_true(py_isinstance(df, py_tuple(list(pd$Series, pd$DataFrame))))
  expect_false(py_isinstance(df, pd$Series))
  expect_false(py_isinstance(df$columns, pd$Series))
  expect_false(py_isinstance(3L, pd$Series))
  expect_true(py_is(py_type(s), pd$Series))
  expect_identical(py_getattr(py_type(df), "__name__"), "DataFrame")
  expect_error(py_add(1L, s), "'int' and 'Series'", class = "TypeError")
})

test_that("a DataFrame refuses data it cannot hold", {
  pd <- py_stdlib("pandas")
  rows <- pandas_list(pandas_list(1L, 2L), pandas_list(3L, 4L))
  s <- pd$Series(pandas_list(1L, 2L), index = pandas_list("p", "q"))
  names <- pandas_list("a", "b")
  one <- pandas_list(1L)
  expect_missing(pd$DataFrame(rows))
  expect_missing(pd$DataFrame(rows, columns = names))
  expect_missing(pd$DataFrame(pandas_list(py_builtin_dict(a = 1L))))
  expect_missing(pd$DataFrame(s))
  expect_missing(pd$DataFrame(pandas_frame()))
  expect_missing(pd$DataFrame(columns = names))
  expect_missing(pd$DataFrame(py_builtin_dict(a = s)))
  expect_missing(pd$DataFrame(py_builtin_dict(a = one, b = one), columns = pandas_list("b", "c")))
  expect_missing(pd$DataFrame(py_builtin_dict(a = pandas_list(1L, NULL))))
  numbered <- py_dict()
  numbered$set(1L, one)
  expect_missing(pd$DataFrame(numbered))
  expect_missing(pd$DataFrame(py_stdlib("numpy")$eye(2L)))
  expect_error(pd$DataFrame(py_stdlib("numpy")$eye(2L), columns = pandas_list("a")), "Shape of passed values", class = "ValueError")
  expect_error(pd$DataFrame(py_builtin_dict(a = 1L)), "you must pass an index", class = "ValueError")
  expect_error(
    pd$DataFrame(py_builtin_dict(a = pandas_list(1L, 2L), b = one)), "All arrays must be of the same length",
    class = "ValueError"
  )
})

test_that("a DataFrame keeps empty columns and repeats a single value", {
  pd <- py_stdlib("pandas")
  empty <- pd$DataFrame(py_builtin_dict(a = pandas_list(), b = pandas_list()))
  expect_identical(empty$shape$items, list(0L, 2L))
  text <- pd$DataFrame(py_builtin_dict(a = pandas_list(1L, 2L), b = "xy"))
  expect_identical(py_getitem(text, "b")$tolist()$as_r_list(), list("xy", "xy"))
})

test_that("setting a column refuses what it would get wrong", {
  pd <- py_stdlib("pandas")
  df <- pandas_frame()
  labelled <- pd$Series(pandas_list(1L, 2L), index = pandas_list(3L, 0L))
  expect_missing(py_setitem(df, "d", labelled))
  expect_missing(py_setitem(df, "d", pd$Series(pandas_list(1L))))
  expect_missing(py_setitem(df, "a", NULL))
  expect_missing(py_setitem(df, 1L, pandas_list(1L, 2L)))
  expect_missing(py_setitem(df, "d", pandas_list(1L, NULL)))
  expect_error(
    py_setitem(df, "d", pandas_list(1L)), "Length of values (1) does not match length of index (2)",
    fixed = TRUE, class = "ValueError"
  )
  expect_identical(df$columns$tolist()$as_r_list(), list("a", "b"))
  py_setitem(df, "d", "xy")
  expect_identical(py_getitem(df, "d")$tolist()$as_r_list(), list("xy", "xy"))
  built <- pd$DataFrame()
  py_setitem(built, "n", pandas_list(1L, 2L, 3L))
  expect_identical(built$shape$items, list(3L, 1L))
})

test_that("setting an attribute of a pandas object is refused, except the name", {
  df <- pandas_frame()
  s <- py_getitem(df, "a")
  names <- pandas_list("x", "y")
  expect_missing(py_setattr(df, "columns", names))
  expect_missing(py_setattr(df, "index", names))
  expect_missing(py_setattr(s, "index", names))
  py_setattr(s, "name", "z")
  expect_identical(s$name, "z")
})

test_that("a DataFrame selects columns and rows as pandas does", {
  df <- pandas_frame()
  expect_identical(py_collect(df$columns), list("a", "b"))
  expect_identical(py_getitem(df$columns, -1L), "b")
  expect_true(py_in("a", df))
  expect_true(py_in("a", df$columns))
  expect_false(py_in("z", df))
  expect_error(py_getitem(df, "z"), "z", class = "KeyError")
  expect_missing(py_getitem(df, pandas_list("a", "b")))
  expect_missing(df$tail(1L))
  expect_identical(df$tail(5L)$shape$items, list(2L, 2L))
  expect_identical(df$head(1L)$shape$items, list(1L, 2L))
  expect_missing(df$to_numpy())
})

test_that("a copy of a DataFrame is independent", {
  copy <- py_stdlib("copy")
  for (copied in list(copy$copy, copy$deepcopy, function(x) x$copy())) {
    df <- pandas_frame()
    out <- copied(df)
    py_setitem(out, "c", 1L)
    expect_identical(df$shape$items, list(2L, 2L))
    expect_identical(out$shape$items, list(2L, 3L))
  }
})
