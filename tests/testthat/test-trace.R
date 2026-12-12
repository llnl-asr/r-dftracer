test_that("regions nest and carry their tags", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'dft_region("outer", {',
    '  dft_region("inner", Sys.sleep(0.01), n = 3L, x = 1.5, ok = TRUE,',
    '             s = "a", files = c("a", "b"), ids = c(1, 2),',
    '             rel = list(used = c("x", "y")))',
    '}, .cat = "IO")'
  ))
  outer <- events_named(ev, "outer")
  inner <- events_named(ev, "inner")
  expect_length(outer, 1L)
  expect_length(inner, 1L)
  o <- outer[[1]]
  i <- inner[[1]]
  expect_identical(o$cat, "IO")
  expect_true(i$ts >= o$ts && i$ts + i$dur <= o$ts + o$dur)
  a <- i$args
  expect_identical(a$n, 3L)
  expect_equal(a$x, 1.5)
  expect_identical(a$ok, 1L)
  expect_identical(a$s, "a")
  expect_identical(unlist(a$files), c("a", "b"))
  expect_identical(unlist(a$ids), c(1L, 2L))
  expect_identical(unlist(a$rel$used), c("x", "y"))
})

test_that("a POSIX event falls inside the R region that caused it", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'dft_region("write", writeLines("hello", file.path(dir, "f.txt")))'
  ))
  r <- events_named(ev, "write")[[1]]
  posix <- Filter(function(e) identical(e$cat, "POSIX") &&
                    identical(e$ph, 1L), ev)
  inside <- Filter(function(e) e$ts >= r$ts && e$ts + e$dur <= r$ts + r$dur,
                   posix)
  expect_gt(length(inside), 0L)
})

test_that("a region closes on error and dft_local closes on exit", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'try(dft_region("boom", stop("x")), silent = TRUE)',
    'f <- function() { dft_local("loc", k = 1L); dft_tag(extra = "y"); 1 }',
    'f()'
  ))
  expect_length(events_named(ev, "boom"), 1L)
  loc <- events_named(ev, "loc")
  expect_length(loc, 1L)
  expect_identical(loc[[1]]$args$extra, "y")
})

test_that("two dft_local calls in one frame close inner first", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- function() {',
    '  dft_local("outer"); Sys.sleep(0.002)',
    '  dft_local("inner"); Sys.sleep(0.002)',
    '  dft_tag(t = "i")',
    '}',
    'f()'
  ))
  outer <- events_named(ev, "outer")[[1]]
  inner <- events_named(ev, "inner")[[1]]
  expect_identical(inner$args$t, "i")
  expect_null(outer$args$t)
  expect_lte(inner$ts + inner$dur, outer$ts + outer$dur)
  expect_gte(inner$ts, outer$ts)
})

test_that("non-ASCII tags survive a gc() before the region closes", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'dft_region("utf", { gc(); gc() }, city = "Z\\u00fcrich",',
    '           list = c("\\u00e9t\\u00e9", "x"))'
  ))
  u <- events_named(ev, "utf")[[1]]
  expect_identical(u$args$city, "Z\u00fcrich")
  expect_identical(unlist(u$args$list), c("\u00e9t\u00e9", "x"))
})

test_that("dft_fn writes one event per call with steps and literal args", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'sq <- dft_fn(function(x, n = 1L) x^2, .name = "sq", .step = "step",',
    '             .include_args = "*", .exclude_args = "x")',
    'k <- 7L',
    'invisible(lapply(1:3, sq))',
    'sq(2, n = 5L)',
    'sq(2, n = k)'
  ))
  sq <- events_named(ev, "sq")
  expect_length(sq, 5L)
  steps <- vapply(sq, function(e) e$args$step, 1L)
  expect_setequal(steps, 1:5)
  ns <- unlist(lapply(sq, function(e) e$args$n))
  expect_identical(ns, c(5L, 7L))
  expect_false(any(vapply(sq, function(e) !is.null(e$args$x), TRUE)))
})

test_that("dft_along writes one event per pass", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- function() for (i in dft_along(1:3, "pass", tag = "t")) Sys.sleep(0.001)',
    'f()',
    'for (j in dft_along(letters[1:2], "top")) Sys.sleep(0.001)',
    'g <- function() for (i in dft_along(1:5, "brk")) if (i == 2) break',
    'g()'
  ))
  pass <- events_named(ev, "pass")
  expect_length(pass, 3L)
  expect_setequal(vapply(pass, function(e) e$args$step, 1L), 1:3)
  expect_true(all(vapply(pass, function(e) e$args$tag, "") == "t"))
  expect_length(events_named(ev, "top"), 2L)
  expect_length(events_named(ev, "brk"), 2L)
})

test_that("R exits cleanly with a loop pass still open", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'for (i in dft_along(1:3, "exit")) if (i == 2) {',
    '  writeLines("", file.path(dir, "early.txt"))',
    '  gc()',
    '  quit(save = "no")',
    '}'
  ))
  # Pass 2 was open at quit(); dft_stop() at exit must still close it.
  expect_setequal(vapply(events_named(ev, "exit"), function(e) e$args$step,
                         1L), 1:2)
})

test_that("traced arguments named like the wrapper state still work", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- dft_fn(function(name, tags, state) paste(name, tags, state),',
    '            .name = "shadow", .include_args = "*")',
    'stopifnot(identical(f("a", "b", "c"), "a b c"))'
  ))
  s <- events_named(ev, "shadow")
  expect_length(s, 1L)
  expect_identical(s[[1]]$args$name, "a")
})

test_that("dft_trace traces a package and untrace restores it", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'library(tools)',
    'dft_trace("tools", .include = "file_ext")',
    'tools::file_ext("a.txt")',
    'file_ext("b.csv")',
    'dft_untrace("tools")',
    'file_ext("c.R")'
  ))
  fe <- events_named(ev, "file_ext")
  expect_length(fe, 2L)
  expect_identical(fe[[1]]$cat, "tools")
})

test_that("dft_trace on globalenv traces script functions", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'work <- function(x) x + 1',
    'dft_trace(globalenv())',
    'work(1); work(2)'
  ))
  expect_length(events_named(ev, "work"), 2L)
})

test_that("records and run info reach the trace", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'dft_record("dataset", rows = 10L, path = "a.csv")',
    'dft_info(run_id = "abc", nodes = 4L, ratio = 0.5, big = 1e10, top = Inf)'
  ))
  rec <- events_named(ev, "dataset", ph = 4L)
  expect_length(rec, 1L)
  expect_identical(rec[[1]]$args$rows, 10L)
  end <- Filter(function(e) identical(e$name, "end"), ev)
  expect_length(end, 1L)
  txt <- jsonlite::toJSON(end[[1]]$args, auto_unbox = TRUE)
  expect_match(txt, "abc")
  expect_match(txt, "R_APP")
  app <- end[[1]]$args$app
  expect_identical(app$nodes, 4L)
  expect_identical(app$top, "Inf")
  if (.Call(dftracer:::dft_c_r_layer) < 128L) {
    expect_identical(app$ratio, 0.5)
    expect_identical(app$big, 1e10)
  } else {
    expect_identical(app$ratio, "0.5")
    expect_identical(app$big, "10000000000")
  }
})

test_that("a loop made before dft_stop opens no event after it", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'x <- dft_along(1:2, "late")',
    'writeLines("", file.path(dir, "w.txt"))',
    'dft_stop()',
    's <- 0L',
    'for (i in x) s <- s + i',
    'stopifnot(s == 3L)'
  ))
  expect_length(events_named(ev, "late"), 0L)
})

test_that("argument tags do not read the elements of an ALTREP value", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- dft_fn(function(a) NULL, .name = "peek", .include_args = "*")',
    'g <- function() {',
    '  x <- dft_along(7L, "one")',
    '  f(x)',
    '  eval(as.call(list(f, x)))',
    '  for (i in x) stopifnot(i == 1L)',
    '}',
    'g()'
  ))
  peek <- events_named(ev, "peek")
  expect_length(peek, 2L)
  expect_true(all(vapply(peek, function(e) is.null(e$args$a), TRUE)))
  expect_length(events_named(ev, "one"), 1L)
})

test_that("a traced glob2rx() with argument tags can be untraced", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'dft_trace("utils", .include = "glob2rx", .include_args = "*")',
    'stopifnot(identical(utils::glob2rx("a*"), "^a"))',
    'stopifnot(identical(dft_untrace("utils", .include = "glob2rx"), "glob2rx"))',
    'stopifnot(!inherits(utils::glob2rx, "dft_traced"))'
  ))
  # dft_untrace() calls glob2rx() too, before it puts the original back.
  expect_length(events_named(ev, "glob2rx"), 2L)
})

test_that("a loop vector made in an earlier top-level statement stays closed", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'x <- dft_along(1:3, "early")',
    'for (i in x) NULL',
    'dft_region("after", NULL)',
    'r <- tryCatch(dft_local("bad", .local_envir = NULL),',
    '              dft_error = function(e) "err")',
    'stopifnot(identical(r, "err"))',
    'g <- function() dft_local("bad", .local_envir = new.env())',

    'r <- tryCatch(g(), dft_error = function(e) "err")',
    'stopifnot(identical(r, "err"))',
    'dft_region("last", NULL)'
  ))
  expect_length(events_named(ev, "early"), 0L)
  expect_length(events_named(ev, "bad"), 0L)
  expect_length(events_named(ev, "after"), 1L)
  expect_length(events_named(ev, "last"), 1L)
})

test_that("scoped regions work without utils attached", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- function() { dft_local("bare"); 1 }',
    'stopifnot(f() == 1)'
  ), env = c(R_DEFAULT_PACKAGES = "NULL"))
  expect_length(events_named(ev, "bare"), 1L)
})

test_that("dft_start after dft_stop is an error", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'dft_stop()',
    'r <- tryCatch(dft_start(), dft_error = function(e) "err")',
    'stopifnot(identical(r, "err"))'
  ))
  expect_true(is.list(ev))
})

test_that("nested dft_along loops each keep their passes", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- function() {',
    '  for (i in dft_along(1:3, "outer")) {',
    '    for (j in dft_along(1:2, "inner")) Sys.sleep(0.001)',
    '  }',
    '}',
    'f()'
  ))
  expect_length(events_named(ev, "outer"), 3L)
  expect_length(events_named(ev, "inner"), 6L)
})

test_that("subsets and copies of a dft_along vector open no region", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- function() {',
    '  # R 4.7 makes a huge subscript an error; match what base R does, also',
    '  # on a vector that has no plain copy yet.',
    '  big <- function(v) tryCatch(v[c(1e20, Inf)], error = conditionMessage)',
    '  stopifnot(identical(big(dft_along(1:5, "sub")), big(c(1L, 2:5))))',
    '  x <- dft_along(1:5, "sub")',
    '  stopifnot(identical(x[2:3], 2:3), identical(head(x, 2), 1:2),',
    '            identical(x[c(5, 9, 3e9, Inf)], c(5L, NA, NA, NA)),',
    '            identical(x[-1], 2:5))',
    '  # An index past the end copies nothing.',
    '  z <- dft_along(seq_len(5e7), "sub")',
    '  base <- gc(reset = TRUE)[2L, 6L]',
    '  stopifnot(identical(z[5e7 + 1], NA_integer_), gc()[2L, 6L] - base < 100)',
    '  stopifnot(identical(big(x), big(c(1L, 2:5))))',
    '  r <- tryCatch(x[quote(stop("ran"))], error = conditionMessage)',
    '  stopifnot(!identical(r, "ran"))',
    '  y <- x; y[1] <- 9L',
    '  stopifnot(identical(y, c(9L, 2:5)))',
    '}',
    'f()'
  ))
  expect_length(events_named(ev, "sub"), 0L)
})

test_that("bad names are errors, not crashes", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'for (bad in list(NULL, character(), NA_character_, 1)) {',
    '  stopifnot(inherits(tryCatch(dft_region(bad, 1), error = identity),',
    '                     "dft_error"))',
    '}',
    'stopifnot(inherits(tryCatch(dft_mark_used(NULL), error = identity),',
    '                   "dft_error"))'
  ))
  expect_true(length(ev) > 0L)
})

test_that("non-finite and negative values reach the trace as valid JSON", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- dft_fn(function(n) n, .name = "neg", .include_args = "n")',
    'f(n = -3L)',
    'dft_region("inf", 1, big = Inf, one = I(4L))'
  ))
  expect_identical(events_named(ev, "neg")[[1]]$args$n, -3L)
  inf <- events_named(ev, "inf")[[1]]
  expect_identical(inf$args$big, "Inf")
  expect_identical(inf$args$one, list(4L))
})

test_that("a loop made early still traces when it runs after another", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- function() {',
    '  a <- dft_along(1:2, "a")',
    '  b <- dft_along(1:3, "b")',
    '  for (i in a) Sys.sleep(0.001)',
    '  for (j in b) Sys.sleep(0.001)',
    '}',
    'f()'
  ))
  expect_length(events_named(ev, "a"), 2L)
  expect_length(events_named(ev, "b"), 3L)
})

test_that("an inner loop vector made once traces on every outer pass", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- function() {',
    '  inner <- dft_along(1:2, "inner")',
    '  for (i in dft_along(1:3, "outer")) for (j in inner) Sys.sleep(0.001)',
    '}',
    'f()'
  ))
  expect_length(events_named(ev, "outer"), 3L)
  expect_length(events_named(ev, "inner"), 6L)
})
