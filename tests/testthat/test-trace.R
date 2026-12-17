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
  # Pass 2 was open at quit(); dft_finalize() at exit must still close it.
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

test_that("a loop made before dft_finalize opens no event after it", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'x <- dft_along(1:2, "late")',
    'writeLines("", file.path(dir, "w.txt"))',
    'dft_finalize()',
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

test_that("dft_initialize after dft_finalize is an error", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'dft_finalize()',
    'r <- tryCatch(dft_initialize(), dft_error = function(e) "err")',
    'stopifnot(identical(r, "err"))'
  ))
  expect_true(is.list(ev))
})

test_that("R joins a DFTracer that another library started", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'dft_region("joined", 1)',
    'pad()',
    'dft_finalize()',
    'stopifnot(!dft_enabled())',
    'other_meta("other_after_r")',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "joined"), 1L)
  end <- Filter(function(e) identical(e$name, "end"), ev)
  expect_identical(end[[1L]]$args$app$other_after_r, "1")
})

test_that("R keeps tracing after another library finalizes", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'dft_initialize()',
    'pad()',
    'other_init()',
    'other_fini()',
    'stopifnot(dft_enabled())',
    'dft_region("after_other", 1)'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "after_other"), 1L)
})

test_that("an R region joined late keeps tracing after the other finalizes", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'dft_finalize()',
    'stopifnot(!isTRUE(dftracer:::.dft$started))',
    'dft_region("first", 1)',
    'pad()',
    'other_fini()',
    'stopifnot(dft_enabled())',
    'dft_region("second", 1)'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "first"), 1L)
  expect_length(events_named(ev, "second"), 1L)
})

test_that("dft_initialize after the last finalize of another library is FALSE", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'other_fini()',
    'stopifnot(identical(dft_initialize(), FALSE), !dft_enabled())',
    'stopifnot(!isTRUE(dftracer:::.dft$started))'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_true(is.list(ev))
})

test_that("R under LD_PRELOAD keeps tracing after another library finalizes", {
  skip_without_shared_init()
  pre <- file.path(dirname(core_lib()), "libdftracer_preload.so")
  skip_if_not(file.exists(pre), "no DFTracer preload library")
  ev <- run_traced(c(
    OTHER_LIB,
    'stopifnot(dft_enabled())',
    'other_init()',
    'other_fini()',
    'dft_region("after_other", 1)',
    'dft_finalize()',
    'stopifnot(!dft_enabled())',
    'other_meta("after_r_finalize")'
  ), env = c(DFTRACER_INIT = "PRELOAD", LD_PRELOAD = pre))
  end <- Filter(function(e) identical(e$name, "end") &&
                  !is.null(e$args$app$after_r_finalize), ev)
  expect_length(end, 1L)
  expect_length(events_named(ev, "after_other"), 1L)
})

test_that("R joins a DFTracer that preload started from the YAML config", {
  skip_without_shared_init()
  pre <- file.path(dirname(core_lib()), "libdftracer_preload.so")
  skip_if_not(file.exists(pre), "no DFTracer preload library")
  cfg <- tempfile(fileext = ".yaml")
  writeLines(c("enable: true", "tracer:", "  init: PRELOAD"), cfg)
  ev <- run_traced(c(
    OTHER_LIB,
    'stopifnot(dft_enabled())',
    'dft_region("yaml_preload", 1)',
    'pad()'
  ), env = c(DFTRACER_INIT = NA, LD_PRELOAD = pre,
             DFTRACER_CONFIGURATION = cfg))
  expect_length(events_named(ev, "yaml_preload"), 1L)
})

test_that("a reloaded package takes its own reference", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'f <- function() {',
    '  dft_region("before_reload", 1)',
    '  old <- dft_along(1:2, "old_loop")',
    '  detach("package:dftracer", unload = TRUE)',
    '  library(dftracer)',
    '  dft_region("after_reload", 1)',
    '  for (i in old) NULL',
    '  for (i in dft_along(1:2, "reload_loop")) NULL',
    '}',
    'f()',
    'invisible(gc())',
    'other_fini()',
    'dft_region("late", 1)',
    'pad()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "after_reload"), 1L)
  expect_length(events_named(ev, "old_loop"), 0L)
  expect_length(events_named(ev, "reload_loop"), 2L)
  expect_length(events_named(ev, "late"), 1L)
})

test_that("an argument that finalizes R starts no loop or init", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'dft_region("joined", 1)',
    'pad()',
    'f <- function() {',
    '  for (i in dft_along(1:2, "fin_loop", k = {dft_finalize(); 1L})) NULL',
    '}',
    'f()',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "joined"), 1L)
  expect_length(events_named(ev, "fin_loop"), 0L)
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'dft_region("joined", 1)',
    'pad()',
    'dft_region("fin_region", 1, k = {dft_finalize(); 1L})',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "joined"), 1L)
  expect_length(events_named(ev, "fin_region"), 0L)
})

test_that("an as.character() method that finalizes R writes nothing", {
  skip_without_shared_init()
  method <- c(
    'as.character.fin <- function(x, ...) {',
    '  dft_finalize()',
    '  as.character(unclass(x))',
    '}',
    'fin <- function(x) structure(x, class = c("fin", class(x)))'
  )
  ev <- run_traced(c(
    OTHER_LIB, method,
    'other_init()',
    'dft_region("joined", 1)',
    'pad()',
    'dft_region(fin("fin_region"), 1)',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "joined"), 1L)
  expect_length(events_named(ev, "fin_region"), 0L)
  ev <- run_traced(c(
    OTHER_LIB, method,
    'other_init()',
    'dft_region("joined", 1)',
    'pad()',
    'f <- function() for (i in dft_along(1:2, fin("fin_loop"))) NULL',
    'f()',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "joined"), 1L)
  expect_length(events_named(ev, "fin_loop"), 0L)
  ev <- run_traced(c(
    OTHER_LIB, method,
    'other_init()',
    'dft_region("joined", 1)',
    'pad()',
    'dft_info(fin_key = fin(factor("v")))',
    'other_meta("after_info")',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  ends <- Filter(function(e) !is.null(e$args$app$after_info), ev)
  expect_length(ends, 1L)
  expect_null(ends[[1L]]$args$app$fin_key)
  ev <- run_traced(c(
    OTHER_LIB, method,
    'other_init()',
    'dft_region("joined", 1)',
    'pad()',
    'dft_mark_used(fin("fin_used"))',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "joined"), 1L)
  used <- names(unlist(lapply(ev, `[[`, "args")))
  expect_true(any(grepl("(^|\\.)used\\.R$", used)))
  expect_false(any(grepl("fin_used", used)))
  ev <- run_traced(c(
    OTHER_LIB,
    'as.double.fin <- function(x, ...) {',
    '  dft_finalize()',
    '  as.double(unclass(x))',
    '}',
    'length.lenobj <- function(x) structure(2, class = "fin")',
    'other_init()',
    'dft_region("joined", 1)',
    'pad()',
    'f <- function() {',
    '  for (i in dft_along(structure(list(), class = "lenobj"), "len_loop")) NULL',
    '}',
    'f()',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "joined"), 1L)
  expect_length(events_named(ev, "len_loop"), 0L)
})

test_that("a tag or field that finalizes R ends the call quietly", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'for (i in 1:5) dft_region("pad", 1)',
    'dft_region("outer", withCallingHandlers(',
    '  dft_tag(k = {dft_finalize(); 1L}),',
    '  warning = function(w) stop(w)))',
    'stopifnot(!dft_enabled())'
  ))
  expect_length(events_named(ev, "pad"), 5L)
  ev <- run_traced(c(
    'for (i in 1:5) dft_region("pad", 1)',
    'stopifnot(is.null(dft_info({dft_finalize(); 1L})))'
  ))
  expect_length(events_named(ev, "pad"), 5L)
  ev <- run_traced(c(
    'for (i in 1:5) dft_region("pad", 1)',
    'stopifnot(is.null(dft_tag({dft_finalize(); 1L})))'
  ))
  expect_length(events_named(ev, "pad"), 5L)
  ev <- run_traced(c(
    'for (i in 1:5) dft_region("pad", 1)',
    'stopifnot(identical(dft_region("unnamed", 2, {dft_finalize(); 1L}), 2))'
  ))
  expect_length(events_named(ev, "unnamed"), 0L)
  ev <- run_traced(c(
    'as.character.fin <- function(x, ...) {',
    '  dft_finalize()',
    '  as.character(unclass(x))',
    '}',
    'for (i in 1:5) dft_region("pad", 1)',
    'nm <- structure("fin_name", class = "fin")',
    'stopifnot(identical(dft_region(nm, 2, 1L), 2))'
  ))
  expect_length(events_named(ev, "fin_name"), 0L)
  ev <- run_traced(c(
    'as.character.fin <- function(x, ...) {',
    '  dft_finalize()',
    '  as.character(unclass(x))',
    '}',
    'for (i in 1:5) dft_region("pad", 1)',
    'nm <- structure("fin_type", class = "fin")',
    'stopifnot(identical(dft_region(nm, 2, .type = "bad"), 2))'
  ))
  expect_length(events_named(ev, "fin_type"), 0L)
})

test_that("a dft_along() element as a tag or field is written as a plain value", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'f <- function() {',
    '  a <- dft_along(7:7, "alt")',
    '  dft_info(alt_k = a)',
    '  dft_region("alt_tag", 1, k = a)',
    '}',
    'f()'
  ))
  expect_length(events_named(ev, "alt"), 1L)
  tag <- events_named(ev, "alt_tag")
  expect_length(tag, 1L)
  expect_identical(tag[[1L]]$args$k, 1L)
  ends <- Filter(function(e) !is.null(e$args$app$alt_k), ev)
  expect_length(ends, 1L)
  expect_identical(ends[[1L]]$args$app$alt_k, 1L)
})

test_that("a region reads its name before its tags and writes the checked value", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'as.vector.custom <- function(x, mode = "any") 99L',
    'cv <- structure(7L, class = "custom")',
    'x <- 1L',
    'dft_region({x <- 2L; "order_name"}, NULL, value = x)',
    'dft_region("cv_tag", 1, k = cv)',
    'dft_info(cv_info = cv)',
    'stopifnot(identical(dft_region("typed", 42, .cat = stop("unused"),',
    '                               .type = dft_event_type("test")), 42))',
    'as.integer.custom <- function(x, ...) 99L',
    'dft_info(ci_info = structure(7, class = "custom"))',
    'day <- as.Date("2020-01-01")',
    'dft_info(day_info = day)',
    'dft_region("days", 1, d = c(day, day + 1))',
    'is.na.liar <- function(x) FALSE',
    'liar <- structure(NA_real_, class = "liar")',
    'dft_info(na_info = liar)',
    'dft_region("na_tag", 1, k = liar)',
    'as.character.unk <- function(x, ...) {',
    '  ifelse(is.na(unclass(x)), "Unknown", levels(x)[unclass(x)])',
    '}',
    'unk <- function(x) structure(factor(x, levels = "a"),',
    '                             class = c("unk", "factor"))',
    'dft_info(unk_info = unk(NA))',
    'dft_region("unk_tag", 1, k = unk(NA), ks = unk(c("a", NA)))',
    'r6 <- structure(new.env(), class = c("Thing", "R6"))',
    'e <- tryCatch(dft_info(env_info = r6), error = identity)',
    'stopifnot(inherits(e, "dft_error"))',
    'stopifnot(is.null(dft_info(cx_info = NA_complex_)))',
    'as.character.coll <- function(x, ...) "one"',
    'coll <- structure(factor(c(NA, "a")), class = c("coll", "factor"))',
    'e <- tryCatch(dft_region("coll", 1, k = coll), error = identity)',
    'stopifnot(inherits(e, "dft_error"))',
    'is.na.lst <- function(x) TRUE',
    'e <- tryCatch(dft_info(l_info = structure(list(1), class = "lst")),',
    '              error = identity)',
    'stopifnot(inherits(e, "dft_error"))'
  ))
  unk_tag <- events_named(ev, "unk_tag")
  expect_length(unk_tag, 1L)
  expect_null(unk_tag[[1L]]$args[["k"]])
  expect_identical(unlist(unk_tag[[1L]]$args$ks), "a")
  app <- Filter(function(e) !is.null(e$args$app$day_info), ev)[[1L]]$args$app
  expect_null(app$na_info)
  expect_null(app$unk_info)
  expect_false(any(vapply(ev, function(e) !is.null(e$args$app$cx_info),
                          logical(1L))))
  na_tag <- events_named(ev, "na_tag")
  expect_length(na_tag, 1L)
  expect_null(na_tag[[1L]]$args$k)
  expect_length(events_named(ev, "typed"), 1L)
  app <- Filter(function(e) !is.null(e$args$app$day_info), ev)[[1L]]$args$app
  expect_identical(app$ci_info, 7L)
  expect_identical(app$day_info, "2020-01-01")
  days <- events_named(ev, "days")
  expect_length(days, 1L)
  expect_identical(unlist(days[[1L]]$args$d), c("2020-01-01", "2020-01-02"))
  ord <- events_named(ev, "order_name")
  expect_length(ord, 1L)
  expect_identical(ord[[1L]]$args$value, 2L)
  tag <- events_named(ev, "cv_tag")
  expect_length(tag, 1L)
  expect_identical(tag[[1L]]$args$k, 7L)
  ends <- Filter(function(e) !is.null(e$args$app$cv_info), ev)
  expect_length(ends, 1L)
  expect_identical(ends[[1L]]$args$app$cv_info, 7L)
})

test_that("an integer64 tag or field is written as its exact digits", {
  skip_without_dftracer()
  skip_if_not_installed("bit64")
  ev <- run_traced(c(
    'big <- bit64::as.integer64("9007199254740993")',
    'dft_region("i64", 1, id = big, ids = c(big, big), neg = -big,',
    '           one = I(big))',
    'dft_info(big_id = big)'
  ))
  r <- events_named(ev, "i64")
  expect_length(r, 1L)
  expect_identical(r[[1L]]$args$id, "9007199254740993")
  expect_identical(unlist(r[[1L]]$args$ids), rep("9007199254740993", 2L))
  expect_identical(r[[1L]]$args$neg, "-9007199254740993")
  expect_identical(r[[1L]]$args$one, list("9007199254740993"))
  ends <- Filter(function(e) !is.null(e$args$app$big_id), ev)
  expect_length(ends, 1L)
  expect_identical(ends[[1L]]$args$app$big_id, "9007199254740993")
})

test_that("dft_profile() does not stop tracing that an argument started", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'stopifnot(!dft_enabled())',
    'r <- tryCatch(dft_profile(1, .log_file = {dft_initialize(); NULL}),',
    '              error = identity)',
    'stopifnot(inherits(r, "dft_error"), dft_enabled())',
    'for (i in 1:5) dft_region("pad", 1)'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "pad"), 5L)
})

test_that("a .log_file method that reloads the package keeps one reference", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'old_finalize <- dft_finalize',
    'as.character.rel <- function(x, ...) {',
    '  detach("package:dftracer", unload = TRUE)',
    '  library(dftracer)',
    '  dft_region("new_ns", 1)',
    '  as.character(unclass(x))',
    '}',
    'log <- structure(file.path(tempdir(), "rel"), class = "rel")',
    'try(dft_initialize(.log_file = log), silent = TRUE)',
    'old_finalize()',
    'other_fini()',
    'dft_region("late", 1)',
    'pad()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "new_ns"), 1L)
  expect_length(events_named(ev, "late"), 1L)
})

test_that("dft_initialize() does not run its arguments when R traces", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'stopifnot(identical(dft_initialize(.bind = stop("ran")), FALSE))',
    'for (i in 1:5) dft_region("pad", 1)'
  ))
  expect_length(events_named(ev, "pad"), 5L)
})

test_that("dft_initialize() warns when tracing ignores its options", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'w <- tryCatch(dft_initialize(.data_dirs = dir, .log_file = "x"),',
    '  dft_warning = function(w) conditionMessage(w))',
    'stopifnot(grepl("`.log_file`, `.data_dirs` are ignored", w, fixed = TRUE))',
    'withCallingHandlers(stopifnot(identical(dft_initialize(), FALSE)),',
    '  warning = function(w) stop("warned: ", conditionMessage(w)))',
    'for (i in 1:5) dft_region("pad", 1)'
  ))
  expect_length(events_named(ev, "pad"), 5L)
})

test_that("dft_initialize() warns when a join ignores its options", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'w <- tryCatch(dft_initialize(.data_dirs = dir),',
    '  dft_warning = function(w) conditionMessage(w))',
    'stopifnot(grepl("joins its trace, so `.data_dirs` is ignored", w,',
    '  fixed = TRUE), dft_enabled())',
    'pad()',
    'dft_finalize()',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "pad"), 5L)
})

test_that("dft_profile() with no options joins with no warning", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'withCallingHandlers(dft_profile(pad()),',
    '  warning = function(w) stop("warned: ", conditionMessage(w)))',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "pad"), 5L)
})

test_that("dft_profile() reads forwarded options in the caller's frame", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'pad <- function() for (i in 1:5) dft_region("pad", 1)',
    'outer <- function(...) dft_profile(...)',
    'g <- function() {',
    '  lf <- Sys.getenv("DFTRACER_LOG_FILE")',
    '  outer(pad(), .log_file = lf)',
    '}',
    'e <- tryCatch(dft_profile(1, .data_dirs = 1), dft_error = identity)',
    'stopifnot(grepl(".data_dirs", conditionMessage(e), fixed = TRUE),',
    '  identical(conditionCall(e)[[1L]], as.name("dft_initialize")))',
    'g()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "pad"), 5L)
})

test_that("dft_profile() passes on a warning from an option expression", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'seen <- NULL',
    'own <- function() warning(warningCondition("own", class = "dft_warning"))',
    'r <- withCallingHandlers(',
    '  tryCatch(dft_profile(1, .log_file = {own(); stop("boom")}),',
    '    error = function(e) conditionMessage(e)),',
    '  dft_warning = function(w) {',
    '    seen <<- c(seen, conditionMessage(w))',
    '    invokeRestart("muffleWarning")',
    '  })',
    'stopifnot(identical(seen, "own"), identical(r, "boom"))'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_true(is.list(ev))
})

test_that("dft_profile() passes on an ignored-options warning from an option", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'seen <- NULL',
    'r <- withCallingHandlers(',
    '  tryCatch(dft_profile(1, .log_file = {',
    '    dft_initialize()',
    '    dft_initialize(.data_dirs = dir)',
    '    stop("boom")',
    '  }), error = function(e) conditionMessage(e)),',
    '  dft_ignored = function(w) {',
    '    seen <<- c(seen, conditionMessage(w))',
    '    invokeRestart("muffleWarning")',
    '  })',
    'stopifnot(length(seen) == 1L, identical(r, "boom"))',
    'for (i in 1:5) dft_region("pad", 1)'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "pad"), 5L)
})

test_that("a join warning made an error still finalizes dft_profile()", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'op <- options(warn = 2)',
    'r <- tryCatch(dft_profile(pad(), .data_dirs = dir),',
    '  error = function(e) "err")',
    'options(op)',
    'stopifnot(identical(r, "err"), !dftracer:::.dft$started)',
    'other_fini()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_true(is.list(ev))
})

test_that("an init argument that reloads the package keeps one reference", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'old_finalize <- dft_finalize',
    'try(dft_initialize(.bind = {',
    '  detach("package:dftracer", unload = TRUE)',
    '  library(dftracer)',
    '  dft_region("new_ns", 1)',
    '  TRUE',
    '}), silent = TRUE)',
    'old_finalize()',
    'other_fini()',
    'dft_region("late", 1)',
    'pad()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "new_ns"), 1L)
  expect_length(events_named(ev, "late"), 1L)
})

test_that("a reload after the last finalize does not start tracing", {
  skip_without_dftracer()
  ev <- run_traced(c(
    'for (i in 1:5) dft_region("pad", 1)',
    'dft_finalize()',
    'detach("package:dftracer", unload = TRUE)',
    'library(dftracer)',
    'stopifnot(identical(dft_initialize(), FALSE), !dft_enabled())'
  ))
  expect_true(is.list(ev))
})

test_that("a function kept from an unloaded namespace does not join", {
  skip_without_shared_init()
  ev <- run_traced(c(
    OTHER_LIB,
    'other_init()',
    'old_enabled <- dft_enabled',
    'old_finalize <- dft_finalize',
    'detach("package:dftracer", unload = TRUE)',
    'library(dftracer)',
    'dft_region("new_ns", 1)',
    'stopifnot(!old_enabled())',
    'old_finalize()',
    'other_fini()',
    'dft_region("late", 1)',
    'pad()'
  ), env = c(DFTRACER_INIT = "PRELOAD"))
  expect_length(events_named(ev, "late"), 1L)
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
