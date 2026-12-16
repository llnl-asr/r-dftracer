test_that("dft_available() matches the expected build", {
  expect <- Sys.getenv("DFT_EXPECT_AVAILABLE")
  skip_if(!nzchar(expect), "DFT_EXPECT_AVAILABLE not set")
  expect_identical(dft_available(), expect == "1")
})

test_that("verbs are no-ops when tracing is off", {
  skip_if(dft_enabled())
  expect_identical(dft_region("r", 1 + 1, a = 1L), 2)
  expect_null(dft_local("l"))
  expect_null(dft_tag(a = 1L))
  expect_null(dft_record("rec", a = 1L))
  expect_null(dft_info(a = 1L))
  expect_identical(as.integer(dft_along(1:3, "p")), 1:3)
  f <- dft_fn(function(x) x * 2)
  expect_identical(f(2), 4)
})

test_that("dft_fn keeps the formals and the result", {
  f <- function(a, b = 2) a + b
  g <- dft_fn(f)
  expect_identical(names(formals(g)), c("a", "b"))
  expect_identical(g(1), 3)
  expect_identical(g(b = 5, a = 1), 6)
  expect_s3_class(g, "dft_traced")
  expect_identical(dft_fn(f, .enabled = FALSE), f)
})

test_that("dft_fn keeps lazy evaluation and substitute()", {
  f <- function(x, y) if (missing(y)) deparse(substitute(x)) else y
  g <- dft_fn(f)
  expect_identical(g(a + b), "a + b")
  expect_identical(g(stop("never"), 1), 1)
})

test_that("the dft_fn factory fills in settings", {
  io <- dft_fn(.cat = "IO")
  expect_s3_class(io, "dft_fn")
  g <- io(function(x) x)
  expect_identical(attr(g, "dft_settings")$cat, "IO")
  expect_identical(g(3), 3)
})

test_that("dft_event_type checks its input", {
  t <- dft_event_type("ckpt", .aggregatable = FALSE)
  expect_s3_class(t, "dft_event_type")
  expect_identical(dft_event_type("x", .layer = 2)$layer, 130L)
  expect_error(dft_event_type("x", .layer = 200), class = "dft_error")
})

test_that("dft_trace wraps and restores an environment", {
  e <- new.env()
  e$f <- function(x) x + 1
  e$g <- function(x) x + 2
  orig <- e$f
  expect_identical(dft_trace(e, .include = "f"), "f")
  expect_s3_class(e$f, "dft_traced")
  expect_identical(e$f(1), 2)
  expect_identical(dft_trace(e, .include = "f"), "f")
  expect_identical(attr(e$f, "dft_original"), orig)
  expect_identical(nrow(dft_traced()), 1L)
  expect_identical(dft_untrace(e), "f")
  expect_identical(e$f, orig)
  expect_identical(nrow(dft_traced()), 0L)
})

test_that("dft_fn arguments cannot shadow the wrapper state", {
  f <- function(orig, state, call, caller, name, tags, t) {
    paste(orig, state, call, caller, name, tags, t)
  }
  g <- dft_fn(f, .step = "step", .include_args = "*")
  expect_identical(g(1, 2, 3, 4, 5, 6, 7), "1 2 3 4 5 6 7")
})

test_that(".step must be one string", {
  expect_error(dft_fn(identity, .step = 1), class = "dft_error")
  expect_error(dft_fn(identity, .step = c("a", "b")), class = "dft_error")
  expect_error(dft_along(1:2, "p", .step = NA_character_), class = "dft_error")
  expect_error(dft_along(1:2, "p", .step = NULL), class = "dft_error")
})

test_that("a .f that is not a function names the user's call", {
  e <- tryCatch(dft_fn(42), dft_error = function(e) e)
  expect_identical(conditionCall(e), quote(dft_fn(42)))
  wrap <- dft_fn()
  e <- tryCatch(wrap("x"), dft_error = function(e) e)
  expect_identical(conditionCall(e), quote(wrap("x")))
})

test_that("bad input to the type and loop helpers is a dft_error", {
  expect_error(dft_event_type("x", .layer = "10"), class = "dft_error")
  expect_error(dft_event_type("x", .layer = TRUE), class = "dft_error")
  expect_error(dft_event_type("x", .kind = "other"), class = "dft_error")
  expect_error(dft_along(1:2, NULL), class = "dft_error")
  expect_error(dft_along(1:2, character()), class = "dft_error")
})

test_that("tag rules keep I(), turn Inf into a string and reject odd types", {
  norm <- dftracer:::norm_tags
  expect_s3_class(norm(list(a = I(3L)))$a, "AsIs")
  expect_identical(norm(list(a = Inf))$a, "Inf")
  expect_error(norm(list(a = list(b = new.env()))), class = "dft_error")
  expect_error(norm(list(a = 1i)), class = "dft_error")
})

test_that("an integer64 tag needs bit64 and is never read as a double", {
  skip_if(isNamespaceLoaded("bit64"))
  big <- structure(1, class = "integer64")
  norm <- dftracer:::norm_tags
  expect_error(norm(list(id = big)), class = "dft_error")
  ids <- structure(c(1, 2), class = "integer64")
  expect_error(norm(list(id = ids)), class = "dft_error")
  # The bits of a negative integer64 read as NaN without bit64.
  neg <- structure(NaN, class = "integer64")
  expect_error(norm(list(id = neg)), class = "dft_error")
  expect_error(norm(list(id = I(neg))), class = "dft_error")
})

test_that("an S4 or R6 tag is a dft_error", {
  norm <- dftracer:::norm_tags
  num <- setClass("DftNum", contains = "numeric", where = environment())
  expect_error(norm(list(x = num(1))), class = "dft_error")
  expect_error(norm(list(x = num(NA_real_))), class = "dft_error")
  expect_error(norm(list(x = list(a = num(1)))), class = "dft_error")
  # An R6 object is an environment with a class, which unclass() refuses.
  r6 <- structure(new.env(), class = c("Thing", "R6"))
  expect_error(norm(list(x = list(a = r6))), class = "dft_error")
})

test_that("an NA tag name or an empty .kind is a dft_error", {
  norm <- dftracer:::norm_tags
  expect_error(norm(setNames(list(1L), NA_character_)), class = "dft_error")
  expect_error(norm(list(rel = setNames(list(1L), NA_character_))),
               class = "dft_error")
  expect_error(dft_event_type("c", .kind = character()), class = "dft_error")
})

test_that("an empty list tag is skipped like NULL", {
  norm <- dftracer:::norm_tags
  expect_identical(norm(list(k = list(), n = 1L)), list(n = 1L))
})

test_that("a NULL or empty list inside a list tag is skipped", {
  norm <- dftracer:::norm_tags
  expect_identical(norm(list(l = list(a = NULL, b = list(), c = 1L))),
                   list(l = list(c = 1L)))
  expect_identical(norm(list(l = list(a = NULL, b = list()), n = 1L)),
                   list(n = 1L))
  expect_identical(norm(list(l = list(a = character(), b = NA, c = 2L))),
                   list(l = list(c = 2L)))
  expect_identical(norm(list(l = list(a = NA_character_), n = 1L)),
                   list(n = 1L))
  expect_error(norm(list(l = list(a = list(1L)))), class = "dft_error")
})

test_that("a year outside 0000 to 9999 is ISO 8601 expanded text", {
  norm <- dftracer:::norm_tags
  year <- function(y) {
    lt <- as.POSIXlt("2000-06-01 10:30:00", tz = "UTC")
    lt$year <- y - 1900L
    as.POSIXct(lt)
  }
  t <- c(year(999L), year(12345L), year(-1L))
  expect_identical(norm(list(d = as.Date(t)))$d,
                   c("0999-06-01", "+12345-06-01", "-0001-06-01"))
  expect_identical(norm(list(t = t))$t,
                   c("0999-06-01T10:30:00.000000Z",
                     "+12345-06-01T10:30:00.000000Z",
                     "-0001-06-01T10:30:00.000000Z"))
  expect_identical(norm(list(t = as.POSIXlt(t)))$t, norm(list(t = t))$t)
  end <- as.POSIXct("9999-12-31 23:59:59.9999999", tz = "UTC")
  expect_identical(norm(list(t = end))$t, "+10000-01-01T00:00:00.000000Z")
  odd <- .POSIXct(c(0, NA, Inf, 1e18), "UTC")
  expect_identical(unclass(norm(list(t = odd))$t),
                   "1970-01-01T00:00:00.000000Z")
  expect_identical(unclass(norm(list(d = .Date(c(0, NA, -Inf, 1e15))))$d),
                   "1970-01-01")
})

test_that("a date tag is ISO text and an NA date is skipped", {
  norm <- dftracer:::norm_tags
  t <- as.POSIXct("2026-12-16 10:30:00.5", tz = "UTC")
  got <- norm(list(d = as.Date("2026-12-16"), t = t, lt = as.POSIXlt(t),
                   ds = as.Date(c("2026-12-16", NA, "2026-12-17")),
                   na = as.Date(NA), n = list(d = as.Date("2026-12-16"))))
  expect_identical(got$d, "2026-12-16")
  expect_identical(got$t, "2026-12-16T10:30:00.500000Z")
  expect_identical(got$lt, got$t)
  expect_identical(got$ds, c("2026-12-16", "2026-12-17"))
  expect_false("na" %in% names(got))
  expect_identical(got$n, list(d = "2026-12-16"))
  asis <- norm(list(d = I(as.Date("2026-12-16")), t = I(t)))
  expect_s3_class(asis$d, "AsIs")
  expect_identical(unclass(asis$d), "2026-12-16")
  expect_s3_class(asis$t, "AsIs")
  frac <- as.POSIXct(c("2026-12-16 10:30:00.1", "2026-12-16 10:30:00.123456"),
                     tz = "UTC")
  expect_identical(norm(list(f = frac))$f,
                   c("2026-12-16T10:30:00.100000Z",
                     "2026-12-16T10:30:00.123456Z"))
  far <- as.POSIXct(c("2107-01-01 00:00:00.1", "2026-12-16 10:30:59.9999999"),
                    tz = "UTC")
  expect_identical(norm(list(f = far))$f,
                   c("2107-01-01T00:00:00.100000Z",
                     "2026-12-16T10:31:00.000000Z"))
  op <- options(OutDec = ",")
  on.exit(options(op))
  expect_identical(norm(list(t = t))$t, "2026-12-16T10:30:00.500000Z")
})

test_that("a dft_fn factory tag replaces the tag of the same name", {
  utc <- as.POSIXlt("2026-12-16 10:30:00", tz = "UTC")
  chi <- as.POSIXlt("2026-12-16 10:30:00", tz = "America/Chicago")
  io <- dft_fn(t = utc, l = list(a = 1L), e = list(a = 1L))
  g <- io(function(x) x, t = chi, l = list(b = 2L), e = list())
  tags <- dftracer:::norm_tags(attr(g, "dft_settings")$tags)
  expect_identical(tags$t, "2026-12-16T16:30:00.000000Z")
  expect_identical(tags$l, list(b = 2L))
  expect_false("e" %in% names(tags))
  dup <- dft_fn(a = 1L, a = 2L)
  g <- dup(function(x) x, a = 3L)
  expect_identical(dftracer:::norm_tags(attr(g, "dft_settings")$tags),
                   list(a = 3L))
})

test_that("a fractional double vector tag keeps a dot under OutDec", {
  op <- options(OutDec = ",")
  on.exit(options(op))
  expect_identical(dftracer:::norm_tags(list(x = c(1.5, 2.5)))$x,
                   c("1.5", "2.5"))
})

test_that("literal_args keeps negative numbers and skips other types", {
  f <- function(n, z, s) NULL
  got <- dftracer:::literal_args(f, quote(f(n = -3, z = 1i, s = "a")),
                                 globalenv(), "*", NULL)
  expect_identical(got, list(n = -3, s = "a"))
})

test_that("dft_untrace reads .exclude only when .include matches", {
  e <- new.env()
  e$f <- function() 1
  dft_trace(e, .include = "f")
  expect_identical(dft_untrace(e, .include = "other", .exclude = stop("ran")),
                   character(0))
  expect_identical(dft_untrace(e), "f")
})

test_that("dft_untrace keeps a binding replaced after tracing", {
  e <- new.env()
  e$f <- function(x) x
  dft_trace(e, .include = "f")
  mine <- function(x) x * 10
  e$f <- mine
  dft_untrace(e)
  expect_identical(e$f, mine)
})

test_that("tracing again with other settings warns", {
  e <- new.env()
  e$f <- function(x) x
  dft_trace(e, .include = "f", .cat = "A")
  expect_warning(dft_trace(e, .include = "f", .cat = "A", k = 1L),
                 class = "dft_warning")
  dft_untrace(e)
})

test_that("a wrapped function runs each argument once in a plain call", {
  n <- 0L
  g <- dft_fn(identity)
  expect_identical(g({
    n <- n + 1L
    n
  }), 1L)
  expect_identical(n, 1L)
  p <- dft_fn(function(a, b) if (missing(b)) "missing" else b)
  q <- function(y) p(1, y)
  expect_identical(q(), "missing")
  expect_identical(dft_fn(function() 7)(), 7)
  expect_identical(unlist(Map(dft_fn(function(a, b) a + b), 1:2, 3:4)),
                   c(4L, 6L))
})

test_that("untrace skips an active binding", {
  e <- new.env()
  e$f <- function(x) x
  dft_trace(e, .include = "f")
  rm("f", envir = e)
  makeActiveBinding("f", function() stop("getter ran"), e)
  expect_identical(dft_untrace(e), "f")
})

test_that("literal_args skips empty arguments", {
  f <- function(x, i, j) NULL
  got <- dftracer:::literal_args(f, quote(f(x, , 2)), globalenv(), "*", NULL)
  expect_identical(got, list(j = 2))
})

test_that("an I() factor tag keeps its labels", {
  expect_identical(unclass(dftracer:::norm_tags(list(a = I(factor("b"))))$a),
                   "b")
})

test_that("tracing again skips a function replaced since", {
  e <- new.env()
  e$f <- function(x) x
  dft_trace(e, .include = "f")
  mine <- function(x) x * 2
  e$f <- mine
  w <- character()
  done <- withCallingHandlers(
    dft_trace(e, .include = "f", .cat = "B"),
    dft_warning = function(c) {
      w <<- c(w, conditionMessage(c))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(done, character())
  expect_length(w, 1L)
  expect_match(w, "replaced since it was traced")
  expect_identical(e$f, mine)
  dft_untrace(e)
})

test_that("the preload check matches only the preload library", {
  rx <- dftracer:::PRELOAD_RX
  expect_true(grepl(rx, "/opt/dft/lib/libdftracer_preload.so"))
  expect_true(grepl(rx, "libjemalloc.so:/x/libdftracer_preload.so.4.4.0"))
  expect_false(grepl(rx, "/opt/dftracer/lib/libjemalloc.so"))
  expect_false(grepl(rx, "/opt/libdftracer_preload.so.disabled"))
  expect_false(grepl(rx, "/opt/libdftracer_preload.so.d/other.so"))
})

test_that("a warning as error leaves the registry in step", {
  e <- new.env()
  e$f <- function(x) x
  dft_trace(e, .include = "f", .cat = "A")
  op <- options(warn = 2)
  on.exit(options(op), add = TRUE)
  expect_error(dft_trace(e, .include = "f", .cat = "B"))
  expect_identical(attr(e$f, "dft_settings")$cat, "B")
  expect_identical(dft_untrace(e), "f")
  expect_false(inherits(e$f, "dft_traced"))
})

test_that("the preload check needs the start env and the mapped library", {
  maps <- tempfile()
  environ <- tempfile()
  put_env <- function(...) {
    writeBin(unlist(lapply(c(...), function(v) c(charToRaw(v), as.raw(0)))),
             environ)
  }
  lib <- "7f00-7f01 r-xp 0 08:01 1 /opt/lib/libdftracer_preload.so"
  writeLines("7f00-7f01 r-xp 0 08:01 1 /usr/lib/libc.so.6", maps)
  put_env("LD_PRELOAD=/missing/libdftracer_preload.so", "DFTRACER_ENABLE=1")
  expect_false(dftracer:::preload_loaded(maps, environ))
  writeLines(lib, maps)
  expect_true(dftracer:::preload_loaded(maps, environ))
  put_env("LD_PRELOAD=/proc/self/fd/9", "DFTRACER_ENABLE=1")
  expect_true(dftracer:::preload_loaded(maps, environ))
  put_env("DFTRACER_ENABLE=1")
  expect_false(dftracer:::preload_loaded(maps, environ))
  put_env("LD_PRELOAD=/opt/lib/libdftracer_preload.so", "DFTRACER_ENABLE=0")
  expect_false(dftracer:::preload_loaded(maps, environ))
  put_env("NOTE=x\nLD_PRELOAD=/opt/lib/libdftracer_preload.so",
          "DFTRACER_ENABLE=1")
  expect_false(dftracer:::preload_loaded(maps, environ))
  writeBin(c(charToRaw("BAD="), as.raw(0xff), as.raw(0),
             charToRaw("LD_PRELOAD=/x/libdftracer_preload.so"), as.raw(0),
             charToRaw("DFTRACER_ENABLE=1"), as.raw(0)), environ)
  expect_true(dftracer:::preload_loaded(maps, environ))
})

test_that("tracing base or dftracer by environment is an error", {
  expect_error(dft_trace(baseenv()), class = "dft_error")
  expect_error(dft_trace(asNamespace("dftracer")), class = "dft_error")
  expect_error(dft_trace(as.environment("package:base")), class = "dft_error")
})

test_that("dft_initialize() does not run its arguments without DFTracer", {
  skip_if(dft_available())
  expect_false(dft_initialize(.bind = stop("ran")))
})

test_that(".process_id must be a whole number in integer range", {
  skip_if_not(dft_available())
  skip_if(dft_enabled())
  expect_error(dft_initialize(.process_id = 1.9), class = "dft_error")
  expect_error(dft_initialize(.process_id = 1e10), class = "dft_error")
})

test_that("tracing an unexported function twice gives no warning", {
  dft_trace("utils", .include = "head.default")
  expect_no_warning(dft_trace("utils", .include = "head.default"))
  dft_untrace("utils", .include = "head.default")
  expect_false(inherits(utils:::head.default, "dft_traced"))
})

test_that("a wrapper keeps the environment of the function", {
  e <- new.env()
  e$helper <- 5
  f <- local(function(x) x, e)
  expect_identical(environment(dft_fn(f)), e)
  expect_identical(get("helper", envir = environment(dft_fn(f))), 5)
  expect_identical(environment(dft_fn(sum)), baseenv())
})

test_that("untrace by namespace restores the attached copy too", {
  dft_trace("utils", .include = "head")
  dft_untrace(asNamespace("utils"), .include = "head")
  expect_false(inherits(utils::head, "dft_traced"))
  expect_false(inherits(get("head", envir = as.environment("package:utils")),
                        "dft_traced"))
})

test_that("tracing by name then by namespace keeps the same settings", {
  dft_trace("utils", .include = "head")
  expect_no_warning(dft_trace(asNamespace("utils"), .include = "head"))
  expect_no_warning(dft_trace(c(p = "utils"), .include = "head"))
  dft_untrace("utils", .include = "head")
})

test_that("literal_args reads plain variables but never runs a lazy argument", {
  f <- function(id, n, x) NULL
  ran <- FALSE
  caller <- function(lazy) {
    sample <- "WT_1"
    dftracer:::literal_args(f, quote(f(sample, lazy, missing_var)),
                            environment(), "*", NULL)
  }
  got <- caller({
    ran <<- TRUE
    3
  })
  expect_identical(got, list(id = "WT_1"))
  expect_false(ran)
  e <- new.env()
  delayedAssign("later", {
    ran <<- TRUE
    "x"
  }, assign.env = e)
  expect_identical(dftracer:::literal_args(f, quote(f(later)), e, "*", NULL),
                   list())
  expect_false(ran)
  assign("is.na.dft_review_cls", function(x) stop("method ran"),
         envir = globalenv())
  on.exit(rm("is.na.dft_review_cls", envir = globalenv()), add = TRUE)
  assign("cls", structure(1L, class = "dft_review_cls"), envir = e)
  expect_identical(dftracer:::literal_args(f, quote(f(cls)), e, "*", NULL),
                   list())
  fwd <- function(x) dftracer:::literal_args(f, quote(f(x)), environment(),
                                             "*", NULL)
  expect_identical(fwd(), list())
  makeActiveBinding("act", function() stop("getter ran"), e)
  expect_identical(dftracer:::literal_args(f, quote(f(act)), e, "*", NULL),
                   list())
})

test_that("literal_args runs no Ops method for a negated classed value", {
  f <- function(x) x
  assign("Ops.dft_review_neg", function(e1, e2) stop("Ops ran"),
         envir = globalenv())
  on.exit(rm("Ops.dft_review_neg", envir = globalenv()), add = TRUE)
  assign("is.numeric.dft_review_neg", function(x) stop("is.numeric ran"),
         envir = globalenv())
  on.exit(rm("is.numeric.dft_review_neg", envir = globalenv()), add = TRUE)
  obj <- structure(1, class = "dft_review_neg")
  call <- bquote(f(-.(obj)))
  expect_identical(dftracer:::literal_args(f, call, environment(), "*", NULL),
                   list())
  expect_identical(
    dftracer:::literal_args(f, quote(f(-2)), environment(), "*", NULL),
    list(x = -2))
})

test_that("literal_args runs no [[ method on a classed call", {
  f <- function(x) x
  assign("[[.dft_review_call", function(...) stop("[[ ran"),
         envir = globalenv())
  on.exit(rm("[[.dft_review_call", envir = globalenv()), add = TRUE)
  x <- structure(quote(-1L), class = "dft_review_call")
  expect_identical(dftracer:::literal_args(f, as.call(list(f, x)),
                                           environment(), "*", NULL), list())
})

test_that("literal_args tags no negative number under a local minus", {
  f <- function(x) x
  e <- new.env(parent = globalenv())
  assign("-", 10L, envir = e)
  expect_identical(dftracer:::literal_args(f, quote(f(-1L)), e, "*", NULL),
                   list(x = -1L))
  `-` <- function(x) x + 10L
  expect_identical(
    dftracer:::literal_args(f, quote(f(-1L)), environment(), "*", NULL),
    list())
})

test_that("literal_args signals no error for a primitive", {
  seen <- 0L
  out <- withCallingHandlers(
    dftracer:::literal_args(`[`, quote(sub(x, 1)), environment(), "*", NULL),
    error = function(e) seen <<- seen + 1L)
  expect_identical(out, list())
  expect_identical(seen, 0L)
})

test_that("literal_args adds no partial-match warning", {
  f <- function(alpha) alpha
  old <- options(warnPartialMatchArgs = TRUE)
  on.exit(options(old), add = TRUE)
  expect_no_warning(out <- dftracer:::literal_args(f, quote(f(al = 1)),
                                                   environment(), "*", NULL))
  expect_identical(out, list(alpha = 1))
})

test_that("literal_args skips a variable passed on through dots", {
  w <- function(n) n
  x <- 1L
  g <- function(...) {
    dftracer:::literal_args(w, quote(w(...)), environment(), "n", NULL)
  }
  h <- function(x) g(n = x)
  expect_identical(h(99L), list())
  expect_identical(g(n = 3L), list(n = 3L))
})
