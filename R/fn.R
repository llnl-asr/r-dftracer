# SPDX-License-Identifier: MIT

#' Trace each call of a function
#'
#' `dft_fn(.f)` returns a function with the same arguments as `.f` that writes
#' one event per call. It is the R form of Python's `@dft_fn(cat).log`
#' decorator. Called without `.f`, it returns a wrapper with these settings
#' filled in, to trace many functions with one category.
#'
#' The wrapper runs the caller's own call with `.f` in place of the wrapper,
#' so lazy arguments, `missing()`, `substitute()` and `parent.frame()` behave
#' as with `.f`. In that call the function is the object `.f`, not its name.
#' When the caller runs an argument before the call, as `lapply()` and
#' `Map()` do with the first one, it runs again inside `.f`: `X[[i]]` is read
#' twice. A wrapped S3 method runs outside the dispatch: it cannot see
#' `.Generic` or `.Class`, it does not see changes that the generic made to
#' its arguments before `UseMethod()`, and `NextMethod()` fails. A
#' `return()` in an argument, such as `f(return(1))`, exits only the wrapper.
#'
#' The wrapper checks [dft_enabled()] on each call, so a function wrapped
#' before tracing starts is traced once tracing is on.
#'
#' Argument tags: an argument becomes a tag when its name matches
#' `.include_args` and does not match `.exclude_args` (names or globs such as
#' `"*"` and `"n_*"`), and only when its value is a scalar that needs no code
#' to run: a literal such as `n = 3`, or a variable that already holds one,
#' such as `sample` in `for (sample in ids) f(sample)`. A variable that is
#' a lazy argument of the caller is skipped until it has run (on R before
#' 4.6, always), so no code runs early.
#'
#' @param .f A function.
#' @param ... Named tags for every call.
#' @param .name Event name. Defaults to the expression passed as `.f`.
#' @param .cat Event category.
#' @param .type A [dft_event_type()].
#' @param .include_args,.exclude_args Argument names or globs to tag.
#' @param .step A tag name. Each call adds that tag with a call counter
#'   starting at 1, such as for `lapply()`. The counter is per process, so
#'   forked workers such as `parallel::mclapply()` each count from where the
#'   parent stood.
#' @param .enabled `FALSE` returns `.f` itself.
#' @return A function of class `dft_traced`, or a `dft_fn` wrapper when `.f`
#'   is missing.
#' @examples
#' read_rds <- dft_fn(readRDS, .cat = "IO")
#' io <- dft_fn(.cat = "IO")
#' save_rds <- io(saveRDS)
#' sq <- dft_fn(function(x) x^2, .step = "step")
#' lapply(1:3, sq)
#' @export
dft_fn <- function(.f, ..., .name = NULL, .cat = default_cat(), .type = NULL,
                   .include_args = NULL, .exclude_args = NULL, .step = NULL,
                   .enabled = TRUE) {
  settings <- list(tags = list(...), cat = .cat, type = .type,
                   include_args = .include_args, exclude_args = .exclude_args,
                   step = .step, enabled = .enabled)
  check_step(.step)
  if (missing(.f)) return(make_fn_factory(settings, .name))
  check_fn(.f)
  wrap_fn(.f, .name %||% fn_label(substitute(.f)), settings)
}

make_fn_factory <- function(settings, name) {
  factory <- function(.f, ..., .name = NULL, .cat = NULL, .type = NULL,
                      .include_args = NULL, .exclude_args = NULL,
                      .step = NULL, .enabled = NULL) {
    s <- settings
    tags <- list(...)
    norm_tags(tags)
    s$tags <- utils::modifyList(s$tags, tags)
    s$cat <- .cat %||% s$cat
    s$type <- .type %||% s$type
    s$include_args <- .include_args %||% s$include_args
    s$exclude_args <- .exclude_args %||% s$exclude_args
    check_step(.step)
    s$step <- .step %||% s$step
    s$enabled <- .enabled %||% s$enabled
    check_fn(.f)
    wrap_fn(.f, .name %||% name %||% fn_label(substitute(.f)), s)
  }
  structure(factory, class = c("dft_fn", "function"), settings = settings)
}

fn_label <- function(expr) {
  if (is.name(expr)) return(as.character(expr))
  if (is.call(expr) && as.character(expr[[1L]])[[1L]] %in%
      c("::", ":::", "$", "@")) {
    return(paste(deparse(expr), collapse = ""))
  }
  "<anonymous>"
}

wrap_fn <- function(f, name, settings) {
  if (inherits(f, "dft_traced")) f <- attr(f, "dft_original")
  if (!isTRUE(settings$enabled)) return(f)
  check_string(name, ".name")
  state <- new.env(parent = emptyenv())
  state$orig <- f
  state$def <- args(f) %||% f
  state$name <- utf8(name)
  state$t <- resolve_type(settings$cat, settings$type)
  state$tags <- norm_tags(settings$tags)
  state$include_args <- settings$include_args
  state$exclude_args <- settings$exclude_args
  state$step <- if (!is.null(settings$step)) utf8(settings$step)
  state$calls <- 0L
  # The body holds the objects themselves, not symbols, so an argument of
  # `f` with any name cannot shadow them.
  wrapper <- function() NULL
  body(wrapper) <- as.call(list(traced_call, state, as.call(list(sys.call)),
                                as.call(list(parent.frame))))
  fmls <- formals(state$def)
  if (is.null(fmls) && is.primitive(f)) fmls <- alist(... = )
  formals(wrapper) <- fmls
  # The body needs no names from it; code that reads environment(f), such
  # as get(name, environment(f)), still finds what it expects.
  environment(wrapper) <- environment(f) %||% baseenv()
  structure(wrapper, class = c("dft_traced", "function"),
            dft_original = f, dft_name = name, dft_settings = settings)
}

# Runs the caller's call again with `f` as its head, so substitute(),
# missing() and parent.frame() in `f` see the caller's code.
traced_call <- function(state, call, caller) {
  fwd <- call
  fwd[[1L]] <- state$orig
  # A traced function that the wrapper itself calls, such as glob2rx(),
  # runs plain while the wrapper builds its tags.
  if (!dft_enabled() || .dft$busy) return(eval(fwd, caller))
  .dft$busy <- TRUE
  on.exit(.dft$busy <- FALSE)
  tags <- state$tags
  if (!is.null(state$include_args)) {
    args <- literal_args(state$def, call, caller, state$include_args,
                         state$exclude_args)
    tags[names(args)] <- norm_tags(args)
  }
  if (!is.null(state$step)) {
    state$calls <- state$calls + 1L
    tags[[state$step]] <- state$calls
  }
  .dft$busy <- FALSE
  t <- state$t
  h <- .Call(dft_c_region_open, state$name, t$cat, t$layer, t$kind,
             t$aggregatable, tags)
  on.exit(.Call(dft_c_region_close, h), add = TRUE)
  eval(fwd, caller)
}

literal_args <- function(def, call, caller, include, exclude) {
  # The wrapper call already gave any partial-match warning.
  matched <- tryCatch(suppressWarnings(
    match.call(def, call, expand.dots = TRUE, envir = caller)),
    error = function(e) NULL)
  if (is.null(matched) || length(matched) < 2L) return(list())
  args <- as.list(matched)[-1L]
  keys <- names(args)
  if (is.null(keys)) return(list())
  keep <- nzchar(keys) & name_filter(keys, include, exclude)
  out <- list()
  for (k in keys[keep]) {
    # An empty argument, such as x[, 1], is the missing symbol.
    if (identical(args[[k]], quote(expr = ))) next
    v <- args[[k]]
    # A negative number is a call to unary minus on a literal.
    # A built call can hold any object there, so check it before negating.
    # The caller can define its own `-`, so only base minus counts.
    if (!is.object(v) && is.call(v) && identical(v[[1L]], as.name("-")) &&
        length(v) == 2L &&
        identical(plain_value(v[[1L]], caller, fun = TRUE), .Primitive("-"))) {
      x <- .Call(dft_c_plain, v[[2L]])
      if (!is.object(x) && is.numeric(x) && length(x) == 1L) v <- -x
    }
    v <- if (is.name(v)) plain_value(v, caller) else .Call(dft_c_plain, v)
    # A classed value could run an S3 method, such as is.na(), below.
    if (is.object(v)) next
    if ((is.logical(v) || is.numeric(v) || is.character(v)) &&
        length(v) == 1L && !is.na(v)) {
      out[[k]] <- v
    }
  }
  out
}

# The value of a variable, or NULL when reading it could run code. With
# `fun`, it skips values that are not functions, as R does for a call head.
plain_value <- function(sym, env, fun = FALSE) {
  name <- as.character(sym)
  while (!identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      v <- .Call(dft_c_peek, sym, env)
      if (!fun || is.null(v) || is.function(v)) return(v)
    }
    env <- parent.env(env)
  }
  NULL
}

#' @export
print.dft_traced <- function(x, ...) {
  s <- attr(x, "dft_settings")
  cat(sprintf("<dft_traced> name=%s cat=%s\n", attr(x, "dft_name"), s$cat))
  print(attr(x, "dft_original"), ...)
  invisible(x)
}

#' @export
print.dft_fn <- function(x, ...) {
  s <- attr(x, "settings")
  cat(sprintf("<dft_fn> cat=%s step=%s include_args=%s\n", s$cat,
              s$step %||% "none",
              paste(s$include_args %||% "none", collapse = ",")))
  invisible(x)
}
