# SPDX-License-Identifier: MIT

#' Trace a block of code
#'
#' `dft_region()` writes one event around `.code` and returns its value. The
#' event also closes on error and interrupt. `dft_local()` opens an event that
#' closes when `.local_envir` exits, such as `withr::local_*()`. `dft_tag()`
#' adds tags to the innermost open event.
#'
#' Tags go in `...` as named arguments. Integer, logical, double, character
#' and factor scalars are written as they are. Longer vectors become list
#' tags, and a named list of vectors becomes a nested list tag. `NULL` and
#' `NA` tags are skipped.
#'
#' @param .name Event name.
#' @param .code Code to run inside the event.
#' @param ... Named tags.
#' @param .cat Event category.
#' @param .type A [dft_event_type()]. It sets the category, so `.cat` is
#'   ignored.
#' @param .local_envir The frame whose exit closes the event.
#' @return `dft_region()` returns the value of `.code`. The others return
#'   `NULL`, invisibly.
#' @examples
#' x <- dft_region("sum", sum(1:10), n = 10L)
#' f <- function() {
#'   dft_local("work")
#'   dft_tag(step = 1L)
#'   1
#' }
#' f()
#' @export
dft_region <- function(.name, .code, ..., .cat = default_cat(), .type = NULL) {
  if (!dft_enabled()) return(.code)
  h <- open_region(.name, list(...), .cat, .type)
  on.exit(.Call(dft_c_region_close, h), add = TRUE)
  .code
}

#' @rdname dft_region
#' @export
dft_local <- function(.name, ..., .cat = default_cat(), .type = NULL,
                      .local_envir = parent.frame()) {
  if (!dft_enabled()) return(invisible(NULL))
  check_envir(.local_envir)
  h <- open_region(.name, list(...), .cat, .type)
  defer(.Call(dft_c_region_close, h), .local_envir)
  invisible(NULL)
}

#' @rdname dft_region
#' @export
dft_tag <- function(...) {
  if (!dft_enabled()) return(invisible(NULL))
  if (!.Call(dft_c_region_tag, norm_tags(list(...))) && !isTRUE(.dft$warned_tag)) {
    .dft$warned_tag <- TRUE
    dft_warn("dft_tag() has no open region; the tags are dropped")
  }
  invisible(NULL)
}

open_region <- function(name, tags, cat, type, kind = "data") {
  check_string(name, ".name")
  t <- resolve_type(cat, type, kind)
  .Call(dft_c_region_open, utf8(name), t$cat, t$layer, t$kind,
        t$aggregatable, norm_tags(tags))
}

resolve_type <- function(cat, type, kind = "data") {
  if (is.null(type)) type <- dft_event_type(cat, .kind = kind)
  if (!inherits(type, "dft_event_type")) {
    dft_abort("`.type` must come from dft_event_type()", call = NULL)
  }
  list(cat = utf8(type$cat), layer = type$layer,
       kind = if (type$kind == "metadata") 1L else 0L,
       aggregatable = type$aggregatable)
}

# Runs `expr` when `envir` exits, also at top level where on.exit cannot.
# Only a running function frame or the global env has an exit to hook.
# Frames of check_envir() and of the verb that called it end before the
# region does, so they do not count.
check_envir <- function(envir) {
  force(envir)
  frames <- sys.frames()
  callers <- frames[seq_len(max(0L, length(frames) - 2L))]
  live <- is.environment(envir) &&
    (identical(envir, globalenv()) ||
       any(vapply(callers, identical, NA, envir)))
  if (!live) {
    dft_abort("`.local_envir` must be a running function frame or globalenv()",
              sys.call(-1))
  }
}

defer <- function(expr, envir) {
  thunk <- eval(call("function", NULL, substitute(expr)), parent.frame())
  if (identical(envir, globalenv())) {
    addTaskCallback(function(...) {
      thunk()
      FALSE
    })
  } else {
    do.call(on.exit, list(as.call(list(thunk)), add = TRUE, after = FALSE),
            envir = envir)
  }
  invisible(NULL)
}
