# SPDX-License-Identifier: MIT

#' @useDynLib dftracer, .registration = TRUE
NULL

.dft <- new.env(parent = emptyenv())
.dft$started <- FALSE
.dft$stopped <- FALSE
.dft$joinable <- FALSE
.dft$busy <- FALSE
.dft$finalize <- FALSE
.dft$traced <- list()

`%||%` <- function(x, y) if (is.null(x)) y else x

dft_abort <- function(message, call = sys.call(-1)) {
  stop(errorCondition(message, class = "dft_error", call = call))
}

dft_warn <- function(message, call = sys.call(-1)) {
  warning(warningCondition(message, class = "dft_warning", call = call))
}

is_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

check_string <- function(x, arg) {
  if (!is_string(x)) {
    dft_abort(sprintf("`%s` must be one non-empty string", arg), sys.call(-1))
  }
}

# Names that match an include glob and no exclude glob.
name_filter <- function(x, include, exclude) {
  keep <- glob_match(x, include)
  if (any(keep)) keep & !glob_match(x, exclude) else keep
}

check_fn <- function(f) {
  if (!is.function(f)) dft_abort("`.f` must be a function", sys.call(-1))
}

mark_started <- function(finalize) {
  .dft$finalize <- finalize
  .dft$started <- TRUE
  dft_mark_used("R_APP")
}

glob_match <- function(x, patterns) {
  if (is.null(patterns) || length(x) == 0L) return(logical(length(x)))
  rx <- utils::glob2rx(patterns)
  Reduce(`|`, lapply(rx, grepl, x = x), logical(length(x)))
}

default_cat <- function() getOption("dftracer.cat", "R_APP")

check_step <- function(step) {
  if (!is.null(step) && !is_string(step)) {
    dft_abort("`.step` must be one non-empty string", sys.call(-1))
  }
}
