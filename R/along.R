# SPDX-License-Identifier: MIT

#' Trace each pass of a for loop
#'
#' `dft_along(.x)` returns `seq_along(.x)`. Used as the vector of a `for` loop,
#' it writes one event per pass, named `.name`, with a step tag (1, 2, ...).
#' Each element read closes the event of the last pass and opens the next.
#'
#' The last pass closes when `.local_envir` exits, when the top-level call
#' ends without an error, when an enclosing `dft_along()` loop moves to its
#' next pass, at [dft_stop()] or at R exit. So in a function with two loops
#' one after the other, the last pass of the first loop also holds the second
#' loop. After `break` its event runs until one of these. When R reads the
#' whole vector at once, such as `sum()`, no event opens. Functions that read
#' it one element at a time, such as `as.raw()` or `rev()`, open events.
#' A vector made in one top-level statement and looped in a later one
#' writes no events, since its pass closes at the end of the first statement.
#' Give each loop its own `dft_along()` call: a second loop over the same
#' vector that starts at the element where the first one stopped writes no
#' new event.
#'
#' @param .x A vector.
#' @param .name Event name.
#' @param ... Named tags for every pass.
#' @param .cat Event category.
#' @param .type A [dft_event_type()].
#' @param .step Name of the step tag.
#' @param .local_envir The frame whose exit closes the last pass.
#' @return An integer vector `1, ..., length(.x)`.
#' @examples
#' for (i in dft_along(letters[1:3], "pass")) {
#'   i
#' }
#' @export
dft_along <- function(.x, .name, ..., .cat = default_cat(), .type = NULL,
                      .step = "step", .local_envir = parent.frame()) {
  check_string(.name, ".name")
  check_string(.step, ".step")
  n <- length(.x)
  if (n > .Machine$integer.max) {
    dft_abort("`.x` is longer than .Machine$integer.max")
  }
  if (!dft_enabled() || n == 0L) return(seq_len(n))
  check_envir(.local_envir)
  t <- resolve_type(.cat, .type)
  x <- .Call(dft_c_along, as.double(n), utf8(.name), t$cat, t$layer, t$kind,
             t$aggregatable, norm_tags(list(...)), utf8(.step))
  defer(.Call(dft_c_along_close, x), .local_envir)
  x
}
