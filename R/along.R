# SPDX-License-Identifier: MIT

#' Trace each iteration of a for loop
#'
#' `dft_along(.x)` returns `seq_along(.x)`. When used as the vector in a
#' `for` loop, it records one event per iteration, named `.name`, with a
#' step tag (1, 2, ...). Reading each element closes the previous event
#' and opens the next one.
#'
#' The last iteration closes when `.local_envir` exits, when the top-level
#' call ends without an error, when an enclosing `dft_along()` loop starts
#' its next iteration, at [dft_finalize()] or at R exit. In a function with
#' two consecutive loops, the last event of the first loop also covers the
#' second loop. After `break`, the event stays open until one of these
#' conditions is met. Reading the entire vector at once, as in `sum()`,
#' opens no events. Functions that read one element at a time, such as
#' `as.raw()` or `rev()`, open events.
#' Creating the vector in one top-level statement and using it in a loop
#' in a later statement records no events, since its iteration closes at
#' the end of the first statement.
#' Use a separate `dft_along()` call for each loop: a second loop over the
#' same vector records no new event if it starts at the element where
#' the first loop stopped.
#'
#' @param .x A vector.
#' @param .name Event name.
#' @param ... Named tags for each iteration.
#' @param .cat Event category.
#' @param .type A [dft_event_type()].
#' @param .step Name of the step tag.
#' @param .local_envir The frame whose exit closes the last iteration.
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
  n <- as.double(length(.x))
  if (n > .Machine$integer.max) {
    dft_abort("`.x` is longer than .Machine$integer.max")
  }
  if (!dft_enabled() || n == 0L) return(seq_len(n))
  check_envir(.local_envir)
  t <- resolve_type(.cat, .type)
  tags <- list(...)
  if (!dft_enabled()) return(seq_len(n))
  tags <- norm_tags(tags)
  name <- utf8(.name)
  step <- utf8(.step)
  # A tag expression or an as.character() method may have called
  # dft_finalize().
  if (!dft_enabled()) return(seq_len(n))
  x <- .Call(dft_c_along, n, name, t$cat, t$layer, t$kind,
             t$aggregatable, tags, step)
  defer(.Call(dft_c_along_close, x), .local_envir)
  x
}
