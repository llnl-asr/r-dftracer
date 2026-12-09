# SPDX-License-Identifier: MIT

#' Write metadata
#'
#' `dft_record()` writes one metadata record now, named `.name`, with the tags
#' in `...` as its fields. `dft_info()` adds run-level fields to the trace's
#' end event; the last value for a key wins. A whole number that fits an
#' int is written as an int and `Inf` or `-Inf` as a string. A DFTracer without
#' `set_app_metadata_double` gets other doubles as strings with 15 digits.
#' `dft_mark_used()` names an integration in the end event's `used` field.
#'
#' @param .name Record or integration name.
#' @param ... Named fields.
#' @param .cat Record category.
#' @return `NULL`, invisibly.
#' @examples
#' dft_record("dataset", rows = 10L, path = "a.csv")
#' dft_info(run_id = "abc", nodes = 4L)
#' @export
dft_record <- function(.name, ..., .cat = default_cat()) {
  if (!dft_enabled()) return(invisible(NULL))
  h <- open_region(.name, list(...), .cat, NULL, kind = "metadata")
  .Call(dft_c_region_close, h)
  invisible(NULL)
}

#' @rdname dft_record
#' @export
dft_info <- function(...) {
  if (!dft_enabled()) return(invisible(NULL))
  fields <- list(...)
  keys <- names(fields)
  if (length(fields) && (is.null(keys) || any(!nzchar(keys)))) {
    dft_abort("every field must be named")
  }
  for (i in seq_along(fields)) {
    v <- fields[[i]]
    if (is.null(v) || (length(v) == 1L && is.na(v))) next
    if (!(is.logical(v) || is.numeric(v) || is.character(v) ||
          is.factor(v)) || length(v) != 1L) {
      dft_abort(sprintf("field `%s` must be a number or string scalar",
                        keys[[i]]))
    }
    if (is.factor(v)) v <- as.character(v)
    if (is.logical(v)) v <- as.integer(v)
    if (is.double(v)) {
      v <- if (is_whole(v) && abs(v) <= .Machine$integer.max) {
        as.integer(v)
      } else if (!is.finite(v)) {
        format(v)
      } else {
        v
      }
    }
    if (is.character(v)) v <- utf8(v)
    .Call(dft_c_app_metadata, utf8(keys[[i]]), v)
  }
  invisible(NULL)
}

#' @rdname dft_record
#' @export
dft_mark_used <- function(.name) {
  check_string(.name, ".name")
  if (!dft_enabled()) return(invisible(NULL))
  .Call(dft_c_mark_used, utf8(.name))
  invisible(NULL)
}

#' Define an event type
#'
#' An event type names the category and the layer of an event, and whether
#' DFTracer may fold events of its layer when aggregation is on. Pass it as
#' `.type` to [dft_region()], [dft_local()], [dft_fn()] or [dft_along()].
#'
#' @param .cat Category.
#' @param .layer `NULL` for the R layer, or an integer from 0 to 127 for an
#'   external layer (`128 + .layer`).
#' @param .kind `"data"` for timed events, `"metadata"` for records.
#' @param .aggregatable `FALSE` means DFTracer never folds events of this
#'   layer.
#' @return An object of class `dft_event_type`.
#' @examples
#' ckpt <- dft_event_type("checkpoint", .aggregatable = FALSE)
#' ckpt
#' @export
dft_event_type <- function(.cat, .layer = NULL, .kind = c("data", "metadata"),
                           .aggregatable = TRUE) {
  if (!is_string(.kind[[1L]]) || !.kind[[1L]] %in% c("data", "metadata")) {
    dft_abort("`.kind` must be \"data\" or \"metadata\"")
  }
  .kind <- .kind[[1L]]
  check_string(.cat, ".cat")
  layer <- if (is.null(.layer)) {
    .Call(dft_c_r_layer)
  } else {
    if (!is.numeric(.layer) || length(.layer) != 1L || is.na(.layer) ||
        .layer < 0 || .layer > 127 || .layer != trunc(.layer)) {
      dft_abort("`.layer` must be an integer from 0 to 127")
    }
    128L + as.integer(.layer)
  }
  structure(list(cat = .cat, layer = layer, kind = .kind,
                 aggregatable = isTRUE(.aggregatable)),
            class = "dft_event_type")
}

#' @export
print.dft_event_type <- function(x, ...) {
  cat(sprintf("<dft_event_type> cat=%s layer=%d kind=%s aggregatable=%s\n",
              x$cat, x$layer, x$kind, x$aggregatable))
  invisible(x)
}
