# SPDX-License-Identifier: MIT

#' Write metadata
#'
#' `dft_record()` immediately writes a metadata record named `.name`, using
#' the tags in `...` as its fields. `dft_info()` adds run-level fields to
#' the trace's end event. The latest value for each key is kept.
#' Whole numbers within the int range are written as ints, and `Inf` or
#' `-Inf` as strings. A DFTracer without `set_app_metadata_double` receives
#' other doubles as strings with 15 digits.
#' `dft_mark_used()` records an integration name in the end event's
#' `used` field.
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
  if (!dft_enabled()) return(invisible(NULL))
  keys <- names(fields)
  if (length(fields) &&
      (is.null(keys) || anyNA(keys) || any(!nzchar(keys)))) {
    dft_abort("every field must be named")
  }
  keys <- utf8(keys)
  for (i in seq_along(fields)) {
    v <- fields[[i]]
    if (is.null(v)) next
    reject_s4(v, keys[[i]])
    v <- time_chr(int64_chr(v, keys[[i]]))
    if (is.factor(v)) v <- factor_chr(v, keys[[i]])
    # Only plain atomic values reach is.na(), so no class method decides it.
    if (is.atomic(v)) {
      v <- unclass(v)
      if (length(v) == 1L && is.na(v)) {
        fields[i] <- list(NULL)
        next
      }
    }
    if (!(is.logical(v) || is.numeric(v) || is.character(v)) ||
        length(v) != 1L) {
      dft_abort(sprintf("field `%s` must be a number or string scalar",
                        keys[[i]]))
    }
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
    fields[i] <- list(v[[1L]])
  }
  # A field expression or an as.character() method may have called
  # dft_finalize().
  if (!dft_enabled()) return(invisible(NULL))
  for (i in seq_along(fields)) {
    v <- fields[[i]]
    if (!is.null(v)) .Call(dft_c_app_metadata, keys[[i]], v)
  }
  invisible(NULL)
}

#' @rdname dft_record
#' @export
dft_mark_used <- function(.name) {
  check_string(.name, ".name")
  name <- utf8(.name)
  if (!dft_enabled()) return(invisible(NULL))
  .Call(dft_c_mark_used, name)
  invisible(NULL)
}

#' Define an event type
#'
#' An event type specifies the event's category and layer, and whether
#' DFTracer can fold events in that layer when aggregation is enabled.
#' Pass it as `.type` to [dft_region()], [dft_local()], [dft_fn()] or
#' [dft_along()].
#'
#' @param .cat Category.
#' @param .layer `NULL` for the R layer, or an integer from 0 to 127 for an
#'   external layer (`128 + .layer`).
#' @param .kind `"data"` for timed events, `"metadata"` for records.
#' @param .aggregatable `FALSE` prevents DFTracer from folding events in
#'   this layer.
#' @return An object of class `dft_event_type`.
#' @examples
#' ckpt <- dft_event_type("checkpoint", .aggregatable = FALSE)
#' ckpt
#' @export
dft_event_type <- function(.cat, .layer = NULL, .kind = c("data", "metadata"),
                           .aggregatable = TRUE) {
  if (!is.character(.kind) || length(.kind) < 1L ||
      !is_string(.kind[[1L]]) || !.kind[[1L]] %in% c("data", "metadata")) {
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
