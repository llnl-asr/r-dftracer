# SPDX-License-Identifier: MIT

#' Start and stop tracing
#'
#' `dft_start()` starts DFTracer in this R process. `dft_stop()` closes every
#' open region and finishes the trace. It also runs at R exit, so a script needs
#' no `dft_stop()`. `dft_profile()` starts tracing, runs `.code` and stops,
#' such as `system.time()`.
#'
#' DFTracer starts once per process, so `dft_start()` after `dft_stop()` is an
#' error. `dft_start()` sets `DFTRACER_ENABLE=1` when it is unset. When it is
#' set to any other value than `"1"`, tracing stays off and `dft_start()`
#' returns `FALSE`.
#'
#' @param .log_file Trace file prefix. Defaults to the `dftracer.log_file`
#'   option, then to `DFTRACER_LOG_FILE` and the DFTracer default.
#' @param .data_dirs Folders whose I/O is traced, as a character vector.
#'   Defaults to the `dftracer.data_dirs` option, then to `DFTRACER_DATA_DIR`.
#' @param .process_id Process id to record, or `NULL` for the real one.
#' @param .bind `TRUE` turns on the I/O interceptors in this process.
#' @param .code Code to run while tracing.
#' @return `dft_start()` returns `TRUE` when it started tracing, invisibly.
#'   `dft_enabled()` and `dft_available()` return `TRUE` or `FALSE`.
#'   `dft_profile()` returns the value of `.code`.
#' @examples
#' dft_available()
#' dft_enabled()
#' @export
dft_start <- function(.log_file = NULL, .data_dirs = NULL, .process_id = NULL,
                      .bind = TRUE) {
  if (!dft_available()) return(invisible(FALSE))
  if (dft_enabled()) return(invisible(FALSE))
  if (.dft$stopped) {
    dft_abort("DFTracer cannot start again after dft_stop() in one process")
  }
  enable <- Sys.getenv("DFTRACER_ENABLE")
  if (!nzchar(enable)) {
    Sys.setenv(DFTRACER_ENABLE = "1")
  } else if (enable != "1") {
    return(invisible(FALSE))
  }
  log_file <- .log_file %||% getOption("dftracer.log_file")
  data_dirs <- .data_dirs %||% getOption("dftracer.data_dirs")
  if (!is.null(log_file)) check_string(log_file, ".log_file")
  if (!is.null(data_dirs)) {
    if (!is.character(data_dirs) || length(data_dirs) == 0L ||
        anyNA(data_dirs)) {
      dft_abort("`.data_dirs` must be a character vector of folders")
    }
    data_dirs <- paste(data_dirs, collapse = ":")
  }
  if (!is.null(.process_id) &&
      (!is.numeric(.process_id) || length(.process_id) != 1L ||
       is.na(.process_id) || .process_id != trunc(.process_id) ||
       abs(.process_id) > .Machine$integer.max)) {
    dft_abort("`.process_id` must be one integer")
  }
  .Call(dft_c_start, opt_chr(log_file), opt_chr(data_dirs),
        if (is.null(.process_id)) NULL else as.integer(.process_id),
        isTRUE(.bind))
  mark_started(finalize = TRUE)
  invisible(TRUE)
}

opt_chr <- function(x) if (is.null(x)) NULL else utf8(x)

#' @rdname dft_start
#' @export
dft_stop <- function() {
  if (!dft_enabled()) return(invisible(NULL))
  .Call(dft_c_along_close_all)
  .Call(dft_c_stop, .dft$finalize)
  .dft$started <- FALSE
  .dft$stopped <- TRUE
  invisible(NULL)
}

#' @rdname dft_start
#' @export
dft_enabled <- function() {
  isTRUE(.dft$started) && !isTRUE(.dft$stopped)
}

#' @rdname dft_start
#' @export
dft_available <- function() .Call(dft_c_available)

#' @rdname dft_start
#' @export
dft_profile <- function(.code, .log_file = NULL, .data_dirs = NULL) {
  if (dft_enabled()) dft_abort("tracing is already on")
  dft_start(.log_file = .log_file, .data_dirs = .data_dirs)
  on.exit(dft_stop(), add = TRUE)
  .code
}
