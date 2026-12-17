# SPDX-License-Identifier: MIT

#' Initialize and finalize tracing
#'
#' `dft_initialize()` starts DFTracer in the current R process.
#' `dft_finalize()` closes all open regions and finishes the trace. If the
#' DFTracer preload library started tracing, that library finishes the
#' trace at process exit instead. `dft_finalize()` also runs at R exit, so
#' scripts do not need to call `dft_finalize()`. Like `system.time()`,
#' `dft_profile()` wraps `.code`: it initializes tracing, runs the code
#' and finalizes. The names follow DFTracer's C and Python APIs, which
#' also use initialize and finalize.
#'
#' If another library in the same process, such as moirai, has already
#' started DFTracer, `dft_initialize()` joins the existing trace and keeps
#' the original settings. It warns if it receives options in that case.
#' `dft_enabled()` also joins the trace without calling `dft_initialize()`,
#' so R regions are recorded in that trace.
#' `dft_finalize()` then ends only R's participation. Tracing continues
#' until the last library finalizes. This requires a DFTracer with
#' `DFTRACER_HAS_SHARED_INIT`. With older versions, the first finalize
#' ends tracing for all libraries. `dft_profile()` raises an error if R
#' is already tracing, including after joining another library's trace.
#'
#' DFTracer starts only once per process. Calling `dft_initialize()` after
#' `dft_finalize()` raises an error. `dft_initialize()` sets
#' `DFTRACER_ENABLE=1` if it is unset. If it is set to anything other than
#' `"1"`, tracing remains off and `dft_initialize()` returns `FALSE`.
#'
#' With `DFTRACER_INIT=FUNCTION`, tracing starts when the package loads,
#' with the settings in the DFTracer environment variables, such as
#' `DFTRACER_LOG_FILE` and `DFTRACER_DATA_DIR`. A later `dft_initialize()`
#' then returns `FALSE` and warns if it receives options, because it cannot
#' apply them.
#'
#' Each R process writes its own trace. A worker process, such as one
#' started by the future or parallel packages, traces only if it loads
#' dftracer and starts tracing, through `DFTRACER_INIT=FUNCTION` in its
#' environment or its own `dft_initialize()` call.
#'
#' @param .log_file Trace file prefix. Defaults to the `dftracer.log_file`
#'   option, then `DFTRACER_LOG_FILE`, then the DFTracer default.
#' @param .data_dirs Directories whose I/O is traced, as a character vector.
#'   Defaults to the `dftracer.data_dirs` option, then `DFTRACER_DATA_DIR`.
#' @param .process_id Process id to record, or `NULL` for the actual id.
#' @param .bind `TRUE` enables I/O interceptors in the current process.
#' @param .code Code to evaluate while tracing.
#' @return `dft_initialize()` invisibly returns `TRUE` if it starts or
#'   joins tracing, and `FALSE` if DFTracer is not linked, R is
#'   already tracing, tracing is disabled or DFTracer has permanently
#'   stopped: another library performed the last finalize, or R did so
#'   before the package was unloaded and reloaded.
#'   `dft_enabled()` and `dft_available()` return `TRUE` or `FALSE`.
#'   `dft_profile()` returns the value of `.code`.
#' @examples
#' dft_available()
#' dft_enabled()
#' @export
dft_initialize <- function(.log_file = NULL, .data_dirs = NULL,
                           .process_id = NULL, .bind = TRUE) {
  if (!dft_available()) return(invisible(FALSE))
  # missing() reads no argument, so an ignored argument never runs.
  given <- c(.log_file = !missing(.log_file), .data_dirs = !missing(.data_dirs),
             .process_id = !missing(.process_id), .bind = !missing(.bind))
  if (isTRUE(.dft$started)) return(already_tracing(given, parent.frame()))
  # An argument may finalize or reload the package, so check again after it.
  force(.log_file)
  force(.data_dirs)
  force(.process_id)
  force(.bind)
  if (isTRUE(.dft$started)) return(already_tracing(given, parent.frame()))
  if (.dft$stopped) {
    dft_abort(paste("DFTracer cannot initialize again after dft_finalize()",
                    "in one process"))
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
  pid <- if (is.null(.process_id)) NULL else as.integer(.process_id)
  log_file <- opt_chr(log_file)
  data_dirs <- opt_chr(data_dirs)
  bind <- isTRUE(.bind)
  # An as.character() method may have finalized or reloaded the package.
  if (isTRUE(.dft$started)) return(already_tracing(given, parent.frame()))
  if (.dft$stopped) {
    dft_abort(paste("DFTracer cannot initialize again after dft_finalize()",
                    "in one process"))
  }
  joins <- .Call(dft_c_active)
  # No interrupt between the reference and the R state that releases it.
  suspendInterrupts({
    ok <- .Call(dft_c_initialize, log_file, data_dirs, pid, bind)
    if (ok) mark_started(finalize = TRUE)
  })
  if (ok && joins) {
    ignored(given, paste("another library already started DFTracer and R",
                         "joins its trace"), parent.frame())
  }
  invisible(ok)
}

opt_chr <- function(x) if (is.null(x)) NULL else utf8(x)

# Options given to a dft_initialize() that cannot apply them must not be lost
# in silence, such as after DFTRACER_INIT=FUNCTION started tracing at load.
# `caller` is the frame that called dft_initialize(), so dft_profile() can
# tell its own call from one inside an option expression.
ignored <- function(given, why, caller) {
  if (!any(given)) return()
  msg <- sprintf("%s, so %s %s ignored", why,
                 paste0("`", names(given)[given], "`", collapse = ", "),
                 if (sum(given) == 1L) "is" else "are")
  w <- warningCondition(msg, class = c("dft_ignored", "dft_warning"),
                        call = NULL)
  w$caller <- caller
  warning(w)
}

already_tracing <- function(given, caller) {
  ignored(given, paste("tracing is already on; set the DFTracer variables,",
                       "such as DFTRACER_DATA_DIR, before the package loads"),
          caller)
  invisible(FALSE)
}

#' @rdname dft_initialize
#' @export
dft_finalize <- function() {
  if (!isTRUE(.dft$started)) return(invisible(NULL))
  suspendInterrupts({
    .Call(dft_c_along_close_all)
    .Call(dft_c_finalize, .dft$finalize)
    .dft$started <- FALSE
    .dft$stopped <- TRUE
  })
  invisible(NULL)
}

#' @rdname dft_initialize
#' @export
dft_enabled <- function() {
  if (isTRUE(.dft$started)) return(TRUE)
  !isTRUE(.dft$stopped) && isTRUE(.dft$joinable) && dft_join()
}

dft_join <- function() {
  suspendInterrupts({
    ok <- .Call(dft_c_join)
    if (ok) mark_started(finalize = TRUE)
  })
  ok
}

#' @rdname dft_initialize
#' @export
dft_available <- function() .Call(dft_c_available)

#' @rdname dft_initialize
#' @export
dft_profile <- function(.code, .log_file = NULL, .data_dirs = NULL) {
  if (isTRUE(.dft$started)) dft_abort("tracing is already on")
  # Pass on only the options the caller gave, still unevaluated, so
  # dft_initialize() warns about ignored options only when there are some.
  lf <- !missing(.log_file)
  dd <- !missing(.data_dirs)
  # The finalize must be set up before the ignored-options warning can
  # become an error. Other warnings, such as from the options, pass through.
  warned <- NULL
  me <- environment()
  keep <- function(w) {
    if (!identical(w$caller, me)) return()
    warned <<- w
    invokeRestart("muffleWarning")
  }
  ok <- withCallingHandlers(
    if (lf && dd) {
      dft_initialize(.log_file = .log_file, .data_dirs = .data_dirs)
    } else if (lf) {
      dft_initialize(.log_file = .log_file)
    } else if (dd) {
      dft_initialize(.data_dirs = .data_dirs)
    } else {
      dft_initialize()
    },
    dft_ignored = keep
  )
  if (ok) on.exit(dft_finalize(), add = TRUE)
  if (!is.null(warned)) warning(warned)
  # An argument may have started tracing; that trace is not ours to stop.
  if (!ok && isTRUE(.dft$started)) dft_abort("tracing is already on")
  .code
}
