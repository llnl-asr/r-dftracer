# SPDX-License-Identifier: MIT

# The DFTracer preload library as a path in /proc/self/maps.
PRELOAD_RX <- "(^|[/: ])libdftracer_preload(_dbg)?\\.so(\\.[0-9.]+)?($|[: ])"

# For a DFTracer without shared init. The preload library starts DFTracer
# only when the process started with it in LD_PRELOAD and DFTRACER_ENABLE=1.
# ld.so --preload is not detected; use LD_PRELOAD or DFTRACER_INIT=FUNCTION.
# The loader skips a missing file and LD_PRELOAD can name an alias, so the
# mapped libraries show that it loaded.
preload_loaded <- function(maps = "/proc/self/maps",
                           environ = "/proc/self/environ") {
  env <- read_environ(environ)
  if (!any(grepl("^LD_PRELOAD=.", env, useBytes = TRUE)) ||
      !any(grepl("^DFTRACER_ENABLE=1$", env, useBytes = TRUE))) {
    return(FALSE)
  }
  lines <- tryCatch(readLines(maps, warn = FALSE), error = function(e) "")
  any(grepl(PRELOAD_RX, lines))
}

# /proc/self/environ holds the start environment, one entry per NUL byte. A
# value may hold any other byte, newlines too.
read_environ <- function(path) {
  raw <- tryCatch(readBin(path, "raw", 1e6), error = function(e) raw())
  nul <- raw == as.raw(0)
  if (!any(nul)) return(character())
  parts <- split(raw[!nul], cumsum(nul)[!nul])
  vapply(parts, rawToChar, "", USE.NAMES = FALSE)
}

.onLoad <- function(libname, pkgname) {
  reg.finalizer(.dft, function(e) {
    dft_finalize()
    # A later exit finalizer that writes an event must not join again.
    .dft$stopped <- TRUE
  }, onexit = TRUE)
  .dft$joinable <- .Call(dft_c_can_join)
  if (!dft_available() || Sys.getenv("DFTRACER_ENABLE") != "1") return()
  if (Sys.getenv("DFTRACER_INIT") == "FUNCTION") {
    dft_initialize()
  } else if (!isTRUE(.dft$joinable) && preload_loaded()) {
    # The preloaded library started DFTracer and finishes it at exit. With
    # shared init, R joins whatever started DFTracer, the YAML config too.
    mark_started(finalize = FALSE)
  }
}

.onUnload <- function(libpath) {
  dft_finalize()
  # A function kept from this namespace must not join after a reload.
  .dft$stopped <- TRUE
}
