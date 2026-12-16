skip_without_dftracer <- function() {
  skip_if_not(dftracer::dft_available(), "DFTracer not linked")
  skip_if_not_installed("jsonlite")
}

# The DFTracer core library that this process maps.
core_lib <- function() {
  hit <- grep("libdftracer_core", readLines("/proc/self/maps"), fixed = TRUE,
              value = TRUE)
  if (length(hit) == 0L) return(NA_character_)
  sub("^[^/]*", "", hit[[1L]])
}

skip_without_shared_init <- function() {
  skip_without_dftracer()
  lib <- core_lib()
  ok <- !is.na(lib) && !is.null(tryCatch(
    getNativeSymbolInfo("dftracer_is_active", dyn.load(lib)),
    error = function(e) NULL
  ))
  if (!ok && Sys.getenv("DFT_EXPECT_SHARED_INIT") == "1") {
    stop("DFTracer has no shared init, but DFT_EXPECT_SHARED_INIT=1")
  }
  skip_if_not(ok, "DFTracer has no shared init")
}

# Child code that calls the DFTracer C API directly, as another library in the
# process does: other_init(), other_fini() and other_meta(key). pad() writes
# R events, because without DFTRACER_INIT=FUNCTION no I/O is traced and
# DFTracer deletes a trace file with fewer than 5 events.
OTHER_LIB <- c(
  'pad <- function() for (i in 1:5) dft_region("pad", 1)',
  'core <- grep("libdftracer_core", readLines("/proc/self/maps"),',
  '             fixed = TRUE, value = TRUE)[[1L]]',
  'core <- dyn.load(sub("^[^/]*", "", core))',
  'cstr <- function(x) c(charToRaw(x), as.raw(0))',
  'other <- function(f, ...) invisible(.C(getNativeSymbolInfo(f, core), ...))',
  'other_init <- function() other("initialize_main",',
  '  cstr(Sys.getenv("DFTRACER_LOG_FILE")), cstr(dir), -1L)',
  'other_fini <- function() other("finalize")',
  'other_meta <- function(k) other("set_app_metadata_string", cstr(k),',
  '  cstr("1"))'
)

# Runs `code` in a child Rscript with tracing on (DFTracer starts once per
# process) and returns the trace events as a list of parsed JSON objects.
run_traced <- function(code, env = character()) {
  dir <- tempfile("dft")
  dir.create(dir)
  dir <- normalizePath(dir)
  script <- file.path(dir, "script.R")
  # DFTracer deletes a trace file with fewer than 5 events, so the child ends
  # with one small write in the traced folder.
  writeLines(c("library(dftracer)", sprintf("dir <- %s", deparse(dir)), code,
               'writeLines("", file.path(dir, "touch.txt"))'),
             script)
  vars <- c(
    DFTRACER_ENABLE = "1",
    DFTRACER_INIT = "FUNCTION",
    DFTRACER_ENABLE_AGGREGATION = "0",
    DFTRACER_LOG_FILE = file.path(dir, "trace"),
    DFTRACER_DATA_DIR = dir,
    R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)
  )
  vars[names(env)] <- env
  # NA unsets a variable, also one that this process has.
  unset <- names(vars)[is.na(vars)]
  vars <- vars[!is.na(vars)]
  # env sets the variables for Rscript only, so LD_PRELOAD skips env itself.
  out <- suppressWarnings(system2(
    "env", c(rbind(rep("-u", length(unset)), unset),
             shQuote(paste0(names(vars), "=", vars)),
             shQuote(file.path(R.home("bin"), "Rscript")), shQuote(script)),
    stdout = TRUE, stderr = TRUE
  ))
  status <- attr(out, "status") %||% 0L
  if (status != 0L) {
    stop("child R failed:\n", paste(out, collapse = "\n"))
  }
  files <- list.files(dir, pattern = "\\.pfw", full.names = TRUE)
  lines <- as.character(unlist(lapply(files, function(f) {
    readLines(gzfile(f), warn = FALSE)
  })))
  lines <- lines[startsWith(lines, "{")]
  structure(lapply(lines, jsonlite::fromJSON, simplifyVector = FALSE),
            output = out)
}

`%||%` <- function(x, y) if (is.null(x)) y else x

events_named <- function(events, name, ph = 1L) {
  Filter(function(e) identical(e$name, name) && identical(e$ph, ph), events)
}
