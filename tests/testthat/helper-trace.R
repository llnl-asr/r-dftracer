skip_without_dftracer <- function() {
  skip_if_not(dftracer::dft_available(), "DFTracer not linked")
  skip_if_not_installed("jsonlite")
}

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
    R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
    env
  )
  out <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"), shQuote(script),
    env = paste0(names(vars), "=", shQuote(vars)), stdout = TRUE,
    stderr = TRUE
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
