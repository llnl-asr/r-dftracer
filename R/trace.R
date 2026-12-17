# SPDX-License-Identifier: MIT

#' Trace multiple functions at once
#'
#' `dft_trace()` wraps functions in a package or environment in place with
#' [dft_fn()]. Calls to these functions record events without changes to
#' the calling code. `dft_untrace()` restores the original functions, and
#' `dft_traced()` lists the currently traced functions.
#'
#' For a package, `dft_trace()` modifies both its namespace and attached
#' copy. `.include = "*"` selects exported functions; specify internal
#' functions by name to trace them. Other packages that import a function
#' retain their own copies, as do copies saved before tracing. Tracing a
#' function again wraps its original version with the new settings.
#' Like base [untrace()], untracing is global.
#'
#' Wrapping adds a few microseconds per call. Avoid `"*"` for packages
#' with small functions called millions of times.
#'
#' @param .where A package name or an environment.
#' @param ... Named tags for each call.
#' @param .include,.exclude Function names or globs.
#' @param .cat Event category. Defaults to the package name, or the
#'   `dftracer.cat` option for an environment.
#' @param .include_args,.exclude_args Passed to [dft_fn()].
#' @return `dft_trace()` and `dft_untrace()` return the names of the
#'   functions they modified, invisibly. `dft_traced()` returns a data
#'   frame with columns `where`, `fn` and `cat`.
#' @examples
#' e <- new.env()
#' e$f <- function(x) x + 1
#' dft_trace(e)
#' dft_traced()
#' dft_untrace(e)
#' @export
dft_trace <- function(.where, ..., .include = "*", .exclude = NULL,
                      .cat = NULL, .include_args = NULL,
                      .exclude_args = NULL) {
  w <- trace_target(.where)
  cat <- .cat %||% w$cat
  names <- trace_candidates(w, .include, .exclude)
  done <- character()
  for (fn in names) {
    key <- paste0(w$label, "::", fn)
    entry <- .dft$traced[[key]]
    if (!exists(fn, envir = w$env, inherits = FALSE)) {
      if (fn %in% .include) {
        dft_warn(sprintf("`%s` is not defined in `%s` (re-exported?); skipped",
                         fn, w$label))
      }
      next
    }
    if (bindingIsActive(fn, w$env)) {
      dft_warn(sprintf("`%s` is an active binding; not traced", fn))
      next
    }
    orig <- if (is.null(entry)) get(fn, envir = w$env) else entry$original
    if (!is.function(orig) || is.primitive(orig)) {
      if (!is.null(.include) && fn %in% .include) {
        dft_warn(sprintf("`%s` is not a closure; skipped", fn))
      }
      next
    }
    settings <- list(tags = list(...), cat = cat, include_args = .include_args,
                     exclude_args = .exclude_args)
    wrapped <- dft_fn(orig, ..., .name = fn, .cat = cat,
                      .include_args = .include_args,
                      .exclude_args = .exclude_args)
    changed <- FALSE
    kept <- character()
    for (env in w$targets) {
      # An unexported function has no binding in the attached package.
      if (!exists(fn, envir = env, inherits = FALSE)) next
      current <- plain_binding(env, fn)
      if (identical(current, orig) ||
          (!is.null(entry) && identical(current, entry$wrapper))) {
        replace_binding(env, fn, wrapped)
        changed <- TRUE
      } else {
        kept <- c(kept, format(env))
      }
    }
    if (changed) {
      .dft$traced[[key]] <- list(where = w$label, fn = fn, cat = cat,
                                 settings = settings, original = orig,
                                 wrapper = wrapped)
      done <- c(done, fn)
    }
    # Warnings come last: options(warn = 2) turns them into errors, and the
    # registry must already match the bindings.
    for (env in kept) {
      dft_warn(sprintf("`%s` in %s was replaced since it was traced; kept",
                       key, env))
    }
    if (changed && !is.null(entry) && !identical(entry$settings, settings)) {
      dft_warn(sprintf("`%s` was traced with other settings; the new ones win",
                       key))
    }
  }
  invisible(done)
}

#' @rdname dft_trace
#' @export
dft_untrace <- function(.where, .include = "*", .exclude = NULL) {
  w <- trace_target(.where)
  done <- character()
  for (key in names(.dft$traced)) {
    entry <- .dft$traced[[key]]
    if (entry$where != w$label) next
    if (!name_filter(entry$fn, .include, .exclude)) next
    # Only a binding that still holds our wrapper goes back; code that
    # replaced the function since then keeps its own.
    for (env in w$targets) {
      if (identical(plain_binding(env, entry$fn), entry$wrapper)) {
        replace_binding(env, entry$fn, entry$original)
      }
    }
    .dft$traced[[key]] <- NULL
    done <- c(done, entry$fn)
  }
  invisible(done)
}

#' @rdname dft_trace
#' @export
dft_traced <- function() {
  entries <- .dft$traced
  data.frame(
    where = vapply(entries, `[[`, "", "where"),
    fn = vapply(entries, `[[`, "", "fn"),
    cat = vapply(entries, `[[`, "", "cat"),
    row.names = NULL, stringsAsFactors = FALSE
  )
}

trace_target <- function(where) {
  # A namespace is its package, so trace and untrace touch the same targets.
  if (is.environment(where) && isNamespace(where) &&
      !identical(where, .BaseNamespaceEnv)) {
    where <- unname(getNamespaceName(where))
  }
  if (is.character(where) && length(where) == 1L) {
    where <- unname(where)
    if (where %in% c("dftracer", "base")) {
      dft_abort(sprintf("cannot trace the %s package", where))
    }
    ns <- asNamespace(where)
    targets <- list(ns)
    attached <- paste0("package:", where)
    if (attached %in% search()) targets <- c(targets, list(as.environment(attached)))
    return(list(label = where, cat = where, env = ns, targets = targets,
                exports = getNamespaceExports(where)))
  }
  if (is.environment(where)) {
    banned <- list(baseenv(), .BaseNamespaceEnv, topenv())
    if ("package:dftracer" %in% search()) {
      banned <- c(banned, list(as.environment("package:dftracer")))
    }
    if (any(vapply(banned, identical, NA, where))) {
      dft_abort("cannot trace the base or dftracer namespace")
    }
    label <- environmentName(where)
    if (!nzchar(label)) label <- format(where)
    return(list(label = label, cat = default_cat(), env = where,
                targets = list(where), exports = NULL))
  }
  dft_abort("`.where` must be a package name or an environment")
}

trace_candidates <- function(w, include, exclude) {
  pool <- if (is.null(w$exports)) {
    ls(w$env, all.names = TRUE)
  } else {
    named <- include[!grepl("[*?]", include)]
    union(w$exports, intersect(named, ls(w$env, all.names = TRUE)))
  }
  pool[name_filter(pool, include, exclude)]
}

# The value bound to `name` in `env` itself, or NULL when there is none or
# it is an active binding, whose getter could run user code.
plain_binding <- function(env, name) {
  if (!exists(name, envir = env, inherits = FALSE) ||
      bindingIsActive(name, env)) {
    return(NULL)
  }
  get(name, envir = env, inherits = FALSE)
}

replace_binding <- function(env, name, value) {
  if (!exists(name, envir = env, inherits = FALSE)) return(invisible())
  if (bindingIsActive(name, env)) {
    dft_warn(sprintf("`%s` is an active binding; not traced", name))
    return(invisible())
  }
  if (bindingIsLocked(name, env)) {
    unlockBinding(name, env)
    on.exit(lockBinding(name, env))
  }
  assign(name, value, envir = env)
  invisible()
}
