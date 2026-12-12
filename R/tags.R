# SPDX-License-Identifier: MIT

is_whole <- function(x) {
  all(is.finite(x) & x == trunc(x) & abs(x) < 2^53)
}

utf8 <- function(x) enc2utf8(as.character(x))

norm_vector <- function(v, key) {
  if (is.factor(v)) v <- as.character(v)
  if (!(is.logical(v) || is.numeric(v) || is.character(v))) {
    dft_abort(sprintf("tag `%s` has unsupported type %s", key,
                      class(v)[[1L]]), call = NULL)
  }
  v <- v[!is.na(v)]
  if (is.logical(v)) return(as.integer(v))
  if (is.integer(v)) return(v)
  if (is.double(v)) {
    if (is_whole(v)) return(v)
    return(utf8(format(v, digits = 15, trim = TRUE)))
  }
  if (is.character(v)) return(utf8(v))
  dft_abort(sprintf("tag `%s` has unsupported type %s", key, class(v)[[1L]]),
            call = NULL)
}

norm_scalar <- function(v, key) {
  if (inherits(v, "AsIs")) {
    class(v) <- setdiff(class(v), "AsIs")
    return(I(norm_vector(v, key)))
  }
  if (is.factor(v)) v <- as.character(v)
  if (is.logical(v)) return(as.integer(v))
  if (is.integer(v)) return(as.vector(v))
  # DFTracer prints doubles with %g, which writes Inf as bare inf (not JSON).
  if (is.double(v)) return(if (is.finite(v)) as.vector(v) else as.character(v))
  if (is.character(v)) return(utf8(v))
  dft_abort(sprintf("tag `%s` has unsupported type %s", key, class(v)[[1L]]),
            call = NULL)
}

# Turns user tags into the shapes the C side writes: scalars, vectors for
# list tags (int, whole double or UTF-8 string) and named lists of vectors.
norm_tags <- function(tags) {
  if (length(tags) == 0L) return(list())
  keys <- names(tags)
  if (is.null(keys) || any(!nzchar(keys))) {
    dft_abort("every tag must be named", call = NULL)
  }
  out <- list()
  for (i in seq_along(tags)) {
    key <- keys[[i]]
    v <- tags[[i]]
    if (is.null(v)) next
    if (is.list(v)) {
      subs <- names(v)
      if (is.null(subs) || any(!nzchar(subs))) {
        dft_abort(sprintf("list tag `%s` must have named elements", key),
                  call = NULL)
      }
      vals <- lapply(seq_along(v), function(j) norm_vector(v[[j]], key))
      names(vals) <- utf8(subs)
      out[[utf8(key)]] <- vals
    } else if (is.atomic(v)) {
      if (length(v) == 1L && is.na(v)) next
      if (length(v) == 1L) {
        out[[utf8(key)]] <- norm_scalar(v, key)
      } else {
        vec <- norm_vector(v, key)
        if (length(vec) == 0L) next
        if (length(vec) == 1L) vec <- I(vec)
        out[[utf8(key)]] <- vec
      }
    } else {
      dft_abort(sprintf("tag `%s` has unsupported type %s", key,
                        class(v)[[1L]]), call = NULL)
    }
  }
  out
}
