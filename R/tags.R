# SPDX-License-Identifier: MIT

is_whole <- function(x) {
  all(is.finite(x) & x == trunc(x) & abs(x) < 2^53)
}

utf8 <- function(x) enc2utf8(as.character(x))

# bit64 keeps 64-bit integers in the bits of a double, so read them as text
# before any other check: is.na() on the raw bits sees a negative one as NaN.
int64_chr <- function(v, key) {
  if (!inherits(v, "integer64")) return(v)
  if (is.null(utils::getS3method("as.character", "integer64",
                                 optional = TRUE))) {
    dft_abort(sprintf("`%s` is integer64; load bit64 to write it", key),
              call = NULL)
  }
  as.character(v)
}

# %Y writes year 999 as 999 and has no sign, so a year outside 0000 to 9999
# takes the ISO 8601 expanded form, such as +12345 and -0001.
iso_year <- function(lt) {
  y <- lt$year + 1900L
  ifelse(y >= 0L & y <= 9999L, sprintf("%04d", y), sprintf("%+05d", y))
}

# A date reads as ISO 8601 text, not as a count of days or seconds.
# POSIXlt is a list, so this runs before the list check of norm_tags().
time_chr <- function(v) {
  if (inherits(v, "Date")) {
    days <- as.vector(unclass(v))
    lt <- as.POSIXlt(.Date(days))
    out <- paste0(iso_year(lt), format.POSIXlt(lt, "-%m-%d"))
    # Older R wraps a day count past 32 bits, so cut there on every R.
    far <- !is.finite(days) | abs(days) >= .Machine$integer.max
    out[far | is.na(lt$year)] <- NA_character_
    return(out)
  }
  if (inherits(v, "POSIXt")) {
    # %OS6 cuts digits off and follows OutDec, so round the fraction alone.
    secs <- as.vector(unclass(as.POSIXct(v)))
    whole <- floor(secs)
    us <- round((secs - whole) * 1e6)
    whole <- whole + (us == 1e6)
    us[us == 1e6] <- 0
    lt <- as.POSIXlt(.POSIXct(whole, "UTC"))
    out <- paste0(iso_year(lt), format.POSIXlt(lt, "-%m-%dT%H:%M:%S"),
                  sprintf(".%06.0fZ", us))
    far <- !is.finite(secs) | abs(secs) >= .Machine$integer.max * 86400
    out[far | is.na(lt$year)] <- NA_character_
    return(out)
  }
  v
}

# A factor value is missing when its code is, whatever its label says.
factor_chr <- function(v, key) {
  out <- unclass(as.character(v))
  if (!is.character(out) || length(out) != length(v)) {
    dft_abort(sprintf(paste("`%s`: as.character() of the factor must give",
                            "one string per value"), key), call = NULL)
  }
  out[is.na(unclass(v))] <- NA_character_
  out
}

# unclass() fails on an S4 object, so reject it first with the package error.
reject_s4 <- function(v, key) {
  if (isS4(v)) {
    dft_abort(sprintf("`%s` is an S4 object; pass a plain value", key),
              call = NULL)
  }
}

norm_vector <- function(v, key) {
  reject_s4(v, key)
  v <- time_chr(int64_chr(v, key))
  if (is.factor(v)) v <- factor_chr(v, key)
  # A class method could change the value, so the checks below see the plain
  # vector. unclass() fails on an environment, which the type check rejects.
  if (is.atomic(v)) v <- unclass(v)
  if (!(is.logical(v) || is.numeric(v) || is.character(v))) {
    dft_abort(sprintf("tag `%s` has unsupported type %s", key,
                      class(v)[[1L]]), call = NULL)
  }
  v <- v[!is.na(v)]
  if (is.logical(v)) return(as.integer(v))
  if (is.integer(v)) return(v)
  if (is.double(v)) {
    if (is_whole(v)) return(v)
    op <- options(OutDec = ".")
    on.exit(options(op))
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
  v <- int64_chr(v, key)
  if (is.factor(v)) v <- factor_chr(v, key)
  # No class method may change the value after this.
  v <- unclass(v)
  if (is.logical(v)) return(as.integer(v))
  # [[ makes a plain copy, so C never reads an ALTREP vector such as dft_along().
  if (is.integer(v)) return(v[[1L]])
  # DFTracer prints doubles with %g, which writes Inf as bare inf (not JSON).
  if (is.double(v)) {
    return(if (is.finite(v)) v[[1L]] else as.character(v))
  }
  if (is.character(v)) return(utf8(v))
  dft_abort(sprintf("tag `%s` has unsupported type %s", key, class(v)[[1L]]),
            call = NULL)
}

# Turns user tags into the shapes the C side writes: scalars, vectors for
# list tags (int, whole double or UTF-8 string) and named lists of vectors.
norm_tags <- function(tags) {
  if (length(tags) == 0L) return(list())
  keys <- names(tags)
  if (is.null(keys) || anyNA(keys) || any(!nzchar(keys))) {
    dft_abort("every tag must be named", call = NULL)
  }
  out <- list()
  for (i in seq_along(tags)) {
    key <- keys[[i]]
    v <- tags[[i]]
    if (is.null(v)) next
    reject_s4(v, key)
    asis <- inherits(v, "AsIs")
    v <- time_chr(v)
    if (is.list(v) && length(v) == 0L) next
    if (is.list(v)) {
      subs <- names(v)
      if (is.null(subs) || anyNA(subs) || any(!nzchar(subs))) {
        dft_abort(sprintf("list tag `%s` must have named elements", key),
                  call = NULL)
      }
      # An element with no value is skipped, as at the top level.
      keep <- vapply(seq_along(v), function(j) {
        e <- v[[j]]
        !is.null(e) && !(is.list(e) && length(e) == 0L)
      }, logical(1))
      vals <- lapply(which(keep), function(j) norm_vector(v[[j]], key))
      names(vals) <- utf8(subs[keep])
      vals <- vals[lengths(vals) > 0L]
      if (length(vals) == 0L) next
      out[[utf8(key)]] <- vals
    } else if (is.atomic(v)) {
      # Plain values before the NA check, so no is.na() method decides it.
      v <- int64_chr(v, key)
      if (is.factor(v)) v <- factor_chr(v, key)
      v <- unclass(v)
      if (length(v) == 1L && is.na(v)) next
      if (asis) v <- I(v)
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
