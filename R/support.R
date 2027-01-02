#' Construct support regions
#'
#' @param x A list of prototype vectors defining the distribution type.
#' @param limits A list of value limits for the distribution.
#' @param closed A list of logical(2L) indicating whether the limits are closed. For
#'   multivariate distributions, `limits` and `closed` can also be matrices with a
#'   column for each variate.
#'
new_support_region <- function(x = list(), limits = list(), closed = list()) {
  vctrs::new_rcrd(list(x = x, lim = limits, closed = closed), class = "support_region")
}

# The support of several variates, from the support of each. This is missing if any
# of them are.
support_join <- function(x) {
  if (length(x) == 1L || anyNA(x)) return(x[if (length(x) == 1L) 1L else NA_integer_])
  whole <- all(vapply(field(x, "x"), function(p) is.integer(p) || is.logical(p), logical(1L)))
  closed <- unique(field(x, "closed"))
  new_support_region(
    list(matrix(if (whole) integer() else numeric(), 0L, length(x))),
    list(matrix(as.double(unlist(field(x, "lim"))), 2L)),
    list(if (length(closed) == 1L) closed[[1L]] else do.call(cbind, field(x, "closed")))
  )
}

# The support of each variate `j` of a single multivariate distribution (a family
# record of size 1)
variate_supports <- function(x, j, ...) {
  UseMethod("variate_supports")
}

#' @export
variate_supports.default <- function(x, j, ...) {
  support(record_marginals(x, j, simulate = TRUE))
}

#' @export
format.support_region <- function(x, digits = 3, width = getOption("width"), ...) {
  # Missing regions (of missing distributions) are formatted as NA
  out <- rep_len(NA_character_, vec_size(x))
  is_missing <- vec_detect_missing(x)
  if (all(is_missing)) return(out)
  x <- vec_slice(x, !is_missing)
  times <- if (is_utf8_output()) " \u00d7 " else " x "
  out[!is_missing] <- unlist(.mapply(function(proto, lim, closed) {
    type <- if (is.integer(proto)) "Z"
      else if (is.numeric(proto)) "R"
      else if (is.complex(proto)) "C"
      else vec_ptype_abbr(proto)
    k <- if (is.matrix(proto)) ncol(proto) else 1L
    # Only numbers have limits, as others (such as categories) list every value
    if (length(lim) < 2L || !type %in% c("Z", "R")) return(if (k > 1L) paste0(type, "^", k) else type)

    # The limits are the same for every variate, or in a column for each
    lim <- matrix(lim, 2L)
    closed <- matrix(closed, 2L, ncol(lim))
    each <- vapply(seq_len(ncol(lim)), function(j) {
      format_limits(type, lim[, j], closed[, j], digits)
    }, character(1L))
    if (k == 1L) return(each[1L])
    if (length(unique(each)) == 1L) return(paste0(each[1L], "^", k))
    each <- paste(each, collapse = times)
    if (nchar(each) <= width) each else paste0(type, "^", k)
  }, list(field(x, "x"), field(x, "lim"), field(x, "closed")), NULL))
  out
}

# The region between two limits `z`, for variates of a `type`
format_limits <- function(type, z, closed, digits) {
  if (anyNA(z) || all(is.infinite(z)) || !type %in% c("Z", "R")) return(type)
  if (type == "Z") {
    if (identical(as.double(z), c(0, Inf))) return("N0")
    if (identical(as.double(z), c(1, Inf))) return("N+")
    if (is.infinite(z[1])) return(paste0("{...,", z[2] - 1L, ",", z[2], "}"))
    return(paste0("{", z[1], ",", z[1] + 1L, ",...,", z[2], "}"))
  }
  fz <- vapply(z, format, character(1L), digits = digits)
  is_pi <- abs(abs(z) - pi) < 1e-8
  fz[is_pi] <- ifelse(z[is_pi] < 0, "-pi", "pi")
  paste0(if (closed[1]) "[" else "(", fz[1], ",", fz[2], if (closed[2]) "]" else ")")
}

#' @export
vec_ptype_abbr.support_region <- function(x, ...){
  "support"
}
