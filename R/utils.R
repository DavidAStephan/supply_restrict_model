#' @keywords internal
merge_options <- function(defaults, options) {
  if (is.null(options) || length(options) == 0) {
    return(defaults)
  }
  defaults[names(options)] <- options
  defaults
}

#' @keywords internal
assert_that <- function(condition, message) {
  if (!isTRUE(condition)) {
    stop(message, call. = FALSE)
  }
}

#' @keywords internal
assert_in_range <- function(x, lower = 0, upper = 1, name = deparse(substitute(x))) {
  assert_that(is.numeric(x) && length(x) == 1L && !is.na(x), paste0(name, " must be a single non-missing numeric value."))
  assert_that(x >= lower && x <= upper, paste0(name, " must be between ", lower, " and ", upper, "."))
}

#' @keywords internal
safe_divide <- function(numerator, denominator) {
  out <- rep(0, length(numerator))
  idx <- denominator > 0
  out[idx] <- numerator[idx] / denominator[idx]
  out
}

#' @keywords internal
coalesce_chr <- function(x, y) {
  x_na <- is.na(x) | x == ""
  x[x_na] <- y[x_na]
  x
}

#' @keywords internal
format_pct <- function(x) {
  paste0(round(100 * x, 1), "%")
}
