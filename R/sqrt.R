#' @title Multiple correlation R from R2 values
#' @name sqrt.r2
#'
#' @description Transform R2 values into multiple correlations R, the square
#'   root of R2. The methods apply `sqrt()` to all R2 values of the output of
#'   [`r2()`] and [`model_performance()`]. R2 values are renamed to R, for
#'   example `R2` becomes `R` and `R2_adjusted` becomes `R_adjusted`. Other
#'   indices of [`model_performance()`] remain unchanged.
#'
#' @param x An object returned by [`r2()`] (classes `r2_generic`, `r2_pseudo`,
#'   or `r2_nakagawa`), or by [`model_performance()`].
#'
#' @return For `model_performance()` output, a data frame of class
#'   `performance_model` with the R2 columns replaced by R columns. For `r2()`
#'   output, a list with the R2 values replaced by R values. Negative values
#'   (possible for adjusted R2) have no real square root and return `NaN` with
#'   a warning.
#'
#' @examples
#' m <- lm(mpg ~ disp * hp, data = mtcars)
#' sqrt(r2(m))
#' sqrt(model_performance(m))
#' @export
sqrt.performance_model <- function(x) {
  r2_columns <- startsWith(colnames(x), "R2")
  x[r2_columns] <- lapply(x[r2_columns], sqrt)
  colnames(x)[r2_columns] <- .r2_to_r_names(colnames(x)[r2_columns])
  x
}


#' @rdname sqrt.r2
#' @export
sqrt.r2_generic <- function(x) {
  .sqrt_r2_list(x)
}


#' @rdname sqrt.r2
#' @export
sqrt.r2_pseudo <- sqrt.r2_generic


#' @rdname sqrt.r2
#' @export
sqrt.r2_nakagawa <- sqrt.r2_generic


# helper ------------------------------------------------------------------

.r2_to_r_names <- function(x) {
  sub("R2", "R", x, fixed = TRUE)
}


.sqrt_r2_list <- function(x) {
  attrs <- attributes(x)
  out <- lapply(unclass(x), function(i) {
    nm <- names(i)
    i <- sqrt(i)
    if (!is.null(nm)) {
      names(i) <- .r2_to_r_names(nm)
    }
    i
  })
  names(out) <- .r2_to_r_names(names(out))
  attrs$names <- NULL
  attrs$class <- NULL
  attributes(out) <- c(attributes(out), attrs)
  out
}
