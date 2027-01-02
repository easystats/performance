#' @title Check the basis dimension of smooth terms in GAMs
#' @name check_smooth
#'
#' @description `check_smooth()` checks whether the basis dimension `k` of the
#' smooth terms of a generalized additive model is large enough. It wraps
#' [`mgcv::k.check()`], which tests the residuals for remaining patterns
#' along the covariates of each smooth term.
#'
#' @param x A model fitted with [`mgcv::gam()`].
#' @param ... Arguments passed to [`mgcv::k.check()`], for example `subsample`
#' or `n.rep`.
#'
#' @return A data frame with class `check_smooth` and one row per smooth term
#' and the columns `Term`, `k` (maximum degrees of freedom, `k'`), `EDF`
#' (effective degrees of freedom), `k_index`, and `p`. A `k_index` clearly
#' below 1 and a low `p` value indicate that `k` may be too small. Raise `k`
#' and refit the model to check this.
#' The `k_index` and `p` values are `NA` for smooths that `mgcv::k.check()`
#' cannot assess, such as factor-based random-effect smooths.
#'
#' @details Low `k_index` values also occur for omitted covariates or
#' interactions, and a high EDF close to `k` suggests that `k` limits the fit.
#' The `p` value comes from a random permutation of the residuals, so it varies
#' between calls unless a seed is set.
#'
#' @references Wood, S. N. (2017). Generalized Additive Models: An Introduction
#' with R (2nd ed.). Chapman and Hall/CRC.
#'
#' @examplesIf insight::check_if_installed("mgcv", quietly = TRUE)
#' set.seed(1)
#' model <- mgcv::gam(
#'   Sepal.Length ~ s(Petal.Length, k = 3) + s(Petal.Width, k = 5),
#'   data = iris
#' )
#' check_smooth(model)
#' @export
check_smooth <- function(x, ...) {
  UseMethod("check_smooth")
}


#' @export
check_smooth.gam <- function(x, ...) {
  insight::check_if_installed("mgcv")
  if (!length(x$smooth)) {
    insight::format_error("The model has no smooth terms.")
  }
  # k.check() prints nothing when called directly; it returns a matrix
  kc <- mgcv::k.check(x, ...)
  out <- data.frame(
    Term = rownames(kc),
    k = unname(kc[, 1]),
    EDF = unname(kc[, 2]),
    k_index = unname(kc[, 3]),
    p = unname(kc[, 4]),
    stringsAsFactors = FALSE
  )
  class(out) <- c("check_smooth", "data.frame")
  out
}


#' @export
print.check_smooth <- function(x, ...) {
  insight::print_color("# Check for sufficient basis dimension of smooth terms\n\n", "blue")
  out <- x
  class(out) <- "data.frame"
  cat(insight::export_table(out, digits = 2, protect_ampersand = TRUE), "\n")
  assessed <- is.finite(x$p) & is.finite(x$k_index)
  low <- assessed & x$p < 0.05 & x$k_index < 1
  if (any(low)) {
    insight::format_alert(paste0(
      "The basis dimension may be too small for: ",
      toString(x$Term[low]),
      ". Refit the model with a larger `k`."
    ))
  } else if (any(assessed)) {
    insight::print_color("OK: No sign of an insufficient basis dimension.\n", "green")
  } else {
    insight::format_alert("The basis dimension check is unavailable for all smooth terms.")
  }
  invisible(x)
}
