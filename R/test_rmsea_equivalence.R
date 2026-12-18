#' @title Equivalence test for the RMSEA of SEM and CFA models
#' @name test_rmsea_equivalence
#'
#' @description `test_rmsea_equivalence()` tests whether the population RMSEA
#' of a **lavaan** model is below one or more tolerance thresholds. For each
#' threshold, the null hypothesis is that the RMSEA is equal to or larger than
#' the threshold. A small p-value supports equivalence, which means the
#' model fits at least as well as the threshold demands (Yuan et al., 2016).
#'
#' @param model A **lavaan** model.
#' @param thresholds A named numeric vector of RMSEA values, for example
#' `c(excellent = 0.01, close = 0.05, fair = 0.08, mediocre = 0.10)`, which
#' is the default. The names are used as labels.
#' @param alpha Significance level of the tests.
#' @param ... Arguments passed to [`lavaan::fitMeasures()`].
#'
#' @return A data frame with class `test_rmsea_equivalence` and one row per
#' threshold. The columns are `Label`, `Threshold`, `RMSEA`, `p`, and
#' `Equivalent` (`TRUE` if `p < alpha`).
#'
#' @details The test uses the noncentral chi-squared distribution of the
#' model chi-squared statistic, as the not-close-fit test in **lavaan**
#' (`rmsea.notclose.pvalue`), with the threshold as null value. The function
#' does not cover equivalence tests for other fit indices, such as the SRMR.
#'
#' @references Yuan, K.-H., Chan, W., Marcoulides, G. A., and Bentler, P. M.
#' (2016). Assessing Structural Equation Models by Equivalence Testing With
#' Adjusted Fit Indexes. Structural Equation Modeling, 23(3), 319-330.
#' \doi{10.1080/10705511.2015.1065414}
#'
#' @examplesIf insight::check_if_installed("lavaan", quietly = TRUE)
#' model <- lavaan::cfa(
#'   "visual =~ x1 + x2 + x3; textual =~ x4 + x5 + x6; speed =~ x7 + x8 + x9",
#'   data = lavaan::HolzingerSwineford1939
#' )
#' test_rmsea_equivalence(model)
#' @export
test_rmsea_equivalence <- function(
  model,
  thresholds = c(excellent = 0.01, close = 0.05, fair = 0.08, mediocre = 0.10),
  alpha = 0.05,
  ...
) {
  insight::check_if_installed("lavaan")
  if (!inherits(model, "lavaan")) {
    insight::format_error("`model` must be a **lavaan** model.")
  }
  if (!is.numeric(thresholds) || anyNA(thresholds) || any(thresholds <= 0)) {
    insight::format_error("`thresholds` must be positive numbers.")
  }
  if (is.null(names(thresholds))) {
    names(thresholds) <- as.character(thresholds)
  }

  fm <- function(threshold) {
    lavaan::fitMeasures(
      model,
      c("rmsea", "rmsea.notclose.pvalue"),
      fm.args = list(rmsea.notclose.h0 = threshold),
      ...
    )
  }
  res <- lapply(thresholds, fm)
  out <- data.frame(
    Label = names(thresholds),
    Threshold = unname(thresholds),
    RMSEA = vapply(res, function(i) unname(i["rmsea"]), numeric(1)),
    p = vapply(res, function(i) unname(i["rmsea.notclose.pvalue"]), numeric(1)),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  out$Equivalent <- out$p < alpha
  attr(out, "alpha") <- alpha
  class(out) <- c("test_rmsea_equivalence", "data.frame")
  out
}


#' @export
print.test_rmsea_equivalence <- function(x, ...) {
  insight::print_color("# Equivalence test for the RMSEA\n\n", "blue")
  out <- x
  class(out) <- "data.frame"
  out$p <- insight::format_p(out$p, name = NULL)
  cat(insight::export_table(out, digits = 3), "\n")
  cat(sprintf(
    "H0: population RMSEA >= threshold. Equivalent: p < %s.\n",
    attr(x, "alpha")
  ))
  invisible(x)
}
