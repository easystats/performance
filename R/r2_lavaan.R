#' @rdname r2
#' @details
#' For `lavaan` models, `R2` contains the point estimates from
#' [lavaan::lavInspect()]. The estimates are named by response. For models with
#' multiple groups, `R2` is a named list with one vector per group.
#' @export
r2.lavaan <- function(model, verbose = TRUE, ...) {
  insight::check_if_installed("lavaan")

  if (!lavaan::lavInspect(model, "converged")) {
    if (isTRUE(verbose)) {
      insight::format_warning("The lavaan model did not converge. R2 is unavailable.")
    }
    return(NULL)
  }

  values <- lavaan::lavInspect(model, "rsquare", add.class = FALSE)
  if (all(lengths(values) == 0L)) {
    return(NULL)
  }

  list(R2 = values)
}
