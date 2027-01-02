# `gamm4::gamm4()` returns a list with the elements `mer` and `gam`, and
# `mgcv::gamm()` a list with the elements `lme` and `gam`. Residuals of the
# mixed model component include the random effects, so the diagnostics use
# this component.

#' @export
check_model.gamm4 <- function(model = NULL, show_smooth = TRUE, ...) {
  check_model(model$mer, show_smooth = show_smooth, ...)
}

#' @export
check_model.gamm <- function(model = NULL, show_smooth = TRUE, ...) {
  check_model(model$lme, show_smooth = show_smooth, ...)
}
