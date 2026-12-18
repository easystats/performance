# R2 for models of package spaMM (class HLfit)
.r2_spamm <- function(model) {
  insight::check_if_installed("spaMM")

  fam <- model$family
  is_gaussian <- identical(fam$family, "gaussian") && identical(fam$link, "identity")
  vc <- spaMM::VarCorr(model)
  vc_random <- vc[vc$Group != "Residual", , drop = FALSE]

  if (is_gaussian && nrow(vc_random) > 0) {
    return(.r2_spamm_gaussian_mixed(model, vc, vc_random))
  }

  # all other models: likelihood-ratio based pseudo-R2 from spaMM
  # (R2 and adjusted R2 for Gaussian models without random effects)
  r2 <- suppressWarnings(spaMM::pseudoR2(model, verbose = FALSE))
  if (length(r2) == 2) {
    out <- list(R2 = c(R2 = r2[[1]]), R2_adjusted = c(`adjusted R2` = r2[[2]]))
    attr(out, "model_type") <- "Linear"
    return(structure(out, class = "r2_generic"))
  }
  out <- list(R2 = c(`Pseudo R2` = r2[[1]]))
  attr(out, "model_type") <- "Generalized Linear"
  structure(out, class = c("r2_pseudo", "list"))
}


# Nakagawa's R2 for Gaussian models, with variances taken from spaMM::VarCorr()
.r2_spamm_gaussian_mixed <- function(model, vc, vc_random) {
  if (any(vc_random$Term != "(Intercept)")) {
    insight::format_alert(
      "`r2()` for `spaMM` models with random slopes or random coefficients is not supported."
    )
    return(NULL)
  }
  var_random <- sum(vc_random$Variance)
  var_residual <- vc$Variance[vc$Group == "Residual"]
  var_fixed <- stats::var(as.vector(stats::predict(model, re.form = NA)))
  var_total <- var_fixed + var_random + var_residual

  out <- list(
    R2_conditional = c(`Conditional R2` = (var_fixed + var_random) / var_total),
    R2_marginal = c(`Marginal R2` = var_fixed / var_total)
  )
  structure(out, class = "r2_nakagawa")
}
