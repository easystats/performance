test_that("check_collinearity uses the GAMLSS location model terms", {
  skip_if_not_installed("gamlss")

  data <- data.frame(x = seq(-2, 2, length.out = 40), z = cos(seq_len(40)))
  data$y <- 1 + 2 * data$x - 3 * data$z + sin(seq_len(40)) * 0.5
  for (formula in list(y ~ x + z, y ~ 0 + x + z)) {
    fit <- gamlss::gamlss(formula, family = gamlss.dist::NO(), data = data, trace = FALSE)
    result <- check_collinearity(fit, verbose = FALSE)
    expect_setequal(result$Term, c("x", "z"))
    expect_true(all(is.finite(result$VIF) & result$VIF >= 1))
    diagnostics <- check_model(fit, residual_type = "normal", theme = NULL)
    expect_true("VIF" %in% names(diagnostics))
  }
})
