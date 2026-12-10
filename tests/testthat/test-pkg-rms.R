skip_if_not_installed("rms")

test_that("binary lrm models match the equivalent glm", {
  m_lrm <- rms::lrm(am ~ wt + hp, data = mtcars)
  m_glm <- glm(am ~ wt + hp, data = mtcars, family = binomial())
  # needs `insight::get_residuals()` support for lrm models
  skip_if(is.null(insight::get_residuals(m_lrm, verbose = FALSE)))

  expect_equal(r2_tjur(m_lrm), r2_tjur(m_glm), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(performance_logloss(m_lrm), performance_logloss(m_glm), tolerance = 1e-4)
  expect_equal(
    unlist(performance_score(m_lrm)),
    unlist(performance_score(m_glm)),
    tolerance = 1e-4
  )

  out <- model_performance(m_lrm)
  ref <- model_performance(m_glm)
  expect_named(out, c("AIC", "AICc", "BIC", "R2", "RMSE", "Log_loss", "Score_log", "Score_spherical"))
  expect_equal(out$RMSE, ref$RMSE, tolerance = 1e-4)
  expect_equal(out$Log_loss, ref$Log_loss, tolerance = 1e-4)

  br_lrm <- suppressWarnings(binned_residuals(m_lrm))
  br_glm <- suppressWarnings(binned_residuals(m_glm))
  expect_equal(as.data.frame(br_lrm), as.data.frame(br_glm), tolerance = 1e-4, ignore_attr = TRUE)

  out <- suppressMessages(check_model(m_lrm))
  expect_true("BINNED_RESID" %in% names(out))
})
