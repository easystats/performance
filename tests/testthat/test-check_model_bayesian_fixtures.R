skip_on_cran()
skip_if_offline()
skip_if_not_installed("httr2")
skip_if_not_installed("rstanarm")
skip_if_not_installed("brms")

test_that("check_model() and check_normality() work for Bayesian fixtures", {
  for (name in c("stanreg_lm_1", "brms_1")) {
    m <- insight::download_model(name)
    skip_if(is.null(m))
    out_cm <- suppressWarnings(check_model(m))
    expect_s3_class(out_cm, "check_model")
    panels <- c("QQ", "NORM", "NCV", "HOMOGENEITY", "OUTLIERS", "INFLUENTIAL", "PP_CHECK")
    expect_true(all(panels %in% names(out_cm)))
    out <- check_normality(m)
    expect_s3_class(out, "check_normality")
    expect_length(out, 1)
    expect_gte(as.vector(out), 0)
    expect_lte(as.vector(out), 1)

    if (name == "stanreg_lm_1") {
      model_residuals <- stats::residuals(m)
    } else {
      model_residuals <- stats::residuals(m, method = "posterior_epred")[, "Estimate"]
      expected <- stats::shapiro.test(model_residuals)$p.value
      for (seed in c(73, 139)) {
        expect_identical(withr::with_seed(seed, as.numeric(check_normality(m))), expected)
      }
    }
    qq <- attributes(out)$qq
    expect_identical(attributes(qq)$qq_type, "normal")
    expect_equal(qq$y, sort(model_residuals), ignore_attr = TRUE)
  }
})

test_that("check_normality() for Bayesian models, results that are not available", {
  m <- insight::download_model("stanreg_lm_1")
  skip_if(is.null(m))
  # random effects are not supported
  expect_message(
    {
      out <- check_normality(m, effects = "random")
    },
    regexp = "random effects is not supported"
  )
  expect_null(out)
  expect_error(check_normality(m, effects = "none"), regexp = "effects")
  # no test for constant residuals
  m$residuals[] <- 0
  expect_output(
    {
      out <- check_normality(m)
    },
    regexp = "does not support"
  )
  expect_null(out)
})
