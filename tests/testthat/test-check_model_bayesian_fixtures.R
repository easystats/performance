skip_on_cran()
skip_if_offline()
skip_if_not_installed("httr2")
skip_if_not_installed("rstanarm")
skip_if_not_installed("brms")

test_that("check_model() and check_normality() work for Bayesian fixtures", {
  for (name in c("stanreg_lm_1", "brms_1")) {
    m <- insight::download_model(name)
    skip_if(is.null(m))
    expect_s3_class(suppressWarnings(check_model(m)), "check_model")
    out <- check_normality(m)
    expect_s3_class(out, "check_normality")
    expect_length(out, 1)
    expect_gte(as.vector(out), 0)
    expect_lte(as.vector(out), 1)
  }
})
