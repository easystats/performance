skip_on_os("mac")
skip_on_cran()

test_that("icc-1", {
  m0 <- lm(Sepal.Length ~ Petal.Length, data = iris)
  expect_warning(expect_null(icc(m0)), regexp = "random effects")
})

test_that("icc-2", {
  skip_if_not_installed("lme4")
  m1 <- lme4::lmer(Sepal.Length ~ Petal.Length + (1 | Species), data = iris)
  expect_equal(
    icc(m1),
    data.frame(
      ICC_adjusted = 0.910433109183341,
      ICC_conditional = 0.310947768161385,
      ICC_unadjusted = 0.310947768161385
    ),
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
})


# bootstrapped CIs ------------

test_that("icc, CI", {
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 + Days | Subject), data = sleepstudy)
  set.seed(123)
  out <- icc(m, ci = 0.95)
  expect_equal(out$ICC_adjusted, c(0.72166, 0.52239, 0.84024), tolerance = 1e-1)
  expect_equal(out$ICC_unadjusted, c(0.52057, 0.32429, 0.67123), tolerance = 1e-1)
})


test_that("icc-3", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_on_os(c("linux", "solaris", "os"))
  m2 <- insight::download_model("stanreg_lmerMod_1")
  skip_if(is.null(m2))
  expect_equal(
    icc(m2),
    data.frame(
      ICC_adjusted = 0.40579,
      ICC_conditional = 0.21881,
      ICC_unadjusted = 0.21881
    ),
    tolerance = 1e-2,
    ignore_attr = TRUE
  )
})

test_that("icc-4", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  m3 <- insight::download_model("brms_mixed_1")
  skip_if(is.null(m3))
  set.seed(123)
  expect_equal(
    variance_decomposition(m3)$ICC_decomposed,
    0.3262006,
    tolerance = 0.05
  )
})

test_that("icc-5", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  m3 <- insight::download_model("brms_mixed_1")
  skip_if(is.null(m3))
  set.seed(123)
  expect_equal(
    icc(m3),
    data.frame(
      ICC_adjusted = 0.930217931275196,
      ICC_conditional = 0.771475122370036,
      ICC_unadjusted = 0.771475122370036
    ),
    tolerance = 0.05,
    ignore_attr = TRUE
  )
})

test_that("icc-6", {
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  set.seed(12345)
  sleepstudy$grp <- sample.int(5, size = 180, replace = TRUE)
  sleepstudy$subgrp <- NA
  for (i in 1:5) {
    filter_group <- sleepstudy$grp == i
    sleepstudy$subgrp[filter_group] <-
      sample.int(30, size = sum(filter_group), replace = TRUE)
  }
  model <- lme4::lmer(
    Reaction ~ Days + (1 | grp) + (1 | Subject),
    data = sleepstudy
  )
  expect_equal(
    icc(model, by_group = TRUE),
    structure(
      list(
        Group = c("Subject", "grp"),
        ICC = c(0.5896587, 0.0016551)
      ),
      class = c("icc_by_group", "data.frame"),
      row.names = c(NA, -2L)
    ),
    tolerance = 0.05
  )
})


test_that("icc-7", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  m <- nlme::lme(Sepal.Length ~ Petal.Length, random = ~ 1 | Species, data = iris)
  out <- icc(m)
  expect_equal(out$ICC_adjusted, 0.9104331, tolerance = 0.01)
  expect_equal(out$ICC_unadjusted, 0.3109478, tolerance = 0.01)
})


test_that("icc, glmmTMB 1.1.9+", {
  skip_if_not_installed("glmmTMB")
  set.seed(101)
  dd <- data.frame(
    z = rnorm(1000),
    x1 = 1:1000,
    x2 = runif(1000, 0, 10),
    re = rep(1:20, each = 50)
  )
  dd <- transform(
    dd,
    x3 = as.factor(ifelse(
      x1 <= 500,
      "Low",
      sample(c("Middle", "High"), 1000, replace = TRUE)
    ))
  )
  dd <- transform(
    dd,
    x4 = as.factor(ifelse(
      x1 > 500,
      "High",
      sample(c("Absent", "Low"), 1000, replace = TRUE)
    ))
  )
  dd <- transform(dd, z = z + re * 5)
  expect_message({
    mod_TMB <- glmmTMB::glmmTMB(
      z ~ x1 + x2 + x3 + x4 + (1 | re),
      data = dd,
      start = list(theta = 3),
      control = glmmTMB::glmmTMBControl(rank_check = "adjust")
    )
  }, regexp = "dropping columns")
  expect_equal(
    icc(mod_TMB),
    data.frame(
      ICC_adjusted = 0.995480998331767,
      ICC_conditional = 0.244468078371849,
      ICC_unadjusted = 0.244468078371849
    ),
    ignore_attr = TRUE,
    tolerance = 1e-4
  )
  expect_equal(
    r2(mod_TMB),
    list(
      R2_conditional = c(`Conditional R2` = 0.998890233308478),
      R2_marginal = c(`Marginal R2` = 0.754422154936629)
    ),
    ignore_attr = TRUE,
    tolerance = 1e-4
  )
})

test_that("variance_decomposition() works per response for multivariate brms models", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")
  m <- insight::download_model("brms_mv_2")
  skip_if(is.null(m))
  set.seed(123)
  out <- variance_decomposition(m)
  expect_s3_class(out, "icc_decomposed_list")
  expect_named(out, c("mpg", "wt"))
  expect_output(print(out), "Response: mpg")
  for (r in names(out)) {
    # posterior predictive variances computed by hand for one response
    set.seed(123)
    ppd <- brms::posterior_predict(m, resp = r, summary = FALSE)
    ppd0 <- brms::posterior_predict(m, resp = r, re_formula = NA, summary = FALSE)
    v_total <- stats::median(apply(ppd, 1, stats::var))
    v_fixed <- stats::median(apply(ppd0, 1, stats::var))
    expect_s3_class(out[[r]], "icc_decomposed")
    # variances are positive, covariances between responses are not included
    expect_gt(attr(out[[r]], "var_total"), 0)
    expect_gt(attr(out[[r]], "var_rand_intercept"), 0)
    expect_equal(attr(out[[r]], "var_total"), v_total, tolerance = 0.1)
    expect_equal(attr(out[[r]], "var_rand_intercept"), v_fixed, tolerance = 0.1)
  }
  # the scale of the two responses differs (mpg vs. wt)
  expect_gt(attr(out$mpg, "var_total"), 10 * attr(out$wt, "var_total"))
})

test_that("variance_decomposition() for multivariate brms has plausible scale per response", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")
  m <- insight::download_model("brms_mv_2")
  skip_if(is.null(m))
  set.seed(1)
  out <- variance_decomposition(m)
  # the observed response variance bounds the predictive variance
  d <- insight::get_data(m)
  expect_lt(attr(out$mpg, "var_total"), 3 * stats::var(d$mpg))
  expect_gt(attr(out$mpg, "var_total"), 0.3 * stats::var(d$mpg))
  expect_lt(attr(out$wt, "var_total"), 3 * stats::var(d$wt))
  expect_gt(attr(out$wt, "var_total"), 0.3 * stats::var(d$wt))
})

test_that("variance_decomposition() handles addition terms in multivariate brms models", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")
  m <- insight::download_model("brms_mv_7")
  skip_if(is.null(m))
  re <- insight::find_random(m)
  set.seed(123)
  out <- variance_decomposition(m)
  expect_s3_class(out, "icc_decomposed_list")
  expect_named(out, names(re))
  expect_false(any(startsWith(names(out), "trials")))
  for (r in names(out)) {
    expect_gt(attr(out[[r]], "var_total"), 0)
  }
})

test_that("variance_decomposition() accepts `resp` for multivariate brms models", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")
  m <- insight::download_model("brms_mv_2")
  skip_if(is.null(m))
  set.seed(123)
  out <- variance_decomposition(m, resp = "mpg")
  expect_s3_class(out, "icc_decomposed")
  expect_identical(attr(out, "ranef"), "gear")
  expect_gt(attr(out, "var_total"), 0)
})

test_that("variance_decomposition() uses the brms response names and group per response", {
  skip_on_cran()
  skip_if_not_installed("brms")
  d <- mtcars
  d$mpg_x <- d$mpg
  d$wt_y <- d$wt
  m <- skip_if_fit_failed(brms::brm(
    brms::bf(mpg_x ~ wt + (1 | gear)) +
      brms::bf(wt_y ~ disp) +
      brms::bf(qsec ~ hp + (1 | carb)) +
      brms::set_rescor(FALSE),
    data = d,
    chains = 1,
    iter = 300,
    refresh = 0,
    silent = 2,
    seed = 1
  ))
  set.seed(1)
  out <- variance_decomposition(m)
  # brms removes underscores from response names; `wty` has no group-level terms
  expect_named(out, c("mpgx", "qsec"))
  expect_identical(attr(out$mpgx, "ranef"), "gear")
  expect_identical(attr(out$qsec, "ranef"), "carb")
})
