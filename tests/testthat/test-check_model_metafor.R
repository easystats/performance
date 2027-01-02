skip_if_not_installed("see", minimum_version = "0.9.1")
skip_if_not_installed("metafor")
skip_if_not_installed("metadat")

dat <- metafor::escalc(
  measure = "RR",
  ai = tpos,
  bi = tneg,
  ci = cpos,
  di = cneg,
  data = metadat::dat.bcg
)

test_that("check_model works for intercept-only rma.uni models", {
  m <- metafor::rma(yi, vi, data = dat)
  out <- check_model(m)
  expect_s3_class(out, "check_model")
  expect_named(out, c("QQ", "NORM", "INFLUENTIAL"))

  z <- stats::rstandard(m)$z
  expect_equal(out$QQ$y, sort(z), tolerance = 1e-8)
  expect_equal(
    out$INFLUENTIAL$Std_Residuals,
    as.numeric(z),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_equal(
    out$INFLUENTIAL$Hat,
    as.numeric(stats::hatvalues(m)),
    tolerance = 1e-8
  )
  expect_equal(
    out$INFLUENTIAL$Cooks_Distance,
    as.numeric(stats::cooks.distance(m)),
    tolerance = 1e-8
  )

  # same measures as in `stats::influence()`
  infl <- stats::influence(m)
  expect_equal(out$INFLUENTIAL$Cooks_Distance, as.numeric(infl$inf$cook.d), tolerance = 1e-8)
  expect_equal(out$INFLUENTIAL$Hat, as.numeric(infl$inf$hat), tolerance = 1e-8)
  expect_identical(
    out$INFLUENTIAL$Influential == "Influential",
    stats::pchisq(infl$inf$cook.d, df = m$p) > 0.5
  )
  expect_s3_class(plot(out), "patchwork")
})

test_that("check_model works for rma.uni models with moderators", {
  m <- metafor::rma(yi, vi, mods = ~ ablat + year, data = dat)
  out <- check_model(m)
  expect_named(out, c("VIF", "QQ", "NORM", "INFLUENTIAL"))
  expect_equal(out$QQ$y, sort(stats::rstandard(m)$z), tolerance = 1e-8)
  expect_equal(
    out$INFLUENTIAL$Cooks_Distance,
    as.numeric(stats::cooks.distance(m)),
    tolerance = 1e-8
  )
  expect_equal(out$INFLUENTIAL$Hat, as.numeric(stats::hatvalues(m)), tolerance = 1e-8)
  expect_identical(attr(out$INFLUENTIAL, "n_params"), 3L)

  vif_ref <- metafor::vif(m)$vifs
  expect_equal(
    out$VIF$y,
    as.numeric(vif_ref),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  expect_s3_class(plot(out), "patchwork")
})

test_that("check_model for a single moderator skips VIF and plots", {
  m <- metafor::rma(yi, vi, mods = ~ablat, data = dat)
  out <- check_model(m)
  expect_named(out, c("QQ", "NORM", "INFLUENTIAL"))
})

test_that("check_model errors for checks that do not apply to rma.uni", {
  m <- metafor::rma(yi, vi, data = dat)
  expect_error(check_model(m, check = "homogeneity"), regexp = "None of the requested")
})
