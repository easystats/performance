test_that("test_rmsea_equivalence() matches the noncentral chi-squared test", {
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa(
    "visual =~ x1 + x2 + x3; textual =~ x4 + x5 + x6; speed =~ x7 + x8 + x9",
    data = lavaan::HolzingerSwineford1939
  )
  out <- test_rmsea_equivalence(fit)
  expect_s3_class(out, "test_rmsea_equivalence")
  expect_named(out, c("Label", "Threshold", "RMSEA", "p", "Equivalent"))
  expect_identical(out$Label, c("excellent", "close", "fair", "mediocre"))

  fm <- lavaan::fitMeasures(fit, c("chisq", "df", "ntotal"))
  expected <- stats::pchisq(
    fm[["chisq"]], fm[["df"]],
    ncp = fm[["ntotal"]] * fm[["df"]] * out$Threshold^2
  )
  expect_equal(out$p, unname(expected), tolerance = 1e-3)
  expect_equal(out$RMSEA, rep(0.092, 4), tolerance = 1e-2)
  # p-values increase with the threshold, so no equivalence for this model
  expect_false(is.unsorted(-out$p))
  expect_false(any(out$Equivalent))
  expect_true(test_rmsea_equivalence(fit, c(a = 0.2))$Equivalent)
  expect_output(print(out), "Equivalence test")
})

test_that("test_rmsea_equivalence() validates input", {
  expect_error(test_rmsea_equivalence(lm(mpg ~ wt, mtcars)), "lavaan")
  skip_if_not_installed("lavaan")
  fit <- lavaan::cfa("f =~ x1 + x2 + x3", data = lavaan::HolzingerSwineford1939)
  expect_error(test_rmsea_equivalence(fit, thresholds = -1), "positive")
})
