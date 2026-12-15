skip_if_not_installed("nlme")
skip_if_not_installed("reformulas")

test_that("check_predictions() works for lme models, #499", {
  m <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = nlme::Orthodont)
  set.seed(123)
  out <- check_predictions(m, iterations = 20)
  expect_s3_class(out, "performance_pp_check")
  expect_identical(ncol(out), 21L)
  expect_identical(nrow(out), nrow(nlme::Orthodont))
  expect_equal(out$y, nlme::Orthodont$distance, ignore_attr = TRUE)
  expect_false(anyNA(out))
})

test_that("check_predictions() simulates from the lme variance components, #499", {
  skip_if_not_installed("lme4")
  m <- nlme::lme(Reaction ~ Days, random = ~ Days | Subject, data = lme4::sleepstudy)
  set.seed(1)
  out <- check_predictions(m, iterations = 200)
  sims <- as.matrix(out[, setdiff(names(out), "y")])
  fixed <- as.numeric(predict(m, level = 0))
  # variance of simulated responses around the fixed predictions equals the
  # marginal variance: random effect variances plus residual variance
  vc <- as.matrix(nlme::getVarCov(m))
  z <- cbind(1, lme4::sleepstudy$Days)
  expected <- rowSums((z %*% vc) * z) + m$sigma^2
  expect_equal(unname(apply(sims - fixed, 1, var)), as.numeric(expected), tolerance = 0.2)
  expect_equal(unname(rowMeans(sims)), fixed, tolerance = 0.05)

  # no random effects: only residual variance
  out2 <- check_predictions(m, iterations = 200, re_formula = NA)
  sims2 <- as.matrix(out2[, setdiff(names(out2), "y")])
  expect_equal(mean(apply(sims2 - fixed, 1, var)), m$sigma^2, tolerance = 0.1)
  out3 <- check_predictions(m, iterations = 5, re_formula = ~0)
  expect_identical(ncol(out3), 6L)
})

test_that("check_predictions() works for nested lme models and transformed responses, #499", {
  m <- nlme::lme(
    log(distance) ~ age, random = ~ 1 | Subject, data = nlme::Orthodont
  )
  out <- check_predictions(m, iterations = 5)
  expect_true(all(out$sim_1 > 0))
  m2 <- nlme::lme(pixel ~ day, random = ~ 1 | Dog / Side, data = nlme::Pixel)
  expect_s3_class(check_predictions(m2, iterations = 5), "performance_pp_check")
})

test_that("check_predictions() gives informative errors for unsupported lme models, #499", {
  m <- nlme::lme(
    distance ~ age,
    random = ~ 1 | Subject,
    weights = nlme::varIdent(form = ~ 1 | Sex),
    data = nlme::Orthodont
  )
  expect_error(check_predictions(m), regex = "`weights`", fixed = TRUE)
  m <- nlme::lme(
    distance ~ age,
    random = ~ 1 | Subject,
    correlation = nlme::corAR1(),
    data = nlme::Orthodont
  )
  expect_error(check_predictions(m), regex = "correlation", fixed = TRUE)
  m <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = nlme::Orthodont)
  expect_error(check_predictions(m, re_formula = ~age), regex = "re_formula", fixed = TRUE)
})

test_that("check_predictions() uses `seed` for lme models, #499", {
  m <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = nlme::Orthodont)
  set.seed(1)
  out1 <- check_predictions(m, iterations = 5, seed = 42)
  state <- .Random.seed
  out2 <- check_predictions(m, iterations = 5, seed = 42)
  expect_identical(out1, out2)
  # as in `stats::simulate()`, `seed` leaves the random number stream unchanged
  expect_identical(.Random.seed, state)
})

test_that("check_model() includes the PP_CHECK panel for lme models, #499", {
  skip_if_not_installed("see")
  m <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = nlme::Orthodont)
  set.seed(1)
  out <- suppressWarnings(suppressMessages(check_model(m, verbose = FALSE)))
  expect_true("PP_CHECK" %in% names(out))
  expect_s3_class(out$PP_CHECK, "performance_pp_check")
})
