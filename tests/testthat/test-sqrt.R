test_that("sqrt() transforms R2 of model_performance() into R", {
  m <- lm(mpg ~ disp * hp, data = mtcars)
  p <- model_performance(m)
  out <- sqrt(p)
  expect_s3_class(out, "performance_model")
  expect_named(out, sub("R2", "R", colnames(p), fixed = TRUE))
  expect_equal(out$R, sqrt(p$R2), ignore_attr = TRUE)
  expect_equal(out$R_adjusted, sqrt(p$R2_adjusted), ignore_attr = TRUE)
  expect_equal(out$RMSE, p$RMSE, ignore_attr = TRUE)
})

test_that("sqrt() transforms output of r2()", {
  m <- lm(mpg ~ disp * hp, data = mtcars)
  r <- r2(m)
  out <- sqrt(r)
  expect_named(out, c("R", "R_adjusted"))
  expect_identical(unname(out$R), sqrt(unname(r$R2)))
  expect_identical(unname(out$R_adjusted), sqrt(unname(r$R2_adjusted)))
  expect_identical(attr(out, "F"), attr(r, "F"))

  out <- sqrt(r2(m, ci = 0.95))
  expect_named(out, c("R", "R_adjusted"))
  expect_identical(unname(out$R[1]), sqrt(unname(r$R2)))

  # pseudo R2
  m <- glm(vs ~ wt, data = mtcars, family = binomial())
  expect_equal(
    unname(unlist(sqrt(r2(m)))),
    sqrt(unname(unlist(r2(m)))),
    ignore_attr = TRUE
  )
})

test_that("sqrt() transforms Nakagawa R2", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Sepal.Length ~ Petal.Length + (1 | Species), data = iris)
  r <- r2(m)
  out <- sqrt(r)
  expect_named(out, c("R_conditional", "R_marginal"))
  expect_identical(unname(out$R_marginal), sqrt(unname(r$R2_marginal)))
})
