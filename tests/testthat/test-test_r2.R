test_that("test_r2 returns R2 differences and F-test", {
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  m3 <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  out <- test_r2(m1, m2, m3, ci = NULL)
  expect_s3_class(out, "test_performance")
  expect_identical(colnames(out), c("Name", "Model", "R2", "R2_delta", "df_diff", "F", "p"))
  expect_equal(
    out$R2,
    c(summary(m1)$r.squared, summary(m2)$r.squared, summary(m3)$r.squared),
    tolerance = 1e-6
  )
  expect_equal(out$R2_delta, c(NA, diff(out$R2)), tolerance = 1e-6)
  # p-values equal the sequential F-tests from anova()
  expect_equal(out$p[2:3], anova(m1, m2, m3)[["Pr(>F)"]][2:3], tolerance = 1e-6)
})

test_that("test_r2 bootstrap interval", {
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  set.seed(123)
  out <- test_r2(m1, m2, iterations = 100)
  expect_true(all(c("CI_low", "CI_high") %in% colnames(out)))
  expect_true(is.na(out$CI_low[1]))
  expect_lte(out$CI_low[2], out$CI_high[2])
  expect_gt(out$CI_low[2], 0)
  set.seed(123)
  expect_equal(test_r2(m1, m2, iterations = 100), out, tolerance = 1e-12)
})

test_that("test_r2 errors for non-linear or non-nested models", {
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ hp, data = mtcars)
  expect_error(test_r2(m1, m2, ci = NULL))
  g1 <- glm(am ~ wt, data = mtcars, family = binomial())
  g2 <- glm(am ~ wt + hp, data = mtcars, family = binomial())
  expect_error(test_r2(g1, g2, ci = NULL))
})
