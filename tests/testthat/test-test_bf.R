test_that("test_bd - lm", {
  skip_if_not_installed("bayestestR")
  m1 <- lm(Sepal.Length ~ Petal.Width * Species, data = iris)
  m2 <- lm(Sepal.Length ~ Petal.Width + Species, data = iris)
  m3 <- lm(Sepal.Length ~ Petal.Width, data = iris)

  rez <- test_bf(m1, m2, m3)
  expect_equal(rez$log_BF, c(NA, 3.30599, 8.23984), tolerance = 1e-3)
  expect_error(test_bf(m1), regex = "Not all objects", fixed = TRUE)
})
