test_that("r2 reports explained variance for each lavaan response", {
  skip_if_not_installed("lavaan")

  model <- lavaan::sem("mpg ~ cyl\nhp ~ am\nmpg ~~ 0*hp", data = mtcars)
  out <- r2(model, verbose = FALSE)
  expected <- c(
    mpg = summary(lm(mpg ~ cyl, data = mtcars))$r.squared,
    hp = summary(lm(hp ~ am, data = mtcars))$r.squared
  )

  expect_named(out, "R2")
  expect_equal(out$R2, expected, tolerance = 1e-6)
})

test_that("r2 keeps lavaan group and response labels", {
  skip_if_not_installed("lavaan")

  model <- lavaan::sem("mpg ~ cyl\nhp ~ wt\nmpg ~~ 0*hp", data = mtcars, group = "am")
  out <- r2(model, verbose = FALSE)
  data_am <- mtcars[mtcars$am == 1, ]
  expected <- c(
    mpg = summary(lm(mpg ~ cyl, data = data_am))$r.squared,
    hp = summary(lm(hp ~ wt, data = data_am))$r.squared
  )

  expect_named(out$R2, c("1", "0"))
  expect_named(out$R2[["0"]], c("mpg", "hp"))
  expect_equal(out$R2[["1"]], expected, tolerance = 1e-6)
})

test_that("r2 skips lavaan fits with unavailable R2", {
  skip_if_not_installed("lavaan")

  no_r2 <- lavaan::sem("mpg ~~ cyl", data = mtcars)
  incomplete <- suppressWarnings(
    lavaan::sem("mpg ~ cyl\nhp ~ wt", data = mtcars, control = list(iter.max = 1L))
  )

  expect_false(lavaan::lavInspect(incomplete, "converged"))
  expect_null(r2(no_r2, verbose = FALSE))
  expect_null(r2(incomplete, verbose = FALSE))
})
