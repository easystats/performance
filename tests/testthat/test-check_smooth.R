test_that("check_smooth() works for gam models", {
  skip_if_not_installed("mgcv")
  set.seed(1)
  m <- mgcv::gam(
    Sepal.Length ~ s(Petal.Length, k = 3) + s(Petal.Width, k = 5),
    data = iris
  )
  out <- check_smooth(m)
  expect_s3_class(out, "check_smooth")
  expect_identical(out$Term, c("s(Petal.Length)", "s(Petal.Width)"))
  expect_named(out, c("Term", "k", "EDF", "k_index", "p"))
  expect_identical(out$k, c(2, 4))
  expect_true(all(out$EDF > 0 & out$EDF <= out$k))
  expect_output(print(out), "basis dimension")
})

test_that("check_smooth() flags a too small basis dimension", {
  skip_if_not_installed("mgcv")
  set.seed(2)
  d <- data.frame(x = runif(400))
  d$y <- sin(8 * pi * d$x) + rnorm(400, sd = 0.2)
  m <- mgcv::gam(y ~ s(x, k = 4), data = d)
  out <- check_smooth(m)
  expect_lt(out$k_index, 1)
  expect_lt(out$p, 0.05)
  expect_message(print(out), "too small")
})

test_that("check_smooth() errors without smooth terms", {
  skip_if_not_installed("mgcv")
  m <- mgcv::gam(Sepal.Length ~ Petal.Length, data = iris)
  expect_error(check_smooth(m), "no smooth terms")
})

test_that("check_smooth() reports when no smooth term can be assessed", {
  skip_if_not_installed("mgcv")
  m <- mgcv::gam(Sepal.Length ~ s(Species, bs = "re"), data = iris)
  out <- check_smooth(m)
  expect_true(all(is.na(out$k_index) & is.na(out$p)))
  expect_message(printed <- capture.output(print(out)), "unavailable for all smooth terms")
  expect_no_match(printed, "OK:", fixed = TRUE)
})

test_that("check_smooth() has no method for lm", {
  expect_error(check_smooth(lm(mpg ~ wt, mtcars)))
})
