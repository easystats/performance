skip_on_cran()
skip_if_not_installed("gamm4")
skip_if_not_installed("lme4")
skip_if_not_installed("mgcv")

test_that("test_performance() reports one row and one model class per GAMM", {
  m1 <- suppressWarnings(gamm4::gamm4(
    Sepal.Length ~ s(Petal.Width),
    random = ~ (1 | Species),
    data = iris
  ))
  m2 <- lme4::lmer(Sepal.Length ~ poly(Petal.Width, 2) + (1 | Species), data = iris)
  out <- suppressWarnings(test_performance(m1, m2))
  expect_identical(colnames(out)[1:2], c("Name", "Model"))
  expect_identical(out$Name, c("m1", "m2"))
  expect_identical(out$Model, c("gamm4", "lmerMod"))
  expect_shape(out, nrow = 2L)

  out <- suppressWarnings(test_performance(m1, m2, include_formula = TRUE))
  expect_identical(out$Model[1], "gamm4(Sepal.Length ~ s(Petal.Width))")
  expect_identical(out$Model[2], insight::model_name(m2, include_formula = TRUE))
})

test_that("test_performance() for mgcv::gamm models", {
  m1 <- suppressWarnings(mgcv::gamm(
    Sepal.Length ~ s(Petal.Width),
    random = list(Species = ~1),
    data = iris
  ))
  m2 <- lme4::lmer(Sepal.Length ~ poly(Petal.Width, 2) + (1 | Species), data = iris)
  out <- suppressWarnings(test_performance(m1, m2))
  expect_identical(out$Name, c("m1", "m2"))
  expect_identical(out$Model, c("gamm", "lmerMod"))
  expect_shape(out, nrow = 2L)

  out <- suppressWarnings(test_performance(m1, m2, include_formula = TRUE))
  expect_identical(out$Model[1], "gamm(Sepal.Length ~ s(Petal.Width))")
})
