test_that("test_wald - lm", {
  m1 <- lm(Sepal.Length ~ Petal.Width * Species, data = iris)
  m2 <- lm(Sepal.Length ~ Petal.Width + Species, data = iris)
  m3 <- lm(Sepal.Length ~ Petal.Width, data = iris)

  rez <- test_wald(m1, m2, m3)
  ref <- as.data.frame(anova(m1, m2, m3))

  expect_equal(rez$`F`, ref$`F`, tolerance = 1e-4)
  expect_equal(rez$p, ref$`Pr(>F)`, tolerance = 1e-4)

  # setting test = "LRT" is not expected, but should at least not fail
  expect_warning({
    rez <- test_wald(m1, m2, test = "LRT")
  }, regexp = "supported models")
  expect_identical(rez$Name, c("..1", "..2"))

  # Reversed
  m3 <- m1
  m1 <- lm(Sepal.Length ~ Petal.Width, data = iris)

  rez <- test_wald(m1, m2, m3)
  ref <- as.data.frame(anova(m1, m2, m3))

  expect_equal(rez$`F`, ref$`F`, tolerance = 1e-4)
  expect_equal(rez$p, ref$`Pr(>F)`, tolerance = 1e-4)
})

test_that("test_wald - glm", {
  m1 <- glm(vs ~ disp + hp + drat, data = mtcars, family = "binomial")
  m2 <- glm(vs ~ disp + hp, data = mtcars, family = "binomial")
  m3 <- glm(vs ~ disp, data = mtcars, family = "binomial")

  expect_message({
    rez <- test_wald(m1, m2, m3)
  }, regexp = "Using Wald")
  ref <- as.data.frame(anova(m1, m2, m3, test = "LRT"))

  expect_equal(rez$Chi2, abs(ref$Deviance), tolerance = 1e-4)
  expect_equal(rez$p, ref$`Pr(>Chi)`, tolerance = 1e-4)
})

test_that("test_wald - Cohen's f2 for nested models (#197)", {
  skip_if_not_installed("effectsize")
  m1 <- lm(mpg ~ ., data = mtcars)
  m2 <- lm(mpg ~ cyl + vs, data = mtcars)

  expect_null(test_wald(m2, m1)$Cohens_f2)

  rez <- test_wald(m2, m1, f2 = TRUE, ci = 0.9)
  ref <- effectsize::cohens_f_squared(
    m2,
    model2 = m1,
    alternative = "two.sided",
    ci = 0.9
  )
  expect_true(is.na(rez$Cohens_f2[1]))
  expect_equal(rez$Cohens_f2[2], ref$Cohens_f2_partial, tolerance = 1e-4)
  expect_equal(rez$CI_low_f2[2], ref$CI_low, tolerance = 1e-4)
  expect_equal(rez$CI_high_f2[2], ref$CI_high, tolerance = 1e-4)
})

test_that("test_wald - glm with estimated dispersion (#1135)", {
  # Gamma GLM uses Pearson dispersion estimate, matching anova(test = "F")
  g1 <- glm(mpg ~ wt, family = Gamma("log"), data = mtcars)
  g2 <- glm(mpg ~ wt + qsec, family = Gamma("log"), data = mtcars)
  rez_gamma <- test_wald(g1, g2)
  ref_gamma <- as.data.frame(anova(g1, g2, test = "F"))
  expect_equal(rez_gamma$`F`, ref_gamma$`F`, tolerance = 1e-4)
  expect_equal(rez_gamma$p, ref_gamma$`Pr(>F)`, tolerance = 1e-4)

  # Reversed order
  rez_gamma_rev <- test_wald(g2, g1)
  ref_gamma_rev <- as.data.frame(anova(g2, g1, test = "F"))
  expect_equal(rez_gamma_rev$`F`, ref_gamma_rev$`F`, tolerance = 1e-4)
  expect_equal(rez_gamma_rev$p, ref_gamma_rev$`Pr(>F)`, tolerance = 1e-4)

  # Quasi-Poisson GLM
  qp1 <- glm(cyl ~ wt, family = quasipoisson(), data = mtcars)
  qp2 <- glm(cyl ~ wt + qsec, family = quasipoisson(), data = mtcars)
  rez_qp <- test_wald(qp1, qp2)
  ref_qp <- as.data.frame(anova(qp1, qp2, test = "F"))
  expect_equal(rez_qp$`F`, ref_qp$`F`, tolerance = 1e-4)
  expect_equal(rez_qp$p, ref_qp$`Pr(>F)`, tolerance = 1e-4)

  # Quasi-binomial GLM runs F-test rather than redirecting to empty LRT
  qb1 <- glm(am ~ hp, family = quasibinomial(), data = mtcars)
  qb2 <- glm(am ~ hp + qsec, family = quasibinomial(), data = mtcars)
  expect_no_message({
    rez_qb <- test_wald(qb1, qb2)
  })
  ref_qb <- as.data.frame(anova(qb1, qb2, test = "F"))
  expect_equal(rez_qb$`F`, ref_qb$`F`, tolerance = 1e-4)
  expect_equal(rez_qb$p, ref_qb$`Pr(>F)`, tolerance = 1e-4)
})
