# The QQ data of check_model() keep the observation of each residual: `Index`
# is the position in the model data (as in the influential observations data)
# and the row names are the observation names (easystats/performance#849).

skip_if_not_installed("see")

qq_data <- function(model, ...) {
  suppressMessages(check_model(model, check = "qq", panel = FALSE, ...))$QQ
}

test_that("QQ data of lm map each point to its residual", {
  d <- mtcars
  d$wt[3] <- NA
  m <- lm(mpg ~ wt + hp, data = d)
  qq <- qq_data(m)
  res <- stats::rstudent(m)
  expect_identical(dim(qq)[1L], length(res))
  expect_false(is.unsorted(qq$y))
  expect_identical(qq$y, unname(res[qq$Index]))
  expect_identical(rownames(qq), names(res)[qq$Index])
  expect_setequal(qq$Index, seq_along(res))
  # same index as the influential observations data
  infl <- check_model(m, check = "outliers", panel = FALSE)$INFLUENTIAL
  expect_identical(rownames(infl)[qq$Index], rownames(qq))
})

test_that("QQ data of glm and lmer map each point to its residual", {
  m <- glm(mpg ~ wt + hp, data = mtcars)
  qq <- qq_data(m)
  res <- stats::rstudent(m, type = "deviance")
  expect_equal(qq$y, unname(res[qq$Index]), tolerance = 1e-4)
  expect_identical(rownames(qq), names(res)[qq$Index])

  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  qq <- qq_data(m)
  res <- stats::residuals(m)
  expect_identical(qq$y, unname(res[qq$Index]))
  expect_identical(rownames(qq), names(res)[qq$Index])
})
