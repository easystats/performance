

test_that("performance_pcp() is not computed for proportion responses", {
  set.seed(1)
  d <- data.frame(x = rnorm(40), n = sample(5:20, 40, TRUE))
  d$s <- stats::rbinom(40, d$n, stats::plogis(d$x))
  m <- glm(s / n ~ x, family = binomial(), data = d, weights = n)
  expect_null(performance_pcp(m, verbose = FALSE))
  expect_false("PCP" %in% names(model_performance(m, verbose = FALSE)))
  m2 <- glm(am ~ wt, family = binomial(), data = mtcars)
  expect_equal(performance_pcp(m2)$pcp_model, 0.8186, tolerance = 1e-3)
})
