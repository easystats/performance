skip_if_not_installed("glmtoolbox")

test_that("check_collinearity, glmgee", {
  set.seed(999)
  n_id <- 40
  dat <- data.frame(
    id = rep(seq_len(n_id), each = 20),
    x1 = rnorm(n_id * 20),
    f1 = factor(sample(c("A", "B", "C"), n_id * 20, replace = TRUE)),
    f2 = factor(sample(c("P", "Q"), n_id * 20, replace = TRUE))
  )
  dat$y <- rbinom(nrow(dat), 1, plogis(0.3 * dat$x1 + 0.5 * (dat$f2 == "Q")))
  form <- y ~ x1 * f1 * f2

  m_glm <- glm(form, data = dat, family = binomial())
  m_ind <- glmtoolbox::glmgee(
    form, id = id, data = dat, family = binomial(), corstr = "independence"
  )
  m_exc <- glmtoolbox::glmgee(
    form, id = id, data = dat, family = binomial(), corstr = "exchangeable"
  )

  ref <- check_collinearity(m_glm, verbose = FALSE)
  # model-based matrix of independence GEE equals the matrix of the glm
  out <- check_collinearity(m_ind, vcov = "model", verbose = FALSE)
  expect_equal(out$VIF, ref$VIF, tolerance = 1e-4)
  expect_equal(out$Term, ref$Term, tolerance = 1e-12)

  # default keeps the robust matrix
  expect_equal(
    check_collinearity(m_exc, verbose = FALSE),
    check_collinearity(m_exc, vcov = "robust", verbose = FALSE),
    tolerance = 1e-12
  )
  expect_false(isTRUE(all.equal(
    check_collinearity(m_exc, verbose = FALSE)$VIF,
    check_collinearity(m_exc, vcov = "model", verbose = FALSE)$VIF
  )))
  expect_error(check_collinearity(m_exc, vcov = "abc"), regexp = "Invalid option")
})
