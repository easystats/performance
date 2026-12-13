skip_on_cran()
skip_if_not_installed("rethinking")
skip_if_not_installed("cmdstanr")
skip_if_not_installed("posterior")
skip_if(is.null(cmdstanr::cmdstan_version(error_on_NA = FALSE)))
skip_if_not(is.function(get0("model_info.ulam", envir = asNamespace("insight"))))

set.seed(123)
n <- 60
d <- data.frame(x = stats::rnorm(n))
d$y <- 1 + 0.5 * d$x + stats::rnorm(n)
d$s <- stats::rbinom(n, 1, stats::plogis(-0.5 + d$x))

fit_ulam <- function(flist, data, ...) {
  out <- NULL
  utils::capture.output({
    out <- suppressMessages(suppressWarnings(rethinking::ulam(
      flist,
      data = data,
      chains = 2,
      iter = 600,
      refresh = 0,
      ...
    )))
  })
  out
}

m_gauss <- fit_ulam(
  alist(
    y ~ dnorm(mu, sigma),
    mu <- a + b * x, # nolint: implicit_assignment_linter.
    a ~ dnorm(0, 2),
    b ~ dnorm(0, 1),
    sigma ~ dexp(1)
  ),
  d[c("y", "x")],
  log_lik = TRUE
)

m_bern <- fit_ulam(
  alist(
    s ~ dbinom(1, p),
    logit(p) <- a + b * x, # nolint: implicit_assignment_linter.
    a ~ dnorm(0, 1.5),
    b ~ dnorm(0, 1)
  ),
  d[c("s", "x")]
)


test_that("check_predictions, ulam", {
  set.seed(1)
  out <- check_predictions(m_gauss, iterations = 20)
  expect_s3_class(out, "performance_pp_check")
  expect_identical(ncol(out), 21L)
  expect_equal(out$y, d$y, ignore_attr = TRUE)
  expect_identical(attr(out, "type"), "density")
  # simulated data are on the scale of the outcome
  expect_lt(abs(mean(as.matrix(out[1:20])) - mean(d$y)), 0.5)

  out <- check_predictions(m_bern, iterations = 20)
  expect_identical(attr(out, "type"), "discrete_interval")
  expect_true(all(unlist(out[1:20]) %in% c(0, 1)))

  # the model has 600 posterior draws, which are all used if more are requested
  out <- check_predictions(m_bern, iterations = 1000)
  expect_identical(ncol(out), 601L)
})


test_that("check_predictions, ulam with one iteration", {
  set.seed(1)
  out <- check_predictions(m_gauss, iterations = 1)
  expect_named(out, c("sim_1", "y"))
  expect_equal(out$y, d$y, ignore_attr = TRUE)
})

test_that("check_predictions, ulam without linear model", {
  # `rethinking::sim()` fails for models without a linear model, e.g.
  # `y ~ dnorm(mu, sigma)` with a prior for `mu`
  m <- m_gauss
  m@formula_parsed$link_funcs <- list()
  expect_error(check_predictions(m), "need a linear model")
  expect_error(check_model(m), "need a linear model")
})


test_that("check_model, ulam", {
  expect_message(
    check_model(m_gauss, verbose = FALSE),
    "cannot be converted to frequentist"
  )
  out <- suppressMessages(check_model(m_gauss, verbose = FALSE))
  expect_s3_class(out, "check_model")
  expect_named(out, "PP_CHECK")
})


test_that("model_performance, ulam", {
  out <- model_performance(m_gauss)
  expect_named(out, c("ELPD", "ELPD_SE", "LOOIC", "LOOIC_SE", "WAIC"))
  # same values as `rethinking::PSIS()` and `rethinking::WAIC()`, which need
  # *posterior* to be attached
  withr::local_package("posterior")
  psis <- suppressWarnings(rethinking::PSIS(m_gauss))
  waic <- suppressWarnings(rethinking::WAIC(m_gauss))
  expect_equal(out$LOOIC, psis$PSIS, tolerance = 1e-3)
  expect_equal(out$WAIC, waic$WAIC, tolerance = 1e-3)
  expect_warning(
    expect_null(model_performance(m_bern)),
    "log_lik = TRUE"
  )
})
