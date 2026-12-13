# #327: check_model() errored for nls models ("undefined columns selected"); it works on upstream/main 9b6fbfb98 (fixed by the check_model refactor, exact commit not identified).
test_that("check_model() works for nls models", {
  skip_on_cran()
  skip_if_not_installed("see", minimum_version = "0.9.1")
  skip_if_not_installed("qqplotr")
  skip_if_not_installed("patchwork")
  dnase1 <- subset(DNase, Run == 1)
  m <- nls(density ~ SSlogis(log(conc), Asym, xmid, scal), dnase1)
  out <- expect_no_error(check_model(m, verbose = FALSE))
  expect_s3_class(out, "check_model")
  expect_true(all(c("QQ", "NORM", "NCV") %in% names(out)))
  expect_s3_class(plot(out), "patchwork")
})

# Fixed by easystats/performance#913 (eb6cd38b1), which made DHARMa simulated residuals the default for mixed models; #643 only added check_residuals(). Verified on upstream/main 9b6fbfb98 (dispersion ratio 1.02, p = 0.62).
test_that("check_overdispersion, glmer poisson with many groups uses simulated residuals (#464)", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("DHARMa", minimum_version = "0.6.0")
  set.seed(101)
  d <- data.frame(x = runif(1000), f = factor(sample(1:200, size = 1000, replace = TRUE)))
  suppressMessages(
    d$y <- simulate(
      ~ x + (1 | f),
      family = poisson,
      newdata = d,
      newparams = list(theta = 1, beta = c(0, 2))
    )[[1]]
  )
  m <- lme4::glmer(y ~ x + (1 | f), data = d, family = poisson)
  set.seed(1)
  out <- check_overdispersion(m)
  expect_true(isTRUE(attr(out, "simulated")))
  expect_gt(out$dispersion_ratio, 0.8)
  expect_lt(out$dispersion_ratio, 1.25)
  expect_gt(out$p_value, 0.05)
})

# No code change needed on upstream/main 9b6fbfb98: var.random is NA for the cbpp example because the herd variance is about 0 (singular fit, warned). The value of var.dispersion for beta-binomial models is not asserted: the dispersion variance is not validated (see ?icc).
test_that("icc and r2, betabinomial glmmTMB (#291)", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  n_g <- 30
  g <- factor(rep(seq_len(n_g), each = 20))
  x <- rnorm(length(g))
  p <- plogis(-0.5 + 0.5 * x + rnorm(n_g, 0, 1)[g])
  d <- data.frame(
    g,
    x,
    size = 20,
    y = rbinom(length(p), 20, rbeta(length(p), p * 5, (1 - p) * 5))
  )
  m <- glmmTMB::glmmTMB(
    cbind(y, size - y) ~ x + (1 | g),
    family = glmmTMB::betabinomial(),
    data = d
  )
  v <- insight::get_variance(m)
  expect_gt(v$var.random, 0)
  out <- icc(m)
  expect_true(all(is.finite(unlist(out))))
  expect_true(all(unlist(out) > 0 & unlist(out) < 1))
  expect_true(all(is.finite(unlist(r2(m)))))

  # singular fit: random effect variance is about zero, so ICC is NA with a warning
  data(cbpp, package = "lme4")
  m2 <- glmmTMB::glmmTMB(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    family = glmmTMB::betabinomial(),
    data = cbpp
  )
  expect_warning(out2 <- icc(m2), regexp = "singularity")
  expect_true(is.na(out2))
})
