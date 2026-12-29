test_that("check_zeroinflation", {
  skip_if_not_installed("glmmTMB")
  set.seed(123)
  data(Salamanders, package = "glmmTMB")
  m <- glm(count ~ spp + mined, family = poisson, data = Salamanders)

  expect_equal(
    check_zeroinflation(m),
    structure(
      list(
        predicted.zeros = 298,
        observed.zeros = 387L,
        ratio = 0.770025839793282,
        tolerance = 0.05,
        weighted = FALSE
      ),
      class = "check_zi"
    ),
    tolerance = 1e-3
  )
})


test_that("check_zeroinflation, glmmTMB with and without zero-inflation component", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  set.seed(123)
  data(Salamanders, package = "glmmTMB")

  # no zero-inflation model
  m <- glmmTMB::glmmTMB(count ~ spp + mined, family = poisson, data = Salamanders)

  expect_equal(
    check_zeroinflation(m),
    structure(
      list(
        predicted.zeros = 298,
        observed.zeros = 387L,
        ratio = 0.770025839793282,
        tolerance = 0.05,
        weighted = FALSE
      ),
      class = "check_zi"
    ),
    tolerance = 1e-3
  )

  # zero-inflation model
  m <- glmmTMB::glmmTMB(
    count ~ spp + mined,
    ziformula = ~ spp + mined,
    family = poisson,
    data = Salamanders
  )

  set.seed(123)
  expect_equal(
    check_zeroinflation(m),
    structure(
      list(
        predicted.zeros = 388,
        observed.zeros = 387L,
        ratio = 1.00372093023256,
        tolerance = 0.1,
        p.value = 1
      ),
      class = "check_zi"
    ),
    tolerance = 1e-3
  )
})


test_that("check_zeroinflation, glmer.nb", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  set.seed(101)
  data(Salamanders, package = "glmmTMB")
  dd <- expand.grid(
    f1 = factor(1:3),
    f2 = LETTERS[1:2],
    g = 1:9,
    rep = 1:15,
    KEEP.OUT.ATTRS = FALSE
  )
  mu <- 5 * (-4 + with(dd, as.integer(f1) + 4 * as.numeric(f2)))
  dd$y <- rnbinom(nrow(dd), mu = mu, size = 0.5)
  dat2 <<- dd
  suppressMessages({
    m <- lme4::glmer.nb(y ~ f1 * f2 + (1 | g), data = dat2, verbose = FALSE)
  })

  expect_equal(
    check_zeroinflation(m),
    structure(
      list(
        predicted.zeros = 153,
        observed.zeros = 155L,
        ratio = 0.986916129032258,
        tolerance = 0.1,
        p.value = 0.904
      ),
      class = "check_zi"
    ),
    tolerance = 1e-2
  )
})


test_that("check_zeroinflation, glmmTMB nbinom", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  skip_on_cran()

  data(Salamanders, package = "glmmTMB")
  m <- glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    family = glmmTMB::nbinom1(),
    data = Salamanders
  )
  set.seed(1234)
  expect_equal(
    check_zeroinflation(m),
    structure(
      list(
        predicted.zeros = 386,
        observed.zeros = 387L,
        ratio = 0.996196382428941,
        tolerance = 0.1,
        p.value = 0.952
      ),
      class = "check_zi"
    ),
    tolerance = 1e-3
  )
})


test_that("check_zeroinflation, MASS::negbin", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  set.seed(3)
  mu <- rpois(500, lambda = 3)
  x <- rnorm(500, mu, mu * 3)
  x <- ceiling(x)
  x <- pmax(x, 0)
  m <- MASS::glm.nb(x ~ mu)
  expect_equal(
    check_zeroinflation(m),
    structure(
      list(
        predicted.zeros = 178,
        observed.zeros = 202L,
        ratio = 0.88,
        tolerance = 0.1,
        p.value = 0.032
      ),
      class = "check_zi"
    ),
    ignore_attr = TRUE,
    tolerance = 1e-2
  )
})


test_that("check_zeroinflation, genpois", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  skip_if_not(getRversion() >= "4.0.0")
  data(Salamanders, package = "glmmTMB")

  model <- glmmTMB::glmmTMB(
    count ~ mined + spp + (1 | site),
    family = glmmTMB::genpois(),
    data = Salamanders
  )
  expect_equal(
    check_zeroinflation(model),
    structure(
      list(
        predicted.zeros = 382,
        observed.zeros = 387L,
        ratio = 0.988082687338501,
        tolerance = 0.1,
        p.value = 0.664
      ),
      class = "check_zi"
    ),
    tolerance = 1e-2,
    ignore_attr = TRUE
  )
})

test_that("check_zeroinflation, pscl zeroinfl and hurdle", {
  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  m1 <- pscl::zeroinfl(art ~ fem + mar | fem, data = bioChemists)
  m2 <- pscl::zeroinfl(art ~ fem + mar | fem, data = bioChemists, dist = "negbin")
  m3 <- pscl::hurdle(art ~ fem + mar, data = bioChemists)

  # expected zeros of zero-inflated models: sum of p + (1 - p) * f(0)
  out <- check_zeroinflation(m1)
  expect_s3_class(out, "check_zi")
  expect_equal(out$observed.zeros, sum(bioChemists$art == 0))
  p_zero <- stats::predict(m1, type = "zero")
  mu <- stats::predict(m1, type = "count")
  expect_equal(
    out$predicted.zeros,
    sum(p_zero + (1 - p_zero) * stats::dpois(0, mu)),
    tolerance = 1e-4
  )

  out <- check_zeroinflation(m2)
  p_zero <- stats::predict(m2, type = "zero")
  mu <- stats::predict(m2, type = "count")
  f_zero <- stats::dnbinom(0, size = m2$theta, mu = mu)
  expect_equal(out$predicted.zeros, sum(p_zero + (1 - p_zero) * f_zero), tolerance = 1e-4)

  # a binomial zero part with an intercept reproduces the observed zeros
  out <- check_zeroinflation(m3)
  expect_s3_class(out, "check_zi")
  expect_equal(out$observed.zeros, sum(bioChemists$art == 0))
  expect_equal(out$ratio, 1, tolerance = 1e-2)
})


test_that("check_zeroinflation, negative binomial models from fixest and glmx", {
  skip_if_not_installed("fixest")
  skip_if_not_installed("glmx")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("MASS")
  data(Salamanders, package = "glmmTMB")
  models <- list(
    fixest::fenegbin(count ~ mined + spp, data = Salamanders),
    fixest::fenegbin(count ~ mined | spp, data = Salamanders),
    fixest::femlm(count ~ mined + spp, data = Salamanders, family = "negbin"),
    glmx::glmx(
      count ~ mined + spp,
      data = Salamanders,
      family = MASS::negative.binomial,
      xlink = "log",
      xstart = 0
    )
  )
  for (m in models) {
    out <- check_zeroinflation(m)
    expect_s3_class(out, "check_zi")
    expect_equal(out$observed.zeros, sum(Salamanders$count == 0), tolerance = 1e-4)
    mu <- stats::fitted(m)
    theta <- if (inherits(m, "fixest")) m$theta else exp(stats::coef(m, model = "extra"))
    expect_equal(
      out$predicted.zeros,
      sum(stats::dnbinom(0, size = theta, mu = mu)),
      tolerance = 1e-4
    )
    # the Poisson distribution predicts fewer zeros
    expect_gt(out$predicted.zeros, sum(stats::dpois(0, mu)))
  }

  # Poisson models keep the Poisson distribution
  m <- fixest::fepois(count ~ mined + spp, data = Salamanders)
  out <- check_zeroinflation(m)
  expect_equal(
    out$predicted.zeros,
    sum(stats::dpois(0, stats::fitted(m))),
    tolerance = 1e-4
  )
})


test_that("check_zeroinflation validates the negative binomial dispersion", {
  for (theta in list(NULL, NA_real_, Inf, 0, -1, c(1, 2), "1")) {
    model <- structure(list(theta = theta), class = "fixest")
    expect_error(.negbin_theta(model), "dispersion parameter `theta`", fixed = TRUE)
  }
})


test_that("negative binomial dispersion extraction is limited to supported classes", {
  expect_null(.negbin_theta(list(theta = 1)))
})

test_that("check_zeroinflation() can weight zero counts, #475", {
  set.seed(1)
  d <- data.frame(y = rpois(100, 2), x = rnorm(100), w = runif(100, 1, 5))
  m <- glm(y ~ x, family = poisson, data = d, weights = w)
  unweighted <- check_zeroinflation(m)
  weighted <- check_zeroinflation(m, weighted = TRUE)
  expect_equal(unweighted$observed.zeros, sum(d$y == 0), tolerance = 1e-4)
  expect_equal(weighted$observed.zeros, sum(d$w * (d$y == 0)), tolerance = 1e-4)
  expect_equal(weighted$predicted.zeros, sum(d$w * dpois(0, fitted(m))), tolerance = 1e-4)
  # printing: non-integer weighted counts use two decimals, integer counts none
  expect_output(
    print(weighted),
    sprintf("Observed zeros: %.2f", weighted$observed.zeros),
    fixed = TRUE
  )
  expect_output(
    print(unweighted),
    sprintf("Observed zeros: %i", unweighted$observed.zeros),
    fixed = TRUE
  )
})

test_that("check_zeroinflation() weights zeroinfl and hurdle models", {
  skip_if_not_installed("pscl")
  set.seed(1)
  d <- data.frame(y = rpois(50, 1), x = rnorm(50), w = rep(1:4, length.out = 50))
  long <- d[rep(seq_len(nrow(d)), d$w), ]
  for (fun in list(pscl::zeroinfl, pscl::hurdle)) {
    m <- fun(y ~ x | 1, data = d, weights = w)
    ref <- check_zeroinflation(fun(y ~ x | 1, data = long))
    out <- check_zeroinflation(m, weighted = TRUE)
    expect_identical(out$observed.zeros, sum(d$w * (d$y == 0)))
    expect_equal(out$observed.zeros, ref$observed.zeros)
    expect_equal(out$predicted.zeros, ref$predicted.zeros)
  }
})

test_that("check_zeroinflation() works with na.exclude", {
  set.seed(1)
  d <- data.frame(y = rpois(50, 1), x = rnorm(50), w = rep(1:4, length.out = 50))
  d$x[3] <- NA
  m <- glm(y ~ x, poisson, d, weights = w, na.action = na.exclude)
  mu <- stats::na.omit(fitted(m))
  expect_equal(
    check_zeroinflation(m)$predicted.zeros,
    sum(dpois(0, mu)),
    tolerance = 1e-4
  )
  expect_equal(
    check_zeroinflation(m, weighted = TRUE)$predicted.zeros,
    sum(d$w[-3] * dpois(0, mu)),
    tolerance = 1e-4
  )
  skip_if_not_installed("pscl")
  m <- pscl::zeroinfl(y ~ x | 1, data = d, na.action = na.exclude)
  expect_false(is.na(check_zeroinflation(m)$predicted.zeros))
})
