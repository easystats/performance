# Pearson residuals of a Poisson glm(), so this test does not need DHARMa
test_that("check_overdispersion, plot without simulated residuals", {
  skip_if_not_installed("see", minimum_version = "0.9.1")
  m <- glm(count ~ spray, data = InsectSprays, family = poisson)
  out <- check_overdispersion(m, residual_type = "normal")
  expect_false(isTRUE(attr(out, "simulated")))
  expect_s3_class(plot(out), "ggplot")
})

skip_if_not_installed("DHARMa", minimum_version = "0.5.2")

test_that("check_overdispersion, glmmTMB-poisson", {
  skip_if_not_installed("glmmTMB")
  skip_if_not(getRversion() >= "4.0.0")
  data(Salamanders, package = "glmmTMB")

  m1 <- glm(count ~ spp + mined, family = poisson, data = Salamanders)
  set.seed(123)
  out <- check_overdispersion(m1)
  expect_equal(
    out,
    structure(
      list(
        chisq_statistic = 1873.71012423995,
        dispersion_ratio = 2.94608510100621,
        residual_df = 636L,
        p_value = 3.26607509162696e-122
      ),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "m1"
    ),
    tolerance = 1e-2
  )
  expect_identical(
    capture.output(print(out)),
    c(
      "# Overdispersion test",
      "",
      "       dispersion ratio =    2.946",
      "  Pearson's Chi-Squared = 1873.710",
      "                p-value =  < 0.001",
      ""
    )
  )
  expect_message(capture.output(print(out)), "Overdispersion detected")

  set.seed(123)
  out <- check_overdispersion(simulate_residuals(m1))
  expect_equal(
    out,
    structure(
      list(dispersion_ratio = 3.92509001217762, p_value = 0),
      class = c("check_overdisp", "see_check_overdisp"),
      simulated = TRUE
    ),
    tolerance = 1e-2
  )
})


test_that("check_overdispersion, glmmTMB-poisson mixed", {
  skip_if_not_installed("glmmTMB")
  skip_if_not(getRversion() >= "4.0.0")

  data(Salamanders, package = "glmmTMB")

  m2 <- glmmTMB::glmmTMB(
    count ~ mined + spp + (1 | site),
    family = poisson,
    data = Salamanders
  )
  set.seed(123)
  expect_equal(
    check_overdispersion(m2, residual_type = "normal"),
    structure(
      list(
        chisq_statistic = 1475.87512547128,
        dispersion_ratio = 2.32421279601777,
        residual_df = 635L,
        p_value = 8.41489530177729e-69
      ),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "m2"
    ),
    tolerance = 1e-2
  )
  set.seed(123)
  expect_equal(
    check_overdispersion(m2),
    structure(
      list(dispersion_ratio = 3.04602746001768, p_value = 0),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "m2",
      simulated = TRUE
    ),
    tolerance = 1e-2
  )
})


test_that("check_overdispersion, zero-inflated and negbin", {
  skip_if_not_installed("glmmTMB")
  skip_if_not(getRversion() >= "4.0.0")
  data(Salamanders, package = "glmmTMB")

  m1 <- glmmTMB::glmmTMB(
    count ~ spp + mined,
    ziformula = ~ spp + mined,
    family = poisson,
    data = Salamanders
  )
  m2 <- glmmTMB::glmmTMB(
    count ~ spp + mined,
    family = poisson,
    data = Salamanders
  )
  m3 <- glmmTMB::glmmTMB(
    count ~ spp + mined,
    family = glmmTMB::nbinom1(),
    data = Salamanders
  )

  set.seed(123)
  expect_equal(
    check_overdispersion(m1),
    structure(
      list(dispersion_ratio = 1.9766326856788, p_value = 0),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "m1",
      simulated = TRUE
    ),
    tolerance = 1e-2,
    ignore_attr = TRUE
  )

  set.seed(123)
  expect_equal(
    check_overdispersion(m1, residual_type = "normal"),
    structure(
      list(
        chisq_statistic = 1027.18155565511,
        dispersion_ratio = 1.63563941983298,
        residual_df = 628L,
        p_value = 9.12825627359497e-22
      ),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "m1"
    ),
    tolerance = 1e-2,
    ignore_attr = TRUE
  )

  set.seed(123)
  expect_equal(
    check_overdispersion(m2, residual_type = "normal"),
    structure(
      list(
        chisq_statistic = 1873.7105986433,
        dispersion_ratio = 2.94608584692342,
        residual_df = 636L,
        p_value = 3.26556213101505e-122
      ),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "m1"
    ),
    tolerance = 1e-2,
    ignore_attr = TRUE
  )
  set.seed(123)
  expect_equal(
    check_overdispersion(m2),
    structure(
      list(dispersion_ratio = 3.92509006486562, p_value = 0),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "m2",
      simulated = TRUE
    ),
    tolerance = 1e-2,
    ignore_attr = TRUE
  )

  set.seed(123)
  expect_equal(
    check_overdispersion(m3, residual_type = "normal"),
    structure(
      list(
        chisq_statistic = 544.29641690291,
        dispersion_ratio = 0.857159711658125,
        residual_df = 635L,
        p_value = 0.996077528983478
      ),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "m3"
    ),
    tolerance = 1e-2,
    ignore_attr = TRUE
  )
  set.seed(123)
  expect_equal(
    check_overdispersion(m3),
    structure(
      list(dispersion_ratio = 1.18027855021855, p_value = 0.232),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "m3",
      simulated = TRUE
    ),
    tolerance = 1e-2,
    ignore_attr = TRUE
  )
})


test_that("check_overdispersion, MASS::negbin", {
  skip_if_not_installed("MASS")
  set.seed(3)
  mu <- rpois(500, lambda = 3)
  x <- rnorm(500, mu, mu * 3)
  x <- ceiling(x)
  x <- pmax(x, 0)
  m <- MASS::glm.nb(x ~ mu)
  out <- check_overdispersion(m)
  expect_equal(
    out,
    structure(
      list(dispersion_ratio = 0.433045538228065, p_value = 0),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "m",
      simulated = TRUE
    ),
    ignore_attr = TRUE,
    tolerance = 1e-2
  )
  expect_identical(
    capture.output(print(out)),
    c(
      "# Overdispersion test (using simulated residuals)",
      "",
      " dispersion ratio =   0.433",
      "          p-value = < 0.001",
      ""
    )
  )
  expect_message(capture.output(print(out)), "Underdispersion detected")

  # check that plot works
  skip_if_not_installed("see", minimum_version = "0.9.1")
  expect_s3_class(plot(out), "ggplot")
})


test_that("check_overdispersion, genpois", {
  skip_if_not_installed("glmmTMB")
  skip_if_not(getRversion() >= "4.0.0")
  data(Salamanders, package = "glmmTMB")

  model <- glmmTMB::glmmTMB(
    count ~ mined + spp + (1 | site),
    family = glmmTMB::genpois(),
    data = Salamanders
  )
  set.seed(123)
  expect_equal(
    check_overdispersion(model),
    structure(
      list(dispersion_ratio = 1.13739168026949, p_value = 0.344),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "model",
      simulated = TRUE
    ),
    tolerance = 1e-2
  )
  set.seed(123)
  expect_equal(
    check_overdispersion(model, residual_type = "normal"),
    structure(
      list(
        chisq_statistic = 473.48007461303,
        dispersion_ratio = 0.74681399781235,
        residual_df = 634L,
        p_value = 0.999999604566096
      ),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "model"
    ),
    tolerance = 1e-2
  )
})


test_that("check_overdispersion, glm can use normal residuals", {
  #fmt: skip
  dat <- data.frame(
    n = c(
      55, 59, 74, 7, 54, 54, 57, 48, 55, 57, 41,
      20, 13, 21, 13, 32, 38, 42, 37, 14, 19
    ),
    success = c(
      26, 35, 28, 6, 16, 35, 28, 21, 31, 10, 2, 9, 7,
      18, 1, 26, 28, 3, 17, 11, 17
    ),
    x = c(
      3.464, 1.599, 3.39, 3.047, 2.442, 1.777, 3.363,
      4.626, 2.701, 4.636, 3.622, 2.031, 1.666, 2.218, 3.338, 4.255,
      2.476, 4.727, 3.317, 3.925, 2.854
    )
  )

  mod1 <- glm(cbind(success, n - success) ~ x, data = dat, family = binomial)

  set.seed(123)
  out <- check_overdispersion(mod1, residual_type = "normal")
  expect_equal(
    out,
    structure(
      list(
        chisq_statistic = 137.09656611108,
        dispersion_ratio = 7.21560874268842,
        residual_df = 19L,
        p_value = 6.54224660869874e-20
      ),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "mod1"
    ),
    tolerance = 1e-2
  )

  set.seed(123)
  out <- check_overdispersion(mod1)
  expect_equal(
    out,
    structure(
      list(dispersion_ratio = 5.90654973536342, p_value = 0),
      class = c("check_overdisp", "see_check_overdisp"),
      object_name = "mod1",
      simulated = TRUE
    ),
    tolerance = 1e-2
  )
})


test_that("check_overdispersion, quasi families warn", {
  m_quasipois <- glm(
    DriversKilled ~ PetrolPrice,
    family = quasipoisson,
    data = Seatbelts
  )
  expect_warning(
    check_overdispersion(m_quasipois),
    "already estimates a\\s+dispersion\\s+parameter"
  )
  expect_no_warning(check_overdispersion(m_quasipois, verbose = FALSE))
})


test_that("check_overdispersion, print notes quasi families", {
  m_quasipois <- glm(
    DriversKilled ~ PetrolPrice,
    family = quasipoisson,
    data = Seatbelts
  )
  out <- check_overdispersion(m_quasipois, verbose = FALSE)
  expect_message(
    capture.output(print(out)),
    "Overdispersion detected\\..*dispersion"
  )
})


test_that("check_overdispersion, fixest_multi forwards verbose", {
  skip_if_not_installed("fixest")
  fixest::setFixest_nthreads(1)
  m_fixest_multi <- fixest::feglm(
    c(DriversKilled, VanKilled) ~ PetrolPrice,
    data = as.data.frame(Seatbelts),
    family = "quasipoisson"
  )
  expect_no_warning(check_overdispersion(m_fixest_multi, verbose = FALSE))
})


test_that("check_overdispersion, glm with na.exclude", {
  d <- as.data.frame(Seatbelts)
  d$PetrolPrice[c(3, 50, 120)] <- NA
  m_pois <- glm(
    DriversKilled ~ PetrolPrice,
    family = poisson,
    data = d,
    na.action = na.exclude
  )
  out <- check_overdispersion(m_pois)
  pearson_chisq <- sum(stats::residuals(m_pois, type = "pearson")^2, na.rm = TRUE)
  expect_equal(out$chisq_statistic, pearson_chisq, tolerance = 1e-2)
})


test_that("check_overdispersion, glm uses df.residual() with aliased coefficients", {
  d <- as.data.frame(Seatbelts)
  d$PetrolPrice2 <- 2 * d$PetrolPrice
  fit <- glm(DriversKilled ~ PetrolPrice + PetrolPrice2, quasipoisson, d)
  out <- check_overdispersion(fit, verbose = FALSE)
  expect_identical(out$residual_df, stats::df.residual(fit))
  expect_equal(out$dispersion_ratio, summary(fit)$dispersion, tolerance = 1e-2)
})


test_that("check_overdispersion, fixest uses df.residual() with fixed effects", {
  skip_if_not_installed("fixest")
  set.seed(2)
  d <- data.frame(x = rnorm(150), f = rep(1:10, 15))
  d$y <- rpois(150, exp(1 + 0.3 * d$x + d$f / 10))

  m_pois <- fixest::fepois(y ~ x | f, data = d)
  out <- check_overdispersion(m_pois)
  expect_identical(out$residual_df, stats::df.residual(m_pois))
})


test_that("check_overdispersion, glmx uses Pearson residuals of the fitted family", {
  skip_if_not_installed("glmx")
  skip_if_not_installed("MASS")

  set.seed(1)
  d <- data.frame(x = stats::runif(200, -1, 1))
  d$y <- stats::rnbinom(200, mu = exp(0 + 3 * d$x), size = 1)
  m_nb <- glmx::glmx(
    y ~ x,
    data = d,
    family = MASS::negative.binomial,
    xlink = "log",
    xstart = 0
  )
  m_ref <- MASS::glm.nb(y ~ x, data = d)
  expect_equal(
    check_overdispersion(m_nb)$chisq_statistic,
    sum(stats::residuals(m_ref, type = "pearson")^2),
    tolerance = 1e-2
  )

  m_noy <- glmx::glmx(
    y ~ x,
    data = d,
    family = MASS::negative.binomial,
    xlink = "log",
    xstart = 0,
    y = FALSE
  )
  expect_error(check_overdispersion(m_noy), "no stored response")

  set.seed(4)
  d <- data.frame(x = stats::rnorm(150))
  d$s <- stats::rbinom(150, 10, stats::plogis(0.3 + d$x))
  d$f <- 10 - d$s
  fam <- function(shape) stats::binomial(link = glmx::gosset(shape))
  m_binom <- glmx::glmx(
    cbind(s, f) ~ x,
    data = d,
    family = fam,
    xlink = "log",
    xstart = 0
  )
  m_ref <- glm(cbind(s, f) ~ x, data = d, family = m_binom$family$glm)
  expect_equal(
    check_overdispersion(m_binom)$chisq_statistic,
    sum(stats::residuals(m_ref, type = "pearson")^2),
    tolerance = 1e-8
  )

  d$b <- as.integer(d$s > 5)
  m_bern <- glmx::glmx(b ~ x, data = d, family = fam, xlink = "log", xstart = 0)
  expect_error(
    check_overdispersion(m_bern),
    "cannot be used for Bernoulli models"
  )

  set.seed(1)
  d <- data.frame(x = stats::runif(200, -1, 1))
  d$y <- stats::rpois(200, exp(1 + d$x))
  m_pois <- glmx::glmx(
    y ~ x,
    data = d,
    family = function(p) stats::poisson(link = stats::power(p)),
    xlink = "identity",
    xstart = 0.5
  )
  expect_error(
    check_overdispersion(m_pois),
    "only available for\\s+negative\\s+binomial\\s+and\\s+binomial\\s+families"
  )
})


test_that("check_overdispersion, glm errors without Pearson residuals", {
  m_pois <- glm(DriversKilled ~ PetrolPrice, family = poisson, data = Seatbelts)
  local_mocked_bindings(
    get_residuals = function(...) stop("no residuals", call. = FALSE),
    .package = "insight"
  )
  expect_error(
    check_overdispersion(m_pois),
    "Pearson residuals are not available for models of class `glm`"
  )
  expect_error(check_overdispersion(m_pois), "The error was: no residuals")

  withr::local_options(easystats_errors = TRUE)
  expect_error(check_overdispersion(m_pois), "^no residuals$")
})


test_that("check_overdispersion, svyglm keeps the observation-based df", {
  skip_if_not_installed("survey")
  data(api, package = "survey")
  des <- survey::svydesign(
    id = ~ dnum + snum,
    weights = ~pw,
    data = apiclus2,
    fpc = ~ fpc1 + fpc2
  )
  m_svy <- survey::svyglm(
    I(round(api00 / 10)) ~ ell + meals,
    design = des,
    family = poisson
  )
  out <- check_overdispersion(m_svy, residual_type = "normal")
  expect_identical(
    out$residual_df,
    as.integer(stats::nobs(m_svy) - length(stats::coef(m_svy)))
  )
})


test_that("check_overdispersion, merMod and negbin handle na.action = na.exclude", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("MASS")

  d <- lme4::cbpp
  d$incidence[1] <- NA

  m_omit <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = d,
    family = binomial,
    na.action = na.omit
  )
  m_excl <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = d,
    family = binomial,
    na.action = na.exclude
  )

  res_omit <- check_overdispersion(m_omit, residual_type = "normal")
  res_excl <- check_overdispersion(m_excl, residual_type = "normal")
  expect_false(is.na(res_excl$chisq_statistic))
  expect_equal(res_excl$chisq_statistic, res_omit$chisq_statistic, tolerance = 1e-6)
  expect_equal(res_excl$dispersion_ratio, res_omit$dispersion_ratio, tolerance = 1e-6)
  expect_equal(res_excl$p_value, res_omit$p_value, tolerance = 1e-6)

  d_nb <- MASS::quine
  d_nb$Days[1] <- NA
  nb_omit <- MASS::glm.nb(Days ~ Sex + Age, data = d_nb, na.action = na.omit)
  nb_excl <- MASS::glm.nb(Days ~ Sex + Age, data = d_nb, na.action = na.exclude)

  nb_res_omit <- check_overdispersion(nb_omit, residual_type = "normal")
  nb_res_excl <- check_overdispersion(nb_excl, residual_type = "normal")
  expect_false(is.na(nb_res_excl$chisq_statistic))
  expect_equal(nb_res_excl$chisq_statistic, nb_res_omit$chisq_statistic, tolerance = 1e-6)
})

test_that("check_overdispersion, pscl zeroinfl and hurdle", {
  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  m_zip <- pscl::zeroinfl(art ~ fem + mar | fem, data = bioChemists)
  for (m in list(
    m_zip,
    pscl::zeroinfl(art ~ fem + mar | fem, data = bioChemists, dist = "negbin"),
    pscl::hurdle(art ~ fem + mar, data = bioChemists),
    pscl::hurdle(art ~ fem + mar, data = bioChemists, dist = "negbin")
  )) {
    out <- check_overdispersion(m)
    expect_s3_class(out, "check_overdisp")
    chisq <- sum(stats::residuals(m, type = "pearson")^2)
    # the residual df count the theta parameter of negative binomial models
    rdf <- stats::df.residual(m)
    expect_identical(out$residual_df, rdf)
    expect_equal(out$chisq_statistic, chisq, tolerance = 1e-8)
    expect_equal(out$dispersion_ratio, chisq / rdf, tolerance = 1e-8)
    expect_equal(
      out$p_value,
      stats::pchisq(chisq, rdf, lower.tail = FALSE),
      tolerance = 1e-8
    )
  }

  # same Pearson test as for the zero-inflated Poisson model fitted with glmmTMB
  skip_if_not_installed("glmmTMB")
  m_tmb <- glmmTMB::glmmTMB(
    art ~ fem + mar,
    ziformula = ~fem,
    family = poisson,
    data = bioChemists
  )
  out <- check_overdispersion(m_zip)
  out_tmb <- check_overdispersion(m_tmb, residual_type = "normal")
  expect_equal(out$chisq_statistic, out_tmb$chisq_statistic, tolerance = 1e-4)
  expect_identical(out$residual_df, out_tmb$residual_df)
})
