test_that("r2_nagelkerke", {
  model <- glm(vs ~ wt + mpg, data = mtcars, family = "binomial")
  expect_equal(
    r2_nagelkerke(model),
    c(`Nagelkerke's R2` = 0.589959301837163),
    tolerance = 1e-3
  )
  expect_equal(
    r2(model),
    list(R2_Tjur = c(`Tjur's R2` = 0.477692621360749)),
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
})

skip_if_not_installed("withr")

test_that("r2_nagelkerke", {
  skip_if_not_installed("MASS")
  withr::with_options(
    list(contrasts = c("contr.treatment", "contr.poly")),
    {
      data(housing, package = "MASS")
      model <- MASS::polr(Sat ~ Infl + Type + Cont, weights = Freq, data = housing)
      expect_equal(
        r2_nagelkerke(model),
        c(`Nagelkerke's R2` = 0.1084083),
        tolerance = 1e-3
      )
    }
  )
})

test_that("r2_nagelkerke, multinom, correct base-model with NA", {
  skip_on_cran()
  skip_if_not_installed("nnet")

  n_obs <- 1000
  softmax <- function(x) {
    exp(x - max(x)) / sum(exp(x - max(x)))
  }
  sample_y <- function(x) {
    sample.int(3, size = 1, prob = softmax(c(0.25 * x, -0.1 * x, 0 * x)))
  }
  set.seed(123)
  sim_df <- data.frame(x = rnorm(n_obs, 0, 1), y = NA)

  for (i in seq_len(nrow(sim_df))) {
    sim_df$y[i] <- sample_y(sim_df$x[i])
  }

  sim_df$x[1:500] <- NA
  sim_df2 <- sim_df[!is.na(sim_df$x), ]

  m1 <- nnet::multinom(y ~ x, data = sim_df, trace = FALSE)
  m2 <- nnet::multinom(y ~ x, data = sim_df2, trace = FALSE)

  out1 <- r2_nagelkerke(m1)
  out2 <- r2_nagelkerke(m2)
  expect_equal(out1, out2, tolerance = 1e-4, ignore_attr = TRUE)

  out1 <- r2_mcfadden(m1)
  out2 <- r2_mcfadden(m2)
  expect_equal(out1$R2, out2$R2, tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("r2_nagelkerke.DirichletRegModel does not dispatch to r2_coxsnell.clm", {
  expect_false(identical(
    utils::getS3method("r2_nagelkerke", "DirichletRegModel"),
    utils::getS3method("r2_coxsnell", "clm")
  ))
})

test_that("R2 for DirichletRegModel uses an intercept-only null model", {
  skip_if_not_installed("DirichletReg")
  # needs `insight::null_model()` support for DirichletRegModel
  data(ArcticLake, package = "DirichletReg")
  ArcticLake$Y <- suppressWarnings(DirichletReg::DR_data(ArcticLake[, 1:3]))
  m_common <- DirichletReg::DirichReg(Y ~ depth, ArcticLake, model = "common")
  m_alt <- DirichletReg::DirichReg(Y ~ depth | depth, ArcticLake, model = "alternative")
  m_null <- DirichletReg::DirichReg(Y ~ 1, ArcticLake, model = "common")
  m_null_alt <- DirichletReg::DirichReg(Y ~ 1 | depth, ArcticLake, model = "alternative")
  skip_if(
    !isTRUE(all.equal(
      as.numeric(logLik(insight::null_model(m_common))),
      as.numeric(logLik(m_null)),
      tolerance = 1e-4
    ))
  )

  # Cox & Snell's R2 by hand, from the log-likelihood of the null model
  n <- nrow(ArcticLake)
  expected_common <- 1 - exp(-2 * (as.numeric(logLik(m_common)) - as.numeric(logLik(m_null))) / n)
  expected_alt <- 1 - exp(-2 * (as.numeric(logLik(m_alt)) - as.numeric(logLik(m_null_alt))) / n)
  expect_equal(as.numeric(r2_coxsnell(m_common)), expected_common, tolerance = 1e-4)
  expect_equal(as.numeric(r2_coxsnell(m_alt)), expected_alt, tolerance = 1e-4)

  # the log-likelihood of Dirichlet models is a log density and positive here,
  # so Nagelkerke's R2 is not defined
  expect_warning(expect_null(r2_nagelkerke(m_common)), "non-negative")
  expect_warning(expect_null(r2_nagelkerke(m_alt)), "non-negative")
})

test_that("r2 for DirichletRegModel is the squared correlation of proportions", {
  skip_if_not_installed("DirichletReg")
  data(ArcticLake, package = "DirichletReg")
  ArcticLake$Y <- suppressWarnings(DirichletReg::DR_data(ArcticLake[, 1:3]))
  m_common <- DirichletReg::DirichReg(Y ~ depth, ArcticLake, model = "common")
  m_alt <- DirichletReg::DirichReg(Y ~ depth | depth, ArcticLake, model = "alternative")

  for (m in list(m_common, m_alt)) {
    obs <- unclass(ArcticLake$Y)[, 1:3]
    fit <- stats::fitted(m)
    for (method in c("spearman", "pearson")) {
      expected <- vapply(
        1:3,
        function(i) stats::cor(obs[, i], fit[, i], method = method)^2,
        numeric(1)
      )
      out <- r2(m, method = method)
      expect_equal(unname(out$R2_categories), expected, tolerance = 1e-8)
      expect_named(out$R2_categories, c("sand", "silt", "clay"))
      expect_equal(unname(out$R2), mean(expected), tolerance = 1e-8)
    }
    # default is Spearman's correlation, as in Riera et al. (2025)
    expect_identical(r2(m)$R2, r2(m, method = "spearman")$R2)
    expect_output(print(r2(m)), "Dirichlet R2")
  }
})

test_that("r2_mcfadden for DirichletRegModel is NA for positive log-likelihoods", {
  skip_if_not_installed("DirichletReg")
  # The density of a Dirichlet distribution with 3 categories is mostly above 1
  # (the simplex has area 1/2), so log-likelihoods are positive here. No fitted
  # model with negative log-likelihood could be constructed.
  data(ArcticLake, package = "DirichletReg")
  ArcticLake$Y <- suppressWarnings(DirichletReg::DR_data(ArcticLake[, 1:3]))
  m <- DirichletReg::DirichReg(Y ~ depth, ArcticLake, model = "common")
  expect_warning(r2_mcfadden(m), "positive log-likelihoods")
  out <- r2_mcfadden(m, verbose = FALSE)
  expect_true(is.na(out$R2))
  expect_true(is.na(out$R2_adjusted))
  expect_silent(r2_mcfadden(m, verbose = FALSE))
})

test_that("r2_coxsnell for DirichletRegModel matches the hand computation", {
  skip_if_not_installed("DirichletReg")
  skip_if(
    is.null(utils::getS3method(
      "null_model",
      "DirichletRegModel",
      optional = TRUE,
      envir = asNamespace("insight")
    )),
    "insight has no `null_model()` method for DirichletRegModel"
  )
  data(ArcticLake, package = "DirichletReg")
  ArcticLake$Y <- suppressWarnings(DirichletReg::DR_data(ArcticLake[, 1:3]))
  m <- DirichletReg::DirichReg(Y ~ depth, ArcticLake, model = "common")
  m_null <- DirichletReg::DirichReg(Y ~ 1, ArcticLake, model = "common")
  expected <- 1 - exp(-2 * (as.numeric(logLik(m)) - as.numeric(logLik(m_null))) / nrow(ArcticLake))
  expect_equal(as.numeric(r2_coxsnell(m)), expected, tolerance = 1e-4)
})

test_that("r2_nagelkerke.glm uses log-likelihood for Poisson and glm.nb", {
  d <- data.frame(
    counts = c(18, 17, 15, 20, 10, 20, 25, 13, 12),
    outcome = gl(3, 1, 9),
    treatment = gl(3, 3)
  )
  m_pois <- glm(counts ~ outcome + treatment, data = d, family = poisson())
  m_pois0 <- glm(counts ~ 1, data = d, family = poisson())
  ll1 <- as.numeric(logLik(m_pois))
  ll0 <- as.numeric(logLik(m_pois0))
  expected_pois <- (1 - exp(-2 * (ll1 - ll0) / nrow(d))) / (1 - exp(2 * ll0 / nrow(d)))
  expect_equal(as.numeric(r2_nagelkerke(m_pois)), expected_pois, tolerance = 1e-6)

  skip_if_not_installed("MASS")
  m_nb <- MASS::glm.nb(Days ~ Sex + Age, data = MASS::quine)
  m_nb0 <- MASS::glm.nb(Days ~ 1, data = MASS::quine)
  ll1_nb <- as.numeric(logLik(m_nb))
  ll0_nb <- as.numeric(logLik(m_nb0))
  n_nb <- nrow(MASS::quine)
  expected_nb <- (1 - exp(-2 * (ll1_nb - ll0_nb) / n_nb)) / (1 - exp(2 * ll0_nb / n_nb))
  expect_equal(as.numeric(r2_nagelkerke(m_nb)), expected_nb, tolerance = 1e-6)
})

test_that("r2_nagelkerke preserves all offsets in null model", {
  d <- data.frame(
    counts = c(18, 17, 15, 20, 10, 20, 25, 13, 12),
    outcome = gl(3, 1, 9),
    treatment = gl(3, 3),
    a = c(0.1, 0.2, -0.1, 0.3, 0.0, 0.2, 0.4, -0.2, 0.1),
    b = c(0.5, -0.3, 0.2, 0.6, -0.4, 0.3, 0.7, -0.5, 0.1)
  )
  m_multi <- glm(
    counts ~ outcome + treatment + offset(a) + offset(b),
    data = d,
    family = poisson()
  )
  m_arg <- glm(
    counts ~ outcome + treatment + offset(a),
    data = d,
    offset = b,
    family = poisson()
  )
  m_comb <- glm(
    counts ~ outcome + treatment + offset(a + b),
    data = d,
    family = poisson()
  )
  m_null <- glm(counts ~ 1 + offset(a) + offset(b), data = d, family = poisson())
  ll1 <- as.numeric(logLik(m_multi))
  ll0 <- as.numeric(logLik(m_null))
  expected <- (1 - exp(-2 * (ll1 - ll0) / nrow(d))) / (1 - exp(2 * ll0 / nrow(d)))

  expect_equal(as.numeric(r2_nagelkerke(m_multi)), expected, tolerance = 1e-6)
  expect_equal(as.numeric(r2_nagelkerke(m_arg)), expected, tolerance = 1e-6)
  expect_equal(as.numeric(r2_nagelkerke(m_comb)), expected, tolerance = 1e-6)
  expect_equal(as.numeric(r2(m_multi)$R2_Nagelkerke), expected, tolerance = 1e-6)

  skip_if_not_installed("glmmTMB")
  m_tmb <- glmmTMB::glmmTMB(
    counts ~ outcome + treatment + offset(a) + offset(b),
    data = d,
    family = poisson()
  )
  expect_equal(as.numeric(r2_nagelkerke(m_tmb)), expected, tolerance = 1e-5)
  expect_equal(as.numeric(r2(m_tmb)$R2_Nagelkerke), expected, tolerance = 1e-5)
})

test_that("r2_nagelkerke.glmmTMB rejects REML fits", {
  skip_if_not_installed("glmmTMB")
  m_reml <- glmmTMB::glmmTMB(mpg ~ wt, data = mtcars, family = gaussian(), REML = TRUE)
  expect_warning(
    expect_null(r2_nagelkerke(m_reml)),
    regexp = "REML"
  )
  expect_null(r2_nagelkerke(m_reml, verbose = FALSE))

  d <- data.frame(
    counts = c(18, 17, 15, 20, 10, 20, 25, 13, 12),
    outcome = gl(3, 1, 9),
    treatment = gl(3, 3)
  )
  m_pois_reml <- suppressWarnings(glmmTMB::glmmTMB(
    counts ~ outcome + treatment,
    family = poisson(),
    data = d,
    REML = TRUE
  ))
  expect_warning(
    expect_null(r2_nagelkerke(m_pois_reml)),
    regexp = "REML"
  )
  expect_warning(
    expect_null(r2(m_pois_reml)),
    regexp = "REML"
  )
  expect_null(r2(m_pois_reml, verbose = FALSE))
})

test_that("r2_nagelkerke rejects non-negative null log-likelihood", {
  # l_base < 0: standard Nagelkerke normalization
  m_neg <- glm(mpg ~ wt, data = mtcars, family = gaussian())
  m_neg0 <- glm(mpg ~ 1, data = mtcars, family = gaussian())
  ll1 <- as.numeric(logLik(m_neg))
  ll0 <- as.numeric(logLik(m_neg0))
  n <- nrow(mtcars)
  expected_neg <- (1 - exp(-2 * (ll1 - ll0) / n)) / (1 - exp(2 * ll0 / n))
  expect_equal(as.numeric(r2_nagelkerke(m_neg)), expected_neg, tolerance = 1e-6)

  # l_base > 0 (just above zero and strongly positive): unsupported domain
  m_boundary <- glm(I(mpg / 25) ~ wt, data = mtcars, family = gaussian())
  m_pos <- glm(I(mpg / 100) ~ wt, data = mtcars, family = gaussian())
  expect_warning(
    expect_null(r2_nagelkerke(m_boundary)),
    regexp = "non-negative"
  )
  expect_warning(
    expect_null(r2_nagelkerke(m_pos)),
    regexp = "non-negative"
  )
  expect_null(r2_nagelkerke(m_pos, verbose = FALSE))

  # Gamma GLM routed through r2() with l_base > 0
  clotting <- data.frame(
    u = c(5, 10, 15, 20, 30, 40, 60, 80, 100),
    lot1 = c(118, 58, 42, 35, 27, 25, 21, 19, 18)
  )
  m_gamma_pos <- glm(I(lot1 / 1000) ~ log(u), data = clotting, family = Gamma())
  expect_warning(
    expect_null(r2_nagelkerke(m_gamma_pos)),
    regexp = "non-negative"
  )
  expect_warning(
    expect_null(r2(m_gamma_pos)),
    regexp = "non-negative"
  )
  expect_null(r2(m_gamma_pos, verbose = FALSE))

  skip_if_not_installed("glmmTMB")
  d_scaled <- transform(mtcars, mpg_small = mpg / 100)
  m_tmb_pos <- glmmTMB::glmmTMB(mpg_small ~ wt, data = d_scaled, family = gaussian())
  expect_warning(
    expect_null(r2_nagelkerke(m_tmb_pos)),
    regexp = "non-negative"
  )
  expect_null(r2_nagelkerke(m_tmb_pos, verbose = FALSE))
})
