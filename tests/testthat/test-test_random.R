skip_on_cran()

test_that("test_random, lme4 linear model", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  data(Penicillin, package = "lme4")
  m <- lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), data = Penicillin)
  out <- test_random(m)
  expect_s3_class(out, "test_random")
  expect_identical(out$Term, c("(1 | plate)", "(1 | sample)"))
  expect_identical(out$df, c(1, 1))

  # compare with the likelihood ratio test of lme4 (ML fits)
  full <- lme4::refitML(m)
  no_plate <- lme4::lmer(diameter ~ 1 + (1 | sample), data = Penicillin, REML = FALSE)
  ref <- suppressMessages(stats::anova(no_plate, full))
  expect_equal(out$Chi2[1], ref$Chisq[2], tolerance = 1e-4)
  expect_equal(out$p[1], ref$`Pr(>Chisq)`[2], tolerance = 1e-4)
  expect_equal(out$p_boundary, out$p / 2, tolerance = 1e-8)
  expect_output(print(out), "random effects")
})

test_that("test_random reports failed refits with multiple random effects terms", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  withr::local_options(width = 100L)
  data(Penicillin, package = "lme4")
  refit_data <- Penicillin
  model <- lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), data = refit_data)
  rm(refit_data)

  expect_error(
    test_random(model),
    "Could not refit the model without the random effects term \\(1 \\| plate\\)"
  )
})

test_that("test_random, single term and random slopes", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  data(sleepstudy, package = "lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  out <- test_random(m)
  # reduced model is a linear model fitted by ML
  lm_ll <- as.numeric(stats::logLik(lm(Reaction ~ Days, data = sleepstudy)))
  expect_equal(out$LogLik_reduced, lm_ll, tolerance = 1e-8)
  expect_lt(out$p, 1e-10)

  m2 <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)
  out2 <- test_random(m2)
  expect_identical(out2$df, 3)
  expect_identical(out2$p_boundary, out2$p)
})

test_that("test_random, glmer and glmmTMB", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("reformulas")
  data(cbpp, package = "lme4")
  m <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = binomial
  )
  out <- test_random(m)
  glm_ll <- as.numeric(stats::logLik(
    glm(cbind(incidence, size - incidence) ~ period, data = cbpp, family = binomial)
  ))
  expect_equal(out$LogLik_reduced, glm_ll, tolerance = 1e-8)
  expect_lt(out$p, 0.001)

  data(Penicillin, package = "lme4")
  t1 <- glmmTMB::glmmTMB(diameter ~ 1 + (1 | plate) + (1 | sample), data = Penicillin)
  out_tmb <- test_random(t1)
  m3 <- lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), data = Penicillin)
  expect_equal(out_tmb$Chi2, test_random(m3)$Chi2, tolerance = 1e-3)

  # terms with a covariance structure keep it in the reduced models
  data(sleepstudy, package = "lme4")
  ss <- sleepstudy
  ss$half <- factor(ss$Days < 5)
  t2 <- glmmTMB::glmmTMB(
    Reaction ~ Days + diag(Days | Subject) + (1 | Subject:half),
    data = ss,
    REML = FALSE
  )
  out_diag <- test_random(t2)
  expect_identical(out_diag$Term, c("diag(Days | Subject)", "(1 | Subject:half)"))
  expect_identical(out_diag$df, c(2, 1))
  no_diag <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject:half),
    data = ss,
    REML = FALSE
  )
  no_half <- glmmTMB::glmmTMB(
    Reaction ~ Days + diag(Days | Subject),
    data = ss,
    REML = FALSE
  )
  ll <- vapply(
    list(t2, no_diag, no_half),
    function(i) as.numeric(stats::logLik(i)),
    numeric(1)
  )
  expect_equal(out_diag$Chi2, 2 * (ll[1] - ll[2:3]), tolerance = 1e-4)
})

test_that("test_random, covariance structures in lme4", {
  skip_if_not_installed("lme4", minimum_version = "2.1.0")
  skip_if_not_installed("reformulas")
  data(sleepstudy, package = "lme4")
  ss <- sleepstudy
  ss$half <- factor(ss$Days < 5)
  m <- lme4::lmer(Reaction ~ Days + diag(Days | Subject) + (1 | Subject:half), data = ss)
  out <- test_random(m)
  expect_identical(out$df, c(2, 1))
  full <- lme4::refitML(m)
  no_half <- lme4::lmer(Reaction ~ Days + diag(Days | Subject), data = ss, REML = FALSE)
  ref <- suppressMessages(stats::anova(no_half, full))
  expect_equal(out$Chi2[2], ref$Chisq[2], tolerance = 1e-4)
})

test_that("test_random, response is a call and no fixed effects", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  data(cbpp, package = "lme4")
  cbpp$obs <- factor(seq_len(nrow(cbpp)))
  f <- cbind(incidence, size - incidence) ~ (1 | herd) + (1 | obs)
  m <- lme4::glmer(f, data = cbpp, family = binomial)
  out <- test_random(m)
  expect_identical(out$df, c(1, 1))
  no_herd <- lme4::glmer(
    cbind(incidence, size - incidence) ~ (1 | obs),
    data = cbpp,
    family = binomial
  )
  no_obs <- lme4::glmer(
    cbind(incidence, size - incidence) ~ (1 | herd),
    data = cbpp,
    family = binomial
  )
  ll <- vapply(
    list(m, no_herd, no_obs),
    function(i) as.numeric(stats::logLik(i)),
    numeric(1)
  )
  expect_equal(out$Chi2, pmax(0, 2 * (ll[1] - ll[2:3])), tolerance = 1e-3)
})

test_that("test_random, weights and missing values in grouping variables", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  data(sleepstudy, package = "lme4")
  ss <- sleepstudy
  ss$w <- rep_len(1:2, nrow(ss))
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = ss, weights = w)
  out <- test_random(m)
  lm_ll <- as.numeric(stats::logLik(lm(Reaction ~ Days, data = ss, weights = w)))
  expect_equal(out$LogLik_reduced, lm_ll, tolerance = 1e-8)

  # missing values in the only grouping variable, and data that is not
  # available after fitting: the model without random effects uses the rows of
  # the full model
  ss$s2 <- ss$Subject
  ss$s2[1:10] <- NA
  fit <- function(form, d) lme4::lmer(form, data = d, REML = FALSE)
  out <- test_random(fit(Reaction ~ Days + (1 | s2), ss))
  lm_ll <- as.numeric(stats::logLik(lm(Reaction ~ Days, data = ss[-(1:10), ])))
  expect_equal(out$LogLik_reduced, lm_ll, tolerance = 1e-8)

  # missing values in the response with na.exclude
  ss$y2 <- ss$Reaction
  ss$y2[c(5, 50, 100)] <- NA
  m3 <- lme4::lmer(
    y2 ~ Days + (1 | Subject),
    data = ss,
    REML = FALSE,
    na.action = na.exclude
  )
  lm_ll <- as.numeric(stats::logLik(lm(y2 ~ Days, data = ss)))
  expect_equal(test_random(m3)$LogLik_reduced, lm_ll, tolerance = 1e-8)

  # zero weights give a log-likelihood of -Inf in lmer()
  ss$w0 <- rep(c(0, 1), c(5, nrow(ss) - 5))
  m4 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = ss, weights = w0, REML = FALSE)
  expect_error(test_random(m4), "not finite")

  # the model without g2 would use more observations than the full model
  withr::local_options(width = 200L)
  ss$g2 <- factor(rep_len(1:10, nrow(ss)))
  ss$g2[1:20] <- NA
  m2 <- suppressMessages(lme4::lmer(
    Reaction ~ Days + (1 | Subject) + (1 | g2),
    data = ss
  ))
  expect_error(test_random(m2), "uses 180 observations")
})

test_that("test_random, nested terms", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  data(Pastes, package = "lme4")
  m <- lme4::lmer(strength ~ 1 + (1 | batch / cask), data = Pastes)
  out <- test_random(m)
  expect_identical(out$Term, c("(1 | cask:batch)", "(1 | batch)"))
  expect_identical(out$df, c(1, 1))

  # each part is compared with the model that keeps the other part
  full <- lme4::lmer(
    strength ~ 1 + (1 | cask:batch) + (1 | batch),
    data = Pastes,
    REML = FALSE
  )
  no_cask <- lme4::lmer(strength ~ 1 + (1 | batch), data = Pastes, REML = FALSE)
  no_batch <- lme4::lmer(strength ~ 1 + (1 | cask:batch), data = Pastes, REML = FALSE)
  ref_cask <- suppressMessages(stats::anova(no_cask, full))
  ref_batch <- suppressMessages(stats::anova(no_batch, full))
  expect_equal(out$Chi2, c(ref_cask$Chisq[2], ref_batch$Chisq[2]), tolerance = 1e-4)
})

test_that("test_random, fixed effects named like a covariance structure", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  data(sleepstudy, package = "lme4")
  ss <- sleepstudy
  ss$g2 <- factor(rep_len(1:10, nrow(ss)))
  m <- lme4::lmer(
    Reaction ~ exp(-Days / 5) + (1 | Subject) + (1 | g2),
    data = ss,
    REML = FALSE
  )
  out <- test_random(m)
  expect_identical(out$df, c(1, 1))
  no_g2 <- lme4::lmer(Reaction ~ exp(-Days / 5) + (1 | Subject), data = ss, REML = FALSE)
  ref <- suppressMessages(stats::anova(no_g2, m))
  expect_equal(out$Chi2[2], ref$Chisq[2], tolerance = 1e-4)
})

test_that("test_random, negative binomial models estimate theta again", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  skip_if_not_installed("MASS")
  set.seed(123)
  d <- data.frame(g = factor(rep(1:15, each = 8)), x = stats::rnorm(120))
  d$y <- stats::rnbinom(
    120,
    mu = exp(1 + 0.5 * d$x + stats::rnorm(15, sd = 0.6)[d$g]),
    size = 2
  )
  m <- lme4::glmer.nb(y ~ x + (1 | g), data = d)
  out <- test_random(m)
  expect_identical(out$df, 1)
  ll <- as.numeric(stats::logLik(MASS::glm.nb(y ~ x, data = d)))
  expect_equal(out$LogLik_reduced, ll, tolerance = 1e-6)
})

test_that("test_random, glmmTMB fitted by REML inside a function", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("reformulas")
  data(sleepstudy, package = "lme4")
  fit <- function() {
    dd <- sleepstudy
    glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = dd, REML = TRUE)
  }
  out <- test_random(fit())
  ml <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  expect_equal(out$LogLik_full, as.numeric(stats::logLik(ml)), tolerance = 1e-6)
})

test_that("test_random, errors", {
  expect_error(test_random(lm(mpg ~ wt, data = mtcars)), regex = "supports")
})

test_that("test_random, glmmTMB smooth terms are not tested", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("reformulas")
  data(sleepstudy, package = "lme4")
  ss <- sleepstudy
  ss$half <- factor(ss$Days < 5)
  m <- glmmTMB::glmmTMB(
    Reaction ~ s(Days, k = 4) + (1 | Subject) + (1 | Subject:half),
    data = ss
  )
  out <- test_random(m)
  expect_identical(out$Term, c("(1 | Subject)", "(1 | Subject:half)"))
  expect_identical(out$df, c(1, 1))
  # the smooth stays in both reduced models
  no_subject <- glmmTMB::glmmTMB(
    Reaction ~ s(Days, k = 4) + (1 | Subject:half),
    data = ss
  )
  no_half <- suppressWarnings(glmmTMB::glmmTMB(
    Reaction ~ s(Days, k = 4) + (1 | Subject),
    data = ss
  ))
  ll <- vapply(
    list(m, no_subject, no_half),
    function(i) as.numeric(stats::logLik(i)),
    numeric(1)
  )
  expect_equal(out$Chi2, 2 * (ll[1] - ll[2:3]), tolerance = 1e-4)
})

test_that("test_random, glmer.nb refits find data in the calling frame", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  skip_if_not_installed("MASS")
  skip_on_cran()
  skip_if_not_installed("withr")
  set.seed(123)
  d <- data.frame(
    g = factor(rep(1:10, each = 5)),
    h = factor(rep(1:5, 10)),
    x = stats::rnorm(50)
  )
  d$y <- stats::rnbinom(
    50,
    mu = exp(1 + 0.5 * d$x + stats::rnorm(10, sd = 0.6)[d$g]),
    size = 2
  )
  # the formula environment does not hold the data. update.merMod() finds it
  # in the first frame of the call stack, as for data that is local to a
  # function called from the top level
  f2 <- y ~ x + (1 | g) + (1 | h)
  # update.merMod() looks up the data in the first frame of the call stack
  frame1 <- sys.frames()[[1]]
  assign(".perf_test_random_nb_data", d, envir = frame1)
  withr::defer(rm(".perf_test_random_nb_data", envir = frame1))
  fit_test <- function(.perf_test_random_nb_data) {
    test_random(lme4::glmer.nb(f2, data = .perf_test_random_nb_data))
  }
  out <- fit_test(d)
  expect_identical(out$Term, c("(1 | g)", "(1 | h)"))
  no_g <- lme4::glmer.nb(y ~ x + (1 | h), data = d)
  expect_equal(out$LogLik_reduced[1], as.numeric(stats::logLik(no_g)), tolerance = 1e-6)
  expect_true(all(is.finite(out$LogLik_reduced)))
})

test_that("test_random, fixed theta of negative binomial models stays fixed", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  skip_if_not_installed("MASS")
  set.seed(123)
  d <- data.frame(
    g = factor(rep(1:12, each = 6)),
    h = factor(rep(1:6, 12)),
    x = stats::rnorm(72)
  )
  d$y <- stats::rnbinom(
    72,
    mu = exp(1 + 0.5 * d$x + stats::rnorm(12, sd = 0.6)[d$g]),
    size = 2
  )
  fam <- MASS::negative.binomial(theta = 2)
  m1 <- lme4::glmer(y ~ x + (1 | g), data = d, family = fam)
  glm1 <- stats::glm(y ~ x, data = d, family = fam)
  ll1 <- as.numeric(stats::logLik(glm1))
  out1 <- test_random(m1)
  expect_equal(out1$LogLik_reduced, ll1, tolerance = 1e-8)
  # lme4 counts the fixed theta as a parameter of m1, glm() does not
  ref_df <- (attr(stats::logLik(m1), "df") - 1) - attr(stats::logLik(glm1), "df")
  expect_identical(out1$df, ref_df)
  expect_identical(out1$df, 1)

  m2 <- lme4::glmer(y ~ x + (1 | g) + (1 | h), data = d, family = fam)
  out <- test_random(m2)
  no_g <- lme4::glmer(y ~ x + (1 | h), data = d, family = fam)
  no_h <- lme4::glmer(y ~ x + (1 | g), data = d, family = fam)
  ll <- vapply(list(m2, no_g, no_h), function(i) as.numeric(stats::logLik(i)), numeric(1))
  expect_equal(out$Chi2, pmax(0, 2 * (ll[1] - ll[2:3])), tolerance = 1e-4)
})

test_that("test_random, models without fixed effects design matrix", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  data(sleepstudy, package = "lme4")
  ss <- sleepstudy
  ss$g2 <- factor(rep_len(1:12, nrow(ss)))
  m1 <- lme4::lmer(Reaction ~ 0 + (1 | Subject), data = ss)
  ll1 <- as.numeric(stats::logLik(stats::lm(Reaction ~ 0, data = ss)))
  expect_equal(test_random(m1)$LogLik_reduced, ll1, tolerance = 1e-8)

  # no intercept is added to the model without a random term
  m2 <- lme4::lmer(Reaction ~ 0 + (1 | Subject) + (1 | g2), data = ss)
  re <- .test_random_terms(m2)
  reduced <- .test_random_update(
    m2,
    .test_random_formula(re$fixed, re$terms[-1]),
    REML = FALSE
  )
  expect_length(lme4::fixef(reduced), 0)
  out <- test_random(m2)
  full <- lme4::refitML(m2)
  no_subject <- lme4::lmer(Reaction ~ 0 + (1 | g2), data = ss, REML = FALSE)
  no_g2 <- lme4::lmer(Reaction ~ 0 + (1 | Subject), data = ss, REML = FALSE)
  ll <- vapply(
    list(full, no_subject, no_g2),
    function(i) as.numeric(stats::logLik(i)),
    numeric(1)
  )
  expect_equal(out$Chi2, 2 * (ll[1] - ll[2:3]), tolerance = 1e-4)
})

test_that("test_random, binomial response with cbind() and weights", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  data(cbpp, package = "lme4")
  cbpp$wt2 <- rep_len(c(1, 2), nrow(cbpp))
  m <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    weights = wt2,
    data = cbpp,
    family = binomial
  )
  out <- test_random(m)
  ref <- stats::glm(
    cbind(incidence, size - incidence) ~ period,
    weights = wt2,
    data = cbpp,
    family = binomial
  )
  expect_equal(out$LogLik_reduced, as.numeric(stats::logLik(ref)), tolerance = 1e-8)
  expect_equal(
    out$Chi2,
    2 * (as.numeric(stats::logLik(m)) - as.numeric(stats::logLik(ref))),
    tolerance = 1e-8
  )
  expect_gt(out$Chi2, 1)
})

test_that("test_random, glmmTMB covariance structures missing in the splitForm() default", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("reformulas")
  set.seed(42)
  n_g <- 20
  d <- expand.grid(rep = 1:2, c = factor(c("A", "B")), b = 1:3, g = factor(seq_len(n_g)))
  d$gb <- factor(paste(d$g, d$b))
  u1 <- stats::rnorm(n_g)
  u2 <- 0.5 * u1 + sqrt(0.75) * stats::rnorm(n_g)
  u <- cbind(u1, u2)
  d$y <- 0.5 *
    (d$c == "B") +
    u[cbind(as.integer(d$g), as.integer(d$c))] +
    stats::rnorm(nlevels(d$gb), sd = 0.5)[as.integer(d$gb)] +
    stats::rnorm(nrow(d))
  m <- glmmTMB::glmmTMB(y ~ c + homcs(0 + c | g) + (1 | gb), data = d)
  out <- test_random(m)
  expect_identical(out$Term, c("homcs(0 + c | g)", "(1 | gb)"))
  no_g <- glmmTMB::glmmTMB(y ~ c + (1 | gb), data = d)
  no_gb <- glmmTMB::glmmTMB(y ~ c + homcs(0 + c | g), data = d)
  ll <- vapply(list(m, no_g, no_gb), function(i) as.numeric(stats::logLik(i)), numeric(1))
  df <- vapply(list(m, no_g, no_gb), function(i) attr(stats::logLik(i), "df"), numeric(1))
  expect_equal(out$Chi2, 2 * (ll[1] - ll[2:3]), tolerance = 1e-4)
  expect_identical(out$df, df[1] - df[2:3])
})
