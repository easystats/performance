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
        tolerance = 0.05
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
        tolerance = 0.05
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
  skip_on_os("linux")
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
  m2 <- pscl::hurdle(art ~ fem + mar, data = bioChemists)
  for (m in list(m1, m2)) {
    out <- check_zeroinflation(m)
    expect_s3_class(out, "check_zi")
    expect_identical(out$observed.zeros, sum(bioChemists$art == 0))
    expect_identical(out$predicted.zeros, round(sum(stats::predict(m, type = "prob")[, 1])))
  }
  # the hurdle model with a binomial zero part reproduces the observed zeros
  expect_equal(check_zeroinflation(m2)$ratio, 1, tolerance = 1e-2)
})
