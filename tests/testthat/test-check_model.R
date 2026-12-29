skip_on_cran()
skip_if_not_installed("see", minimum_version = "0.9.1")

d <- data.frame(
  y = c(
    101L,
    219L,
    70L,
    67L,
    31L,
    243L,
    41L,
    250L,
    140L,
    210L,
    22L,
    121L,
    282L,
    144L,
    223L,
    297L,
    20L,
    13L,
    148L,
    57L,
    143L,
    109L,
    273L,
    83L,
    28L,
    153L,
    261L,
    209L,
    134L,
    95L,
    17L,
    11L
  ),
  x = c(
    9.43240344971252,
    15.2821279871535,
    29.1169666338249,
    14.0859852649899,
    15.6464367574587,
    8.86321119888889,
    67.9427830082998,
    8.60340052656454,
    21.9029971533007,
    19.8586681899898,
    9.68086847417484,
    25.0990259928273,
    16.1398284119823,
    29.3829154122785,
    31.5592351678585,
    14.0320212214305,
    31.3815560884357,
    18.3566866719804,
    28.3822251897697,
    67.9433435559261,
    26.6656339570149,
    5.83151069454924,
    7.93210796912854,
    35.9198997836162,
    21.6330853399868,
    34.484392512508,
    35.9444483480784,
    28.4517728364097,
    27.2868577206239,
    8.1803022427107,
    46.3029232706936,
    41.516915503604
  ),
  offset = c(
    481L,
    515L,
    396L,
    451L,
    547L,
    409L,
    375L,
    430L,
    526L,
    456L,
    450L,
    425L,
    406L,
    396L,
    421L,
    417L,
    430L,
    419L,
    436L,
    517L,
    511L,
    435L,
    489L,
    417L,
    372L,
    373L,
    351L,
    367L,
    350L,
    339L,
    169L,
    63L
  )
)

suppressWarnings({
  m <- glm(y ~ x + offset(offset), family = poisson, data = d)
})

test_that("`check_model()` works if convergence issues", {
  x <- check_model(m, verbose = FALSE)
  expect_s3_class(x, "check_model")
})

test_that("`check_outliers()` works if convergence issues", {
  x <- check_outliers(m, verbose = FALSE)
  expect_s3_class(x, "check_outliers")
})

test_that("`check_model()` for invalid models", {
  dd <- data.frame(y = as.difftime(0:5, units = "days"))
  m1 <- lm(y ~ 1, data = dd)
  expect_message(check_model(m1), regex = "Date variables are not")
})

test_that("`check_model()` works for quantreg", {
  skip_if_not_installed("quantreg")
  data(engel, package = "quantreg")
  qm <- quantreg::rq(foodexp ~ income, data = engel)
  x <- check_model(qm, verbose = FALSE)
  expect_s3_class(x, "check_model")
})

test_that("`check_model()` keeps checks that do not use model residuals", {
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  set.seed(1)
  d <- data.frame(x = rnorm(100))
  d$y <- rpois(100, exp(0.5 + 0.3 * d$x))
  m <- glm(y ~ x, data = d, family = poisson())
  out <- check_model(
    m,
    check = c("pp_check", "overdispersion", "qq"),
    residual_type = "simulated",
    verbose = FALSE
  )
  expect_true(all(c("PP_CHECK", "OVERDISPERSION", "QQ") %in% names(out)))
})

test_that("`check_model()` includes random-effects QQ for split random terms", {
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")

  model <- lme4::lmer(
    Reaction ~ Days + (1 | Subject) + (0 + Days | Subject),
    data = sleepstudy
  )

  out <- check_model(model, check = "reqq", verbose = FALSE)
  expect_true("REQQ" %in% names(out))
  expect_length(out$REQQ, 1)
  expect_s3_class(out$REQQ[[1]], "data.frame")
  expect_equal(nrow(out$REQQ[[1]]), 2 * nrow(lme4::ranef(model)$Subject))
  expect_setequal(as.character(unique(out$REQQ[[1]]$facet)), c("(Intercept)", "Days"))
})

test_that("`check_model()` respects user-supplied `show_ci`", {
  data(iris)
  m <- lm(Sepal.Length ~ Species, data = iris)
  expect_true(attr(check_model(m, show_ci = TRUE), "show_ci"))
})

test_that("`check_model()` stores `show_smooth`", {
  data(mtcars)
  m <- lm(mpg ~ wt, data = mtcars)
  expect_false(attr(check_model(m, show_smooth = FALSE), "show_smooth"))
})

test_that("`check_model()` forwards `type`, `detrend`, and `size_title` for simulated residuals", {
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  data(mtcars)
  m <- glm(am ~ wt, data = mtcars, family = binomial)
  out <- check_model(simulate_residuals(m), size_title = 20)
  expect_identical(attr(out, "type"), "discrete_interval")
  expect_false(attr(out, "detrend"))
  expect_identical(attr(out, "title_size"), 20)
})

test_that("`check_model()` does not warn about simulated residuals without QQ plot", {
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  data(mtcars)
  m <- glm(carb ~ wt, data = mtcars, family = poisson)
  expect_silent(check_model(m, check = "homogeneity", residual_type = "simulated"))
})

test_that("`check_model()` uses model residuals when the default simulation fails", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  local_mocked_bindings(simulate_residuals = function(...) {
    stop("Simulation unavailable", call. = FALSE)
  })
  model <- mgcv::gam(carb ~ s(wt, k = 5), data = mtcars, family = mgcv::ocat(R = 8))
  normal_check <- check_model(model, check = "qq", residual_type = "normal")

  expect_message(check_model(model, check = "qq"), "Showing a Q-Q plot")
  out <- suppressMessages(check_model(model, check = "qq"))
  expect_identical(out$QQ, normal_check$QQ)
  expect_true(attr(out, "detrend"))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(plot(out))

  out <- suppressMessages(check_model(model, check = "qq", detrend = FALSE))
  expect_identical(out$QQ, normal_check$QQ)
  expect_false(attr(out, "detrend"))

  expect_message(
    check_model(model, check = "qq", residual_type = "simulated"),
    "Please try"
  )
  out <- suppressMessages(check_model(model, check = "qq", residual_type = "simulated"))
  expect_null(out$QQ)
})

test_that("`check_model()` forwards `type`, `detrend`, and `size_title` for `model_fit` objects", {
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  data(mtcars)
  m <- glm(am ~ wt, data = mtcars, family = binomial)
  l <- lm(mpg ~ wt, data = mtcars)
  # the class that parsnip gives its fits
  out <- check_model(structure(list(fit = m), class = "model_fit"), size_title = 20)
  expect_identical(attr(out, "type"), "discrete_interval")
  expect_false(attr(out, "detrend"))
  expect_identical(attr(out, "title_size"), 20)
  out <- check_model(structure(list(fit = l), class = "model_fit"))
  expect_identical(attr(out, "type"), "density")
})

test_that("`check_model()` forwards `type`, `size_title`, and `detrend` for Stan models", {
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  skip_if_not_installed("curl")
  skip_if_not_installed("httr2")
  skip_if_offline()
  m <- insight::download_model("stanreg_glm_1")
  skip_if(is.null(m))

  out <- check_model(m, size_title = 20)
  expect_identical(attr(out, "type"), "discrete_interval")
  expect_false(attr(out, "detrend"))
  expect_identical(attr(out, "title_size"), 20)
})

test_that("every `check_model()` method has a `show_smooth` argument", {
  methods <- ls(asNamespace("performance"), pattern = "^check_model\\.")
  expect_gt(length(methods), 0)
  for (fun in methods) {
    expect_true(
      "show_smooth" %in%
        names(formals(get(fun, envir = asNamespace("performance")))),
      info = fun
    )
  }
})

test_that("`check_model()` checks `show_smooth`", {
  data(mtcars)
  m <- lm(mpg ~ wt, data = mtcars)
  expect_error(
    check_model(m, show_smooth = "no"),
    "`show_smooth` must be either `TRUE` or `FALSE`.",
    fixed = TRUE
  )
})

test_that("`check_model()` warnings for tweedie", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  set.seed(123)
  d <- sleepstudy[sample.int(50), ]
  m <- suppressWarnings(glmmTMB::glmmTMB(
    Reaction ~ Days,
    data = d,
    family = glmmTMB::tweedie
  ))
  expect_message(
    expect_message(
      check_model(m, iterations = 2, verbose = TRUE),
      regex = "Not enough model terms"
    ),
    regex = "tweedie"
  )
})


test_that("`check_model()` warnings for zero-infl", {
  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  model <- pscl::zeroinfl(
    art ~ fem + mar + kid5 + ment | kid5 + phd,
    data = bioChemists
  )
  expect_message(
    expect_message(check_model(model, verbose = TRUE), regex = "Cannot simulate"),
    regex = "Homogeneity"
  )
})


test_that("`check_model()` no warnings for quasipoisson", {
  skip_if_not_installed("datawizard")
  set.seed(250419)
  # Generate random x values
  x <- rnorm(
    n = 500,
    mean = 5,
    sd = 2
  )
  # Generate y values y = 5x + e
  y <- 5 *
    x +
    rnorm(
      n = 500,
      mean = 5,
      sd = 2
    )
  # Generate z as offset
  z <- runif(500, min = 0, max = 6719)
  mock_data <- data.frame(x, y, z) |>
    # both should be whole numbers since they're counts
    datawizard::data_modify(y = round(y), z = round(z)) |>
    datawizard::data_filter(x >= 0, y >= 0)
  # Run model
  model1 <- glm(y ~ x + offset(log(z)), family = "quasipoisson", data = mock_data)
  expect_message(check_model(model1, verbose = TRUE), regex = "Not enough")
  expect_silent(check_model(model1))
})


test_that("`check_model()` overdispersion data use the quasipoisson dispersion", {
  m_quasi <- glm(DriversKilled ~ PetrolPrice, family = quasipoisson, data = Seatbelts)
  phi <- summary(m_quasi)$dispersion
  out <- .model_diagnostic_overdispersion(m_quasi)
  expect_equal(out$V, phi * unname(stats::fitted(m_quasi)), tolerance = 1e-8)
  expect_equal(
    out$StdRes,
    unname(stats::residuals(m_quasi, type = "pearson")) / sqrt(phi),
    tolerance = 1e-8
  )

  # a saturated quasipoisson model has no dispersion estimate, so phi is 1
  m_sat <- glm(
    y ~ factor(x),
    family = quasipoisson,
    data = data.frame(y = c(2, 5, 9), x = 1:3)
  )
  out <- suppressWarnings(.model_diagnostic_overdispersion(m_sat))
  expect_equal(out$V, unname(stats::fitted(m_sat)), tolerance = 1e-8)
  expect_s3_class(check_model(m_sat, check = "overdispersion"), "check_model")

  # missing Pearson residuals leave out `StdRes` instead of failing
  local({
    local_mocked_bindings(get_residuals = function(...) NULL, .package = "insight")
    out <- suppressWarnings(.model_diagnostic_overdispersion(m_quasi))
    expect_null(out$StdRes)
    expect_equal(out$V, phi * unname(stats::fitted(m_quasi)), tolerance = 1e-8)
  })

  # the Poisson model keeps the Poisson variance
  m_pois <- glm(DriversKilled ~ PetrolPrice, family = poisson, data = Seatbelts)
  out <- suppressWarnings(.model_diagnostic_overdispersion(m_pois))
  expect_equal(out$V, unname(stats::fitted(m_pois)), tolerance = 1e-8)
  expect_equal(
    out$StdRes,
    unname(stats::residuals(m_pois, type = "pearson")),
    tolerance = 1e-8
  )
})


# count data with zeros and NA predictor values
.overdispersion_na_data <- function() {
  withr::local_seed(123)
  n <- 120
  d <- data.frame(x = stats::runif(n))
  group_effect <- rep(stats::rnorm(6, sd = 0.5), each = n / 6)
  d$y <- stats::rpois(n, exp(0.5 + d$x + group_effect)) * stats::rbinom(n, 1, 0.8)
  d$x[c(3, 50, 110)] <- NA
  d
}

# the same data with `na.exclude` as with `na.omit`
.expect_overdispersion_na_exclude <- function(
  fit,
  columns = c("Predicted", "Residuals", "Res2", "V", "StdRes"),
  ...
) {
  out_omit <- .model_diagnostic_overdispersion(fit(stats::na.omit), ...)
  out_exclude <- expect_no_warning(
    .model_diagnostic_overdispersion(fit(stats::na.exclude), ...)
  )
  for (column in columns) {
    expect_false(is.null(out_exclude[[column]]), info = column)
    expect_equal(
      out_exclude[[column]],
      out_omit[[column]],
      tolerance = 1e-6,
      ignore_attr = TRUE,
      info = column
    )
  }
}


test_that("`check_model()` overdispersion data for glm with na.exclude", {
  d <- .overdispersion_na_data()
  .expect_overdispersion_na_exclude(
    function(na_action) glm(y ~ x, family = poisson, data = d, na.action = na_action)
  )
})


test_that("`check_model()` overdispersion data for glm.nb and glmmTMB with na.exclude", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("glmmTMB")
  d <- .overdispersion_na_data()

  .expect_overdispersion_na_exclude(
    function(na_action) MASS::glm.nb(y ~ x, data = d, na.action = na_action),
    residual_type = "normal"
  )
  .expect_overdispersion_na_exclude(
    function(na_action) {
      glmmTMB::glmmTMB(
        y ~ x,
        ziformula = ~1,
        family = poisson,
        data = d,
        na.action = na_action
      )
    },
    columns = c("Predicted", "Residuals", "Res2", "V", "StdRes", "Prob"),
    residual_type = "normal"
  )
  .expect_overdispersion_na_exclude(
    function(na_action) {
      glmmTMB::glmmTMB(
        y ~ x,
        ziformula = ~1,
        family = glmmTMB::nbinom2,
        data = d,
        na.action = na_action
      )
    },
    residual_type = "normal"
  )
  .expect_overdispersion_na_exclude(
    function(na_action) {
      glmmTMB::glmmTMB(
        y ~ x,
        dispformula = ~x,
        family = glmmTMB::nbinom2,
        data = d,
        na.action = na_action
      )
    },
    residual_type = "normal"
  )
})


test_that("`check_model()` overdispersion data for simulated residuals with na.exclude", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  # errors in the simulated branch are not caught
  withr::local_options(easystats_errors = TRUE)
  d <- .overdispersion_na_data()
  .expect_overdispersion_na_exclude(
    function(na_action) {
      glmmTMB::glmmTMB(y ~ x, family = poisson, data = d, na.action = na_action)
    }
  )
})


test_that("`check_model()` with transformed response when named as function", {
  data(mtcars)
  # rename variable, so it equals to a valid R function
  mtcars$rt <- mtcars$mpg
  model <- lm(log(rt) ~ disp, data = mtcars)
  out <- check_predictions(model)
  expect_s3_class(out, "performance_pp_check")
})


# brms models that cannot be converted to frequentist models ----------------

skip_if_brms_fixture_unavailable <- function() {
  skip_if_not_installed("brms")
  skip_if_not_installed("bayestestR", minimum_version = "0.20.0")
  skip_if_not_installed("modelbased")
  skip_if_not_installed("curl")
  skip_if_not_installed("httr2")
  skip_if_offline()
}

mock_failed_conversion <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    bayesian_as_frequentist = function(...) stop("conversion failed", call. = FALSE),
    .package = "bayestestR",
    .env = env
  )
}

test_that("`check_model()` falls back to Bayesian checks if brms conversion fails", {
  skip_if_brms_fixture_unavailable()
  m <- insight::download_model("brms_1")
  skip_if(is.null(m))
  mock_failed_conversion()

  msgs <- capture_messages(out <- check_model(m))
  expect_named(out, c("VIF", "OUTLIERS", "PP_CHECK"), ignore.order = TRUE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(print(plot(out)))

  msgs <- gsub("\\s+", " ", msgs)
  alert <- msgs[grepl("conversion to a frequentist model failed", msgs, fixed = TRUE)]
  expect_length(alert, 1)
  for (panel in c("QQ", "NORM", "NCV", "HOMOGENEITY")) {
    expect_match(alert, paste0("\\b", panel, "\\b"))
  }
  expect_no_match(alert, "REQQ|BINNED_RESID|OVERDISPERSION|OUTLIERS|INFLUENTIAL")
  expect_match(alert, "Reason for the failed conversion: conversion failed", fixed = TRUE)
  msgs <- gsub("\\s+", " ", capture_messages(check_model(m, verbose = TRUE)))
  expect_length(grep("conversion to a frequentist model failed", msgs, fixed = TRUE), 1)

  out <- suppressMessages(check_model(structure(list(fit = m), class = "model_fit")))
  expect_true(attr(out, "detrend"))
  expect_identical(attr(out, "type"), "density")
})

test_that("`check_model()` returns Pareto k outliers if brms conversion fails", {
  skip_if_brms_fixture_unavailable()
  # the ordinal model cannot be converted by `bayestestR::bayesian_as_frequentist()`
  m <- insight::download_model("brms_ordinal_1")
  skip_if(is.null(m))

  msgs <- capture_messages(out <- check_model(m))
  expect_true(all(c("OUTLIERS", "PP_CHECK") %in% names(out)))
  expect_null(out$INFLUENTIAL)
  expect_s3_class(out$OUTLIERS, "check_outliers")
  expect_identical(attr(out$OUTLIERS, "method"), "pareto")
  ref <- suppressWarnings(check_outliers(m, method = "pareto"))
  expect_identical(sum(out$OUTLIERS), sum(ref))
  expect_equal(attr(out$OUTLIERS, "data"), attr(ref, "data"))

  msgs <- gsub("\\s+", " ", msgs)
  alert <- msgs[grepl("conversion to a frequentist model failed", msgs, fixed = TRUE)]
  expect_length(alert, 1)
  expect_no_match(alert, "OUTLIERS|INFLUENTIAL")

  out <- suppressMessages(check_model(m, check = "outliers"))
  expect_named(out, "OUTLIERS")
})

test_that("`check_model()` errors if brms conversion fails", {
  skip_if_brms_fixture_unavailable()
  m <- insight::download_model("brms_1")
  skip_if(is.null(m))
  mock_failed_conversion()

  expect_error(
    check_model(m, check = c("qq", "normality")),
    "none\\s+of\\s+the\\s+requested\\s+checks\\s+could\\s+be\\s+computed"
  )
  withr::local_options(easystats_errors = TRUE)
  expect_error(check_model(m), "conversion failed", fixed = TRUE)
})

test_that("`check_model()` needs one `response` for multivariate brms models", {
  # `response` is a formal argument, so `resp = ` would also partial-match it
  expect_true(
    "response" %in% names(formals(utils::getS3method("check_model", "brmsfit")))
  )
  skip_if_brms_fixture_unavailable()
  m <- insight::download_model("brms_mv_1")
  skip_if(is.null(m))

  for (response in list(NULL, "mpg")) {
    err <- expect_error(
      check_model(m, response = response),
      "more\\s+than\\s+one\\s+response"
    )
    msg <- gsub("\\s+", " ", conditionMessage(err))
    for (name in c("cyl", "gear", "carb", "response")) {
      expect_match(msg, paste0("`", name, "`"), fixed = TRUE)
    }
    expect_no_match(msg, "`resp`", fixed = TRUE)
  }
  expect_error(
    check_model(m, response = "gear", resp = "carb"),
    "Please use only the `response` argument",
    fixed = TRUE
  )
})

test_that("`check_model()` checks one response of a multivariate brms model", {
  skip_if_brms_fixture_unavailable()
  m <- insight::download_model("brms_mv_1")
  skip_if(is.null(m))

  out <- check_model(m, response = "gear")
  expect_true(setequal(
    names(out),
    c("VIF", "QQ", "NORM", "NCV", "HOMOGENEITY", "OUTLIERS", "INFLUENTIAL", "PP_CHECK")
  ))
  d <- insight::get_data(m)
  expect_equal(out$PP_CHECK$y, d$gear, ignore_attr = TRUE)
  expected_fitted <- stats::fitted(stats::lm(gear ~ wt + hp, data = d))
  expect_lt(max(abs(out$NCV$x - expected_fitted)), 1e-8)
})

test_that("`check_model()` falls back to Bayesian checks for one response of a multivariate brms model", {
  skip_if_brms_fixture_unavailable()
  m <- insight::download_model("brms_mv_1")
  skip_if(is.null(m))
  # `sys.call()` keeps the argument names as written, unlike `match.call()`
  mocks <- list(
    response = function(model, data = NULL, REML = TRUE, response = NULL) {
      received <<- list(names = names(sys.call()), value = response)
      stop("conversion failed", call. = FALSE)
    },
    resp = function(model, data = NULL, REML = TRUE, resp = NULL) {
      received <<- list(names = names(sys.call()), value = resp)
      stop("conversion failed", call. = FALSE)
    }
  )

  for (arg in names(mocks)) {
    received <- NULL
    out <- testthat::with_mocked_bindings(
      suppressMessages(check_model(m, response = "gear")),
      bayesian_as_frequentist = mocks[[arg]],
      .package = "bayestestR"
    )
    other <- setdiff(names(mocks), arg)
    expect_true(arg %in% received$names, label = arg)
    expect_false(other %in% received$names, label = arg)
    expect_identical(received$value, "gear", label = arg)
  }
  expect_named(out, "PP_CHECK")
  expect_equal(out$PP_CHECK$y, insight::get_data(m)$gear, ignore_attr = TRUE)
  expect_true(attr(out, "model_info")$is_linear)
})

test_that("`check_model()` alerts about large n of data points", {
  set.seed(1243)
  d <- data.frame(y = rnorm(3000), x = runif(3000))
  m <- lm(y ~ x, data = d)
  expect_message(
    expect_message(check_model(m, verbose = TRUE), regex = "large number", fixed = TRUE),
    regex = "Not enough model",
    fixed = TRUE
  )
  expect_no_message(expect_message(
    check_model(m, maximum_dots = 2500, verbose = TRUE),
    regex = "Not enough model",
    fixed = TRUE
  ))
})
