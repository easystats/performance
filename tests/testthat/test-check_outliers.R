test_that("zscore negative threshold", {
  expect_error(
    check_outliers(mtcars$mpg, method = "zscore", threshold = -1),
    "The `threshold` argument"
  )
})

test_that("lof illegal threshold", {
  skip_if_not_installed("dbscan", minimum_version = "1.3.0")
  expect_error(
    check_outliers(mtcars$mpg, method = "lof", threshold = -1),
    "The `threshold` argument"
  )
  expect_error(
    check_outliers(mtcars$mpg, method = "lof", threshold = 1.1),
    "The `threshold` argument"
  )
})

# 1. We first test that each method consistently flags outliers,
# (given a specific threshold)

test_that("zscore which", {
  expect_identical(
    which(check_outliers(mtcars$mpg, method = "zscore", threshold = 2.2)),
    20L
  )
})

test_that("zscore_robust which", {
  expect_identical(
    which(check_outliers(mtcars$mpg, method = "zscore_robust", threshold = 2.2)),
    as.integer(c(18, 20))
  )
})

test_that("iqr which", {
  expect_identical(
    which(check_outliers(mtcars$mpg, method = "iqr", threshold = 1.2)),
    as.integer(c(18, 20))
  )
})

test_that("ci which", {
  expect_identical(
    which(check_outliers(mtcars$mpg, method = "ci", threshold = 0.95)),
    20L
  )
})

test_that("eti which", {
  expect_identical(
    which(check_outliers(mtcars$mpg, method = "eti", threshold = 0.95)),
    20L
  )
})

test_that("hdi which", {
  expect_identical(
    which(check_outliers(mtcars$mpg, method = "hdi", threshold = 0.90)),
    as.integer(c(18, 20))
  )
})

test_that("bci which", {
  skip_if_not_installed("bayestestR", minimum_version = "0.19.0")
  expect_identical(
    which(check_outliers(mtcars$mpg, method = "bci", threshold = 0.95)),
    as.integer(c(15, 16, 20, 24))
  )
})

test_that("mahalanobis which", {
  expect_identical(
    which(check_outliers(mtcars, method = "mahalanobis", threshold = 20)),
    as.integer(c(9, 29))
  )
})

test_that("mahalanobis_robust which", {
  skip_if_not_installed("bigutilsr")
  expect_identical(
    which(check_outliers(mtcars, method = "mahalanobis_robust", threshold = 25)),
    as.integer(c(7, 9, 21, 24, 27, 28, 29, 31))
  )
})

test_that("mcd which", {
  skip_if_not_installed("MASS")
  # (not clear why method mcd needs a seed)
  set.seed(42)
  expect_identical(
    tail(which(check_outliers(
      mtcars[1:4],
      method = "mcd",
      threshold = 45,
      verbose = FALSE
    ))),
    31L
  )
  expect_warning(
    {
      out <- check_outliers(mtcars, method = "mcd")
    },
    regex = "The sample size is too small"
  )
  expect_identical(sum(out), 8L)
  out <- check_outliers(mtcars, method = "mcd", percentage_central = 0.5, verbose = FALSE)
  expect_identical(sum(out), 15L)
})

## FIXME: Fails on CRAN/windows
test_that("ics which", {
  # suddenly fails on R Under development (unstable) (2023-09-07 r85102)
  # gcc-13 (Debian 13.2.0-2) 13.2.0
  skip_on_cran()
  skip_if_not_installed("ICS")
  skip_if_not_installed("ICSOutlier")
  expect_identical(
    which(check_outliers(mtcars, method = "ics", threshold = 0.001)),
    as.integer(c(9, 29))
  )
})

test_that("lof which", {
  skip_if_not_installed("dbscan", minimum_version = "1.3.0")
  expect_identical(
    which(check_outliers(mtcars, method = "lof", threshold = 0.005)),
    31L
  )
})

# 2. Next, we check the print method

test_that("zscore print", {
  expect_output(
    print(check_outliers(mtcars, method = "zscore", threshold = 2.2)),
    "5 outliers detected: cases 9, 16, 19, 20, 31."
  )
})

test_that("multiple methods print keeps method-threshold order", {
  expect_output(
    print(check_outliers(
      mtcars,
      method = c("mahalanobis", "iqr", "zscore"),
      threshold = list(mahalanobis = 20, iqr = 1.2, zscore = 2.2)
    )),
    regex = "mahalanobis (20)",
    fixed = TRUE
  )
})

# 3. Next, we check some attributes since it looks harder than
# expected to test the complex print output itself

test_that("attributes threshold", {
  x <- attributes(check_outliers(mtcars, method = "zscore", threshold = 2.2))
  expect_equal(
    as.numeric(x$threshold),
    2.2
  )
})

test_that("attributes method", {
  x <- attributes(check_outliers(mtcars, method = "zscore", threshold = 2.2))
  expect_identical(
    x$method,
    "zscore"
  )
})

test_that("attributes variables", {
  x <- attributes(check_outliers(mtcars, method = "zscore", threshold = 2.2))
  expect_identical(
    x$variables,
    c("mpg", "cyl", "disp", "hp", "drat", "wt", "qsec", "vs", "am", "gear", "carb")
  )
})

test_that("attributes data", {
  x <- attributes(check_outliers(mtcars, method = "zscore", threshold = 2.2))
  expect_s3_class(x$data, "data.frame")
})

test_that("attributes raw data", {
  x <- attributes(check_outliers(mtcars, method = "zscore", threshold = 2.2))
  expect_s3_class(x$raw_data, "data.frame")
})

test_that("attributes univariate data frames", {
  x <- attributes(check_outliers(mtcars, method = "zscore", threshold = 2.2))
  expect_s3_class(x$outlier_var$zscore$mpg, "data.frame")
})

test_that("attributes outlier count data frame", {
  x <- attributes(check_outliers(mtcars, method = "zscore", threshold = 2.2))
  expect_s3_class(x$outlier_count$all, "data.frame")
})

# 4. Next, we test multiple simultaneous methods

test_that("multiple methods which", {
  data <- rbind(mtcars, 99)
  expect_identical(
    which(check_outliers(data, method = c("zscore", "iqr"))),
    33L
  )
})

# We exclude method ics because it is too slow
test_that("all methods which", {
  skip_if_not_installed("bigutilsr")
  skip_if_not_installed("MASS")
  skip_if_not_installed("dbscan", minimum_version = "1.3.0")
  skip_if_not_installed("ICS")
  skip_if_not_installed("ICSOutlier")
  skip_if_not_installed("loo")

  expect_identical(
    which(check_outliers(
      mtcars,
      method = c(
        "zscore",
        "zscore_robust",
        "iqr",
        "ci",
        "eti",
        "hdi",
        "bci",
        "mahalanobis",
        "mahalanobis_robust",
        "mcd",
        "optics",
        "lof"
      ),
      threshold = list(
        zscore = 2.2,
        zscore_robust = 2.2,
        iqr = 1.2,
        ci = 0.95,
        eti = 0.95,
        hdi = 0.90,
        bci = 0.95,
        mahalanobis = 20,
        mahalanobis_robust = 25,
        mcd = 25,
        optics = 14,
        lof = 0.005
      ),
      verbose = FALSE
    )),
    as.integer(c(9, 16, 19, 20, 28, 29, 31))
  )
})

# 5. Next, we test adding ID

test_that("multiple methods with ID", {
  skip_if_not_installed("bigutilsr")
  skip_if_not_installed("MASS")
  skip_if_not_installed("dbscan", minimum_version = "1.3.0")
  skip_if_not_installed("ICS")
  skip_if_not_installed("ICSOutlier")
  skip_if_not_installed("loo")

  data <- datawizard::rownames_as_column(mtcars, var = "car")
  x <- attributes(check_outliers(
    data,
    method = c(
      "zscore",
      "zscore_robust",
      "iqr",
      "ci",
      "eti",
      "hdi",
      "bci",
      "mahalanobis",
      "mahalanobis_robust",
      "mcd",
      "optics",
      "lof"
    ),
    threshold = list(
      zscore = 2.2,
      zscore_robust = 2.2,
      iqr = 1.2,
      ci = 0.95,
      eti = 0.95,
      hdi = 0.90,
      bci = 0.95,
      mahalanobis = 20,
      mahalanobis_robust = 25,
      mcd = 25,
      optics = 14,
      lof = 0.005
    ),
    ID = "car",
    verbose = FALSE
  ))
  expect_identical(
    x$outlier_var$zscore$mpg$car,
    "Toyota Corolla"
  )
  skip_if(getRversion() > "4.4.0")
  expect_identical(
    x$outlier_count$all$car[1],
    "Maserati Bora"
  )
})


# 6. Next, we test models

test_that("cook which", {
  model <- lm(disp ~ mpg + hp, data = mtcars)
  expect_identical(
    which(check_outliers(model, method = "cook", threshold = list(cook = 0.85))),
    31L
  )
})

skip_on_ci()

## FIXME: Cannot use a single threshold, but only for this case
# test_that("cook which", {
#   model <- lm(disp ~ mpg + hp, data = mtcars)
#   expect_equal(
#     which(check_outliers(model, method = "cook", threshold = 0.85)),
#     # Error: The `threshold` argument must be NULL (for default values) or a list containing
#       threshold values for desired methods (e.g., `list('mahalanobis' = 7)`).
#     31
#   )
# })

test_that("cook multiple methods which", {
  skip_if_not_installed("dbscan", minimum_version = "1.3.0")
  model <- lm(disp ~ mpg + hp, data = mtcars)
  expect_identical(
    which(check_outliers(
      model,
      method = c("cook", "lof"),
      threshold = list(cook = 0.5, lof = 1)
    )),
    31L
  )
})

test_that("pareto which", {
  skip_on_cran()
  skip_if_not_installed("dbscan", minimum_version = "1.3.0")
  skip_if_not_installed("loo")
  skip_if_not_installed("rstanarm")
  set.seed(123)
  model <- rstanarm::stan_glm(mpg ~ qsec + wt, data = mtcars, refresh = 0)
  invisible(capture.output(model))

  expect_identical(
    which(check_outliers(model, method = "pareto", threshold = list(pareto = 0.5))),
    c(17L, 18L)
  )
})

test_that("BayesFactor which", {
  skip_if_not_installed("BayesFactor")
  set.seed(123)
  model <- BayesFactor::regressionBF(rating ~ ., data = attitude, progress = FALSE)
  expect_identical(
    which(check_outliers(model, threshold = list(mahalanobis = 15))),
    18L
  )
})


# 7. Next, we test grouped output

test_that("cook multiple methods which", {
  iris2 <- datawizard::data_group(iris, "Species")
  z <- attributes(check_outliers(iris2, method = c("zscore", "iqr")))
  expect_named(
    z$outlier_count,
    c("setosa", "versicolor", "virginica")
  )
})


test_that("check_outliers with invald data", {
  dd <- data.frame(y = as.difftime(0:5, units = "days"))
  m1 <- lm(y ~ 1, data = dd)
  expect_error(
    expect_message(
      check_outliers(m1),
      regex = "Date variables are not supported"
    ),
    regex = "No numeric variables found"
  )
})


test_that("check_outliers on numeric data only", {
  data(mtcars)
  # all predictors categorical
  mtcars$wt <- as.factor(mtcars$wt)
  mtcars$mpg <- as.factor(mtcars$mpg)
  model <- suppressWarnings(glm(vs ~ wt + mpg, data = mtcars, family = "binomial"))
  # one fixed effect per observation, so Cook's distance is not defined
  expect_error(
    check_outliers(model),
    regex = "n\\s+=\\s+32\\s+observations\\s+and\\s+p\\s+=\\s+32\\s+fixed"
  )
})


test_that("check_outliers with DHARMa", {
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  mt1 <- mtcars[, c(1, 3, 4)]
  # create some fake outliers and attach outliers to main df
  mt2 <- rbind(
    mt1,
    data.frame(
      mpg = c(37, 40),
      disp = c(300, 400),
      hp = c(110, 120)
    )
  )
  # fit model with outliers
  model <- lm(disp ~ mpg + hp, data = mt2)
  set.seed(123)
  res <- simulate_residuals(model)
  out <- check_outliers(res)
  expect_equal(
    out,
    structure(
      list(
        Coefficient = 0,
        Expected = 0.00796812749003984,
        CI_low = 0,
        CI_high = 0.102817924259013,
        p_value = 1
      ),
      class = c("check_outliers_simres", "list")
    ),
    ignore_attr = TRUE,
    tolerance = 1e-4
  )
  expect_identical(
    capture.output(print(out)),
    c(
      "# Outliers detection",
      "",
      "  Proportion of observed outliers: 0.00%",
      "  Proportion of expected outliers: 0.80%, 95% CI [0.00, 10.28]",
      ""
    )
  )
})


test_that("check_outliers numeric, z-score", {
  data(mtcars)
  out <- check_outliers(mtcars$mpg, method = "zscore", threshold = 2)
  expect_equal(which(as.numeric(out) == 1), c(18, 20))
})


test_that("influential observations plot data uses standardized residuals for lmer models", {
  skip_if_not_installed("lme4")
  # see #857
  m <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  out <- check_outliers(m)
  d <- attributes(out)$influential_obs
  p <- attributes(d)$n_params
  implied_cook <- d$Std_Residuals^2 * d$Hat / (p * (1 - d$Hat))
  expect_equal(implied_cook, d$Cooks_Distance, tolerance = 1e-6, ignore_attr = TRUE)
  expect_identical(
    which(implied_cook > attributes(out)$threshold$cook),
    which(as.numeric(out) == 1)
  )
})


test_that("influential observations plot data uses the Cook's distance threshold for lm models", {
  # see #916
  m <- lm(disp ~ mpg + hp, data = mtcars)
  for (th in list(NULL, list(cook = 2))) {
    out <- check_outliers(m, method = "cook", threshold = th)
    d <- attributes(out)$influential_obs
    expect_equal(attributes(d)$cook_levels, attributes(out)$threshold$cook)
    expect_identical(
      which(d$Influential == "Influential"),
      which(as.numeric(out) == 1)
    )
  }
})


test_that("check_outliers with psych", {
  skip_if_not_installed("psych")
  data(Harman.5, package = "psych")
  pc <- psych::principal(Harman.5, 2, rotate = "varimax")
  out <- check_outliers(pc)
  expect_equal(which(as.numeric(out) == 1), 5)
  out <- check_outliers(pc, threshold = 0.1)
  expect_equal(which(as.numeric(out) == 1), integer(0))
  out <- check_outliers(pc, threshold = 0.02)
  expect_equal(which(as.numeric(out) == 1), c(3, 5, 6, 8))
})

test_that("check_outliers() combines methods according to `aggregate`", {
  x <- mtcars[, c("mpg", "hp", "wt", "qsec")]
  methods <- c("zscore_robust", "iqr", "mahalanobis")
  score <- attr(check_outliers(x, method = methods), "data")$Outlier
  # the composite score has partial votes, so the rules differ
  expect_true(any(score > 0 & score < 0.5))

  flag <- function(...) as.vector(check_outliers(x, method = methods, ...))
  expect_identical(flag(), score > 0.5)
  expect_identical(flag(aggregate = "mean"), score > 0.5)
  expect_identical(flag(aggregate = "any"), score > 0)
  expect_identical(flag(aggregate = "all"), score == 1)
  expect_identical(flag(aggregate = 0.3), score >= 0.3)
  expect_gt(sum(flag(aggregate = "any")), sum(flag()))
  expect_lte(sum(flag(aggregate = "all")), sum(flag()))

  # the composite score is unchanged
  expect_identical(
    attr(check_outliers(x, method = methods, aggregate = "any"), "data")$Outlier,
    score
  )

  expect_error(check_outliers(x, method = methods, aggregate = "some"), regex = "aggregate")
  expect_error(check_outliers(x, method = methods, aggregate = 2), regex = "aggregate")
})

test_that("check_outliers() for models supports `aggregate`", {
  skip_if_not_installed("loo")
  m <- lm(dist ~ speed, data = cars)
  o <- check_outliers(m, method = c("cook", "pareto"), aggregate = "any")
  score <- attr(o, "data")$Outlier
  expect_identical(as.vector(o), score > 0)
  expect_identical(
    as.vector(check_outliers(m, method = c("cook", "pareto"), aggregate = "all")),
    score == 1
  )
})

test_that("check_outliers() words the note according to `aggregate`", {
  rules <- list(
    "more than half of the selected" = "mean",
    "at least one of the selected" = "any",
    "all of the selected" = "all",
    "at least 30% of the selected" = 0.3
  )
  m <- lm(mpg ~ wt + hp, data = mtcars)
  grouped <- datawizard::data_group(iris, "Species")
  for (i in seq_along(rules)) {
    inputs <- list(mtcars, m, grouped)
    for (x in inputs) {
      out <- check_outliers(
        x,
        method = c("zscore", "iqr"),
        threshold = list(zscore = 1.5, iqr = 0.5),
        aggregate = rules[[i]]
      )
      if (any(out)) {
        text <- paste(capture.output(print(out)), collapse = " ")
        expect_match(gsub(" +", " ", text), names(rules)[i], fixed = TRUE)
      }
    }
  }
})
