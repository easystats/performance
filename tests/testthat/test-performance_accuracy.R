test_that("performance_accuracy reports held-out R2 when requested", {
  model <- lm(mpg ~ wt + cyl, data = mtcars)

  set.seed(44)
  folds <- .crossv_kfold(mtcars, k = 5)
  scores <- vapply(
    folds,
    function(fold) {
      training_model <- update(model, data = mtcars[fold$train, ])
      test_data <- mtcars[fold$test, ]
      observed <- test_data$mpg
      predicted <- predict(training_model, newdata = test_data)
      1 - mean((predicted - observed)^2) / mean((observed - mean(observed))^2)
    },
    numeric(1)
  )

  set.seed(44)
  accuracy <- performance_accuracy(model, ci = 0.8, metric = "r2")

  expect_lt(min(scores), 0)
  expect_identical(accuracy$Method, "Cross-validated R2")
  expect_equal(accuracy$Accuracy, mean(scores), tolerance = 1e-12)
  expect_equal(accuracy$SE, sd(scores), tolerance = 1e-12)
  expect_equal(
    c(accuracy$CI_low, accuracy$CI_high),
    unname(quantile(scores, c(0.1, 0.9))),
    tolerance = 1e-12
  )

  set.seed(44)
  cv <- performance_cv(model, method = "k_fold", stack = FALSE, metrics = "R2")
  expect_equal(accuracy$Accuracy, cv$R2, tolerance = 1e-12)
  expect_equal(accuracy$SE, cv$R2_SE, tolerance = 1e-12)
})

test_that("the explicit correlation and the existing default agree", {
  model <- lm(mpg ~ wt + cyl, data = mtcars)
  for (method in c("cv", "boot")) {
    set.seed(44)
    default <- performance_accuracy(model, method, 5, 10, 0.8, FALSE)
    set.seed(44)
    correlation <- performance_accuracy(model, method, 5, 10, 0.8, FALSE, "correlation")
    expect_identical(correlation, default)
  }
})

test_that("performance_accuracy handles undefined fold R2 and validates the metric", {
  model <- lm(mpg ~ wt + cyl, data = mtcars)
  set.seed(44)
  accuracy <- performance_accuracy(model, k = nrow(mtcars), metric = "r2")
  expect_true(all(is.na(c(
    accuracy$Accuracy,
    accuracy$SE,
    accuracy$CI_low,
    accuracy$CI_high
  ))))

  expect_error(
    performance_accuracy(model, method = "boot", metric = "r2"),
    'method = "cv"',
    fixed = TRUE
  )
  expect_error(
    performance_accuracy(model, metric = "unknown"),
    "Invalid option for argument",
    fixed = TRUE
  )
  binomial <- glm(vs ~ wt + mpg, data = mtcars, family = "binomial")
  expect_error(
    performance_accuracy(binomial, metric = "r2"),
    "linear models",
    fixed = TRUE
  )
})

test_that("a fold R2 that overflows is treated as missing", {
  expect_identical(.performance_accuracy_r2(c(1, 1), c(0, 1e-155)), NA_real_)
})
