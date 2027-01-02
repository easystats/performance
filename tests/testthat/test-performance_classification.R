test_that("performance_classification works for binary factors", {
  predicted <- factor(c("a", "a", "b", "b", "b", "a", "b", "a"))
  observed <- factor(c("a", "b", "b", "b", "a", "a", "b", "a"))
  out <- performance_classification(predicted, observed, positive = "b")
  expect_s3_class(out, "data.frame")
  expect_identical(out$Class, "b")
  # tp = 3, fp = 1, fn = 1, tn = 3
  expect_equal(out$Sensitivity, 0.75, tolerance = 1e-8)
  expect_equal(out$Specificity, 0.75, tolerance = 1e-8)
  expect_equal(out$PPV, 0.75, tolerance = 1e-8)
  expect_equal(out$NPV, 0.75, tolerance = 1e-8)
  expect_equal(out$Prevalence, 0.5, tolerance = 1e-8)
  expect_equal(out$Detection_Rate, 0.375, tolerance = 1e-8)
  expect_equal(out$Detection_Prevalence, 0.5, tolerance = 1e-8)
  expect_equal(out$Balanced_Accuracy, 0.75, tolerance = 1e-8)
  expect_equal(out$F1, 0.75, tolerance = 1e-8)
  overall <- attr(out, "overall")
  expect_equal(overall$Accuracy, 0.75, tolerance = 1e-8)
  expect_equal(overall$Kappa, 0.5, tolerance = 1e-8)
  expect_equal(overall$NIR, 0.5, tolerance = 1e-8)
  expect_output(print(out), "Accuracy")
})

test_that("performance_classification matches caret reference for multiple classes", {
  # reference values from caret::confusionMatrix() (see issue #350)
  ref <- rep(c(1:3, 2:3), c(50, 48, 14, 2, 36))
  pred <- rep(c(1, 2, 2, 3, 3), c(50, 48, 14, 2, 36))
  out <- performance_classification(pred, ref)
  expect_shape(out, nrow = 3L)
  expect_equal(out$Sensitivity, c(1, 0.96, 0.72), tolerance = 1e-3)
  expect_equal(out$Specificity, c(1, 0.86, 0.98), tolerance = 1e-3)
  expect_equal(out$PPV, c(1, 0.7742, 0.9474), tolerance = 1e-3)
  expect_equal(out$NPV, c(1, 0.9773, 0.875), tolerance = 1e-3)
  expect_equal(out$Balanced_Accuracy, c(1, 0.91, 0.85), tolerance = 1e-3)
  expect_equal(attr(out, "overall")$Accuracy, 0.8933, tolerance = 1e-3)
  expect_equal(attr(out, "overall")$Kappa, 0.84, tolerance = 1e-3)
})

test_that("performance_classification aligns different levels", {
  out <- performance_classification(c(1, 1, 0, 0), factor(c("0", "1", "1", "0")), positive = "1")
  expect_equal(out$Sensitivity, 0.5, tolerance = 1e-8)
  # a class that is never predicted
  out <- performance_classification(c("a", "a", "a"), c("a", "b", "b"))
  expect_shape(out, nrow = 1L)
  expect_error(performance_classification(1:3), "observed")
  expect_error(performance_classification(1:3, 1:2), "same length")
})

test_that("performance_classification works for binary glm", {
  m <- glm(vs ~ wt + mpg, data = mtcars, family = binomial())
  out <- performance_classification(m)
  pred <- as.integer(predict(m, type = "response") > 0.5)
  ref <- performance_classification(pred, mtcars$vs, positive = 1)
  expect_identical(out$Sensitivity, ref$Sensitivity)
  expect_identical(out$Class, "1")
  expect_identical(attr(out, "overall")$Accuracy, mean(pred == mtcars$vs))
  d <- mtcars
  d$vs <- factor(d$vs, labels = c("V", "S"))
  m2 <- glm(vs ~ wt + mpg, data = d, family = binomial())
  expect_identical(performance_classification(m2)$Class, "S")
  expect_identical(performance_classification(m2)$Sensitivity, out$Sensitivity)
  expect_error(performance_classification(lm(mpg ~ wt, data = mtcars)), "binary")
})

test_that("performance_classification expands weighted binomial models", {
  d <- data.frame(x = 1:10, n = 20, s = c(1, 2, 4, 6, 9, 11, 14, 16, 18, 19))
  long <- data.frame(
    x = rep(rep(d$x, 2), c(d$s, d$n - d$s)),
    y = rep(1:0, c(sum(d$s), sum(d$n - d$s)))
  )
  ref <- glm(y ~ x, binomial, long)
  expected <- table(as.integer(fitted(ref) > 0.5), long$y)

  m1 <- glm(s / n ~ x, binomial, d, weights = n)
  m2 <- glm(cbind(s, n - s) ~ x, binomial, d)
  w <- as.data.frame(table(x = long$x, y = long$y), stringsAsFactors = FALSE)
  w$x <- as.numeric(w$x)
  w$y <- as.numeric(w$y)
  m3 <- glm(y ~ x, binomial, w, weights = Freq)
  for (m in list(m1, m2, m3)) {
    tab <- attr(performance_classification(m), "confusion_matrix")
    expect_equal(as.vector(tab), as.vector(expected))
  }

  m4 <- suppressWarnings(glm(s / n ~ x, binomial, d))
  expect_error(performance_classification(m4), "whole numbers")
})

test_that("performance_classification takes the last factor level as positive", {
  o <- factor(c("yes", "yes", "no", "no", "no"), levels = c("yes", "no"))
  p <- factor(c("yes", "no", "no", "no", "no"), levels = levels(o))
  expect_identical(performance_classification(p, o)$Class, "no")
  expect_identical(performance_classification(c(2, 10, 10), c(2, 10, 2))$Class, "10")
})

test_that("performance_classification works with na.exclude", {
  d <- mtcars
  d$wt[2] <- NA
  m <- glm(vs ~ wt, binomial, d, na.action = na.exclude)
  out <- performance_classification(m)
  keep <- !is.na(d$wt)
  pred <- as.integer(fitted(m)[keep] > 0.5)
  expect_identical(attr(out, "overall")$Accuracy, mean(pred == d$vs[keep]))
})
