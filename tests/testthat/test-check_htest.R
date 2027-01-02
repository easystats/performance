# The p-values are compared on the log scale, because `expect_equal()` uses
# absolute differences for values near zero and accepts any two small p-values.
expect_same_p <- function(object, expected) {
  expect_equal(log(as.vector(object)), log(expected), tolerance = 1e-6)
}

shapiro_p <- function(x) stats::shapiro.test(x)$p.value


test_that("check_normality | t-test, equal variances", {
  data(mtcars)
  m <- lm(mpg ~ factor(am), data = mtcars)
  out <- check_normality(t.test(mtcars$mpg ~ mtcars$am, var.equal = TRUE))
  expect_s3_class(out, "check_normality")
  expect_equal(as.vector(out), 0.8766907, tolerance = 1e-5)
  expect_same_p(out, shapiro_p(rstandard(m)))
  expect_shape(attributes(out)$qq, nrow = nrow(mtcars))

  # two vectors, also with different lengths
  d <- data.frame(
    y = c(mtcars$mpg, mtcars$hp),
    g = rep(c("a", "b"), each = 32),
    stringsAsFactors = FALSE
  )
  out <- check_normality(t.test(mtcars$mpg, mtcars$hp, var.equal = TRUE))
  expect_same_p(out, shapiro_p(rstandard(lm(y ~ g, data = d))))

  d <- data.frame(
    y = c(mtcars$mpg[1:12], mtcars$qsec),
    g = rep(c("a", "b"), times = c(12, 32)),
    stringsAsFactors = FALSE
  )
  out <- check_normality(t.test(mtcars$mpg[1:12], mtcars$qsec, var.equal = TRUE))
  expect_same_p(out, shapiro_p(rstandard(lm(y ~ g, data = d))))
})


test_that("check_normality | Welch t-test", {
  data(mtcars)
  out <- check_normality(t.test(mtcars$mpg ~ mtcars$am))
  expected <- tapply(mtcars$mpg, mtcars$am, shapiro_p)
  expect_equal(as.vector(out), c(0.8987358, 0.5362729), tolerance = 1e-5)
  expect_same_p(out, as.vector(expected))
  expect_identical(attributes(out)$units, c("Group1", "Group2"))
  # one statistic for each p-value
  expect_equal(
    attributes(out)$statistic,
    as.vector(tapply(mtcars$mpg, mtcars$am, function(i) shapiro.test(i)$statistic)),
    ignore_attr = TRUE
  )
  # Q-Q data would only describe the first group
  expect_null(attributes(out)$qq)
  expect_identical(
    capture.output(print(out)),
    c(
      "OK: Group1 appear as normally distributed (p = 0.899).",
      "OK: Group2 appear as normally distributed (p = 0.536)."
    )
  )

  out <- check_normality(t.test(mtcars$mpg, mtcars$hp))
  expect_same_p(out, c(shapiro_p(mtcars$mpg), shapiro_p(mtcars$hp)))
})


test_that("check_normality | samples with two values", {
  data(mtcars)
  msg <- "test for normality is not available"
  expect_message(
    {
      out <- check_normality(t.test(mtcars$hp[3:4], mtcars$mpg))
    },
    msg
  )
  expect_same_p(out, shapiro_p(mtcars$mpg))
  expect_length(attributes(out)$statistic, 1)
  expect_identical(
    capture.output(print(out)),
    "OK: Group2 appear as normally distributed (p = 0.123)."
  )

  expect_message(
    expect_message(
      expect_null(check_normality(t.test(mtcars$hp[3:4], mtcars$mpg[3:4]))),
      msg
    ),
    msg
  )
  expect_message(expect_null(check_normality(t.test(mtcars$hp[3:4]))), msg)
})


test_that("check_normality | one-sample and paired t-test", {
  data(mtcars)
  out <- check_normality(t.test(mtcars$mpg))
  expect_same_p(out, shapiro_p(mtcars$mpg))

  expected <- shapiro_p(mtcars$mpg - mtcars$hp)
  out <- check_normality(t.test(mtcars$mpg, mtcars$hp, paired = TRUE))
  expect_same_p(out, expected)
  out <- check_normality(t.test(Pair(mtcars$mpg, mtcars$hp) ~ 1))
  expect_same_p(out, expected)

  # pairs stay aligned when values are missing
  data(airquality)
  out <- check_normality(t.test(airquality$Ozone, airquality$Solar.R, paired = TRUE))
  expect_same_p(out, shapiro_p(airquality$Ozone - airquality$Solar.R))
})


test_that("check_normality | var.test", {
  data(mtcars)
  out <- check_normality(var.test(mtcars$mpg[1:12], mtcars$hp))
  expect_same_p(out, c(shapiro_p(mtcars$mpg[1:12]), shapiro_p(mtcars$hp)))

  # the group codes are not the second sample
  out <- check_normality(var.test(mtcars$mpg ~ mtcars$am))
  expect_same_p(out, as.vector(tapply(mtcars$mpg, mtcars$am, shapiro_p)))
})


test_that("check_normality | oneway.test", {
  data(mtcars)
  out <- check_normality(oneway.test(mtcars$mpg ~ mtcars$cyl, var.equal = TRUE))
  expect_same_p(out, shapiro_p(rstandard(lm(mpg ~ factor(cyl), data = mtcars))))

  # a numeric group is not a second sample
  out <- check_normality(oneway.test(mtcars$mpg ~ mtcars$cyl))
  expect_same_p(out, as.vector(tapply(mtcars$mpg, mtcars$cyl, shapiro_p)))
  expect_length(attributes(out)$statistic, 3)
  expect_identical(attributes(out)$units, c("Group1", "Group2", "Group3"))
  expect_null(attributes(out)$qq)
})


test_that("check_homogeneity | htest", {
  data(mtcars)
  out <- check_homogeneity(t.test(mtcars$mpg ~ mtcars$am, var.equal = TRUE))
  expect_s3_class(out, "check_homogeneity")
  expect_equal(as.vector(out), 0.07248272, tolerance = 1e-5)
  expect_same_p(out, bartlett.test(mpg ~ am, data = mtcars)$p.value)

  out <- check_homogeneity(t.test(mtcars$mpg, mtcars$hp, var.equal = TRUE))
  expect_same_p(out, bartlett.test(list(mtcars$mpg, mtcars$hp))$p.value)

  out <- check_homogeneity(oneway.test(mtcars$mpg ~ mtcars$cyl, var.equal = TRUE))
  expect_same_p(out, bartlett.test(mpg ~ cyl, data = mtcars)$p.value)

  expect_error(
    check_homogeneity(t.test(mtcars$mpg, mtcars$hp)),
    regex = "Test does not assume"
  )
})


test_that("check_symmetry | wilcox.test", {
  data(mtcars)
  expected <- as.vector(check_symmetry(mtcars$mpg - mtcars$qsec))
  suppressWarnings({
    w1 <- wilcox.test(mtcars$mpg, mtcars$qsec, paired = TRUE)
    w2 <- wilcox.test(Pair(mtcars$mpg, mtcars$qsec) ~ 1)
    w3 <- wilcox.test(mtcars$mpg)
  })
  expect_same_p(check_symmetry(w1), expected)
  expect_same_p(check_symmetry(w2), expected)
  expect_same_p(check_symmetry(w3), as.vector(check_symmetry(mtcars$mpg)))
})
