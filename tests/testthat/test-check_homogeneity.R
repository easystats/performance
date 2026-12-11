test_that("check_homogeneity | levene", {
  skip_if_not_installed("car")

  data("mtcars")
  mtcars$am_f <- factor(mtcars$am)
  mtcars$cyl_f <- factor(mtcars$cyl)
  m <- lm(mpg ~ am_f * cyl_f, data = mtcars)

  pm <- check_homogeneity(m, method = "levene")
  expect_equal(pm, 0.04086063, tolerance = 0.0001, ignore_attr = TRUE)
})

test_that("check_homogeneity | afex", {
  skip_if_not_installed("afex")

  data(obk.long, package = "afex")

  obk.long$treatment <- as.character(obk.long$treatment)
  suppressWarnings(suppressMessages({
    aM <- afex::aov_car(
      value ~ treatment * gender + Error(id / (phase * hour)),
      data = obk.long
    )

    aW <- afex::aov_car(value ~ Error(id / (phase * hour)), data = obk.long)

    aB <- afex::aov_car(value ~ treatment * gender + Error(id), data = obk.long)
  }))

  expect_error(check_homogeneity(aW), regexp = "Levene test")
  msg <- capture.output(expect_message(
    check_homogeneity(aB, method = "bartlett"),
    "Only"
  ))

  msg <- capture.output({
    pM <- check_homogeneity(aM)
  })
  msg <- capture.output({
    pB <- check_homogeneity(aB)
  })

  expect_equal(pM, 0.3496516, ignore_attr = TRUE, tolerance = 0.001)
  expect_equal(pB, 0.3496516, ignore_attr = TRUE, tolerance = 0.001)
})

test_that("check_homogeneity | t-test", {
  data(mtcars)
  expect_error(
    check_homogeneity(t.test(mtcars$mpg, mtcars$hp, var.equal = FALSE)),
    regex = "Test does not assume"
  )

  out <- t.test(mtcars$mpg, mtcars$hp, var.equal = TRUE)
  expect_equal(
    check_homogeneity(out),
    structure(
      6.18792236963585e-121,
      object_name = out,
      method = "Bartlett Test",
      class = c(
        "check_homogeneity",
        "see_check_homogeneity",
        "numeric"
      )
    ),
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
})

test_that("check_homogeneity | groups with one observation", {
  data(mtcars)
  m <- lm(mpg ~ wt, data = mtcars)
  expect_error(check_homogeneity(m), "fewer than 2")
  expect_error(check_homogeneity(m, method = "fligner"), "fewer than 2")

  m <- lm(mpg ~ 1, data = mtcars)
  expect_error(check_homogeneity(m), "has no predictors")

  m <- lm(len ~ supp + dose, data = ToothGrowth)
  expect_equal(
    check_homogeneity(m, method = "fligner"),
    stats::fligner.test(len ~ interaction(supp, dose), data = ToothGrowth)$p.value,
    ignore_attr = TRUE
  )
})
