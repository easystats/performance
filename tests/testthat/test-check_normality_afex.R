skip_if_not_installed("afex")

test_that("check_normality() tests random deviations of afex_aov", {
  data(obk.long, package = "afex")
  a <- suppressMessages(afex::aov_ez(
    "id",
    "value",
    obk.long,
    between = "treatment",
    within = c("phase", "hour"),
    fun_aggregate = mean,
    include_aov = TRUE
  ))
  out <- check_normality(a, effects = "random")
  expect_s3_class(out, "check_normality")
  expect_identical(
    attributes(out)$re_groups,
    c("id", "id:phase", "id:hour", "id:phase:hour")
  )
  expect_length(out, 4)

  # compare with Shapiro-Wilk test of the subject-level deviations
  dev_id <- stats::proj(a$aov)[["id"]][, "Residuals"]
  dev_id <- dev_id[!duplicated(a$data$long$id)]
  expect_equal(
    as.vector(out[1]),
    stats::shapiro.test(dev_id)$p.value,
    tolerance = 1e-6
  )
  expect_length(dev_id, 16)
  expect_output(print(out), "Random effects 'id:phase'")

  # default is unchanged
  out_fixed <- check_normality(a)
  expect_length(out_fixed, 1)
  expect_identical(attributes(out_fixed)$effects, "fixed")
})

test_that("check_normality(effects = 'random') informs when strata are missing", {
  data(obk.long, package = "afex")
  a <- suppressMessages(afex::aov_ez(
    "id",
    "value",
    obk.long,
    between = "treatment",
    within = "phase",
    fun_aggregate = mean
  ))
  expect_message(check_normality(a, effects = "random"), "include_aov")
  out <- suppressMessages(check_normality(a, effects = "random"))
  expect_null(out)
})
