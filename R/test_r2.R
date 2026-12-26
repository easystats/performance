#' @title Test the difference in R2 of nested linear models
#' @name test_r2
#'
#' @description Compares the R2 of nested linear models in sequential order.
#'   For each model, the function returns R2, the change in R2 (delta R2) to
#'   the previous model, a percentile bootstrap confidence interval of delta
#'   R2, and the p-value of the F-test for the added predictors.
#'
#' @param ... Two or more nested linear models (`lm`), fitted to the same data.
#' @param ci Confidence level of the bootstrap interval for delta R2. Use
#'   `NULL` to skip the bootstrap.
#' @param iterations Number of bootstrap samples.
#' @param verbose Toggle warnings and messages.
#'
#' @return A data frame of class `test_performance` with the columns `Name`,
#'   `Model`, `R2`, `R2_delta`, `CI_low`, `CI_high` (if `ci` is not `NULL`),
#'   `df_diff`, `F`, and `p`.
#'
#' @details
#' Models are ordered by their residual degrees of freedom, as in
#' [`test_wald()`]. The first model is the reference and has no delta R2.
#' The bootstrap resamples the rows of the data and refits all models in each
#' sample. Delta R2 is non-negative for nested models, so the percentile
#' interval is biased upwards and its lower limit is close to zero for small
#' effects. Set a seed with [`set.seed()`] to reproduce the interval. The
#' F-test is the same test as [`test_wald()`] and equals the
#' test of delta R2 for nested linear models.
#'
#' The R2 difference is only meaningful for linear models, for which the
#' total variance does not change between models. Generalized linear models
#' are not supported.
#'
#' @seealso [`test_performance()`], [`test_wald()`], [`r2()`]
#'
#' @examples
#' m1 <- lm(mpg ~ wt, data = mtcars)
#' m2 <- lm(mpg ~ wt + hp, data = mtcars)
#' m3 <- lm(mpg ~ wt + hp + qsec, data = mtcars)
#' set.seed(123)
#' test_r2(m1, m2, m3, iterations = 200)
#' @export
test_r2 <- function(..., ci = 0.95, iterations = 1000, verbose = TRUE) {
  # Attribute class to list and get names from the calling environment
  my_objects <- insight::ellipsis_info(..., only_models = TRUE)

  # validation checks (will throw error if non-valid objects)
  my_objects <- .test_performance_checks(my_objects, verbose = verbose)

  # ensure proper object names
  my_objects <- .check_objectnames(
    my_objects,
    sapply(match.call(expand.dots = FALSE)[["..."]], as.character) # nolint: undesirable_function_linter.
  )

  if (!inherits(my_objects, "ListNestedRegressions")) {
    insight::format_error("`test_r2()` requires nested models.")
  }
  if (!all(vapply(my_objects, function(m) inherits(m, "lm") && !inherits(m, "glm"), logical(1)))) {
    insight::format_error("`test_r2()` is only available for linear models (`lm`).")
  }

  # F-test and ordering of the models
  out <- .test_wald(my_objects, test = "F")
  # order of the models as used in the table
  nested_models <- my_objects[match(out$Name, names(my_objects))]
  if (anyNA(match(out$Name, names(my_objects)))) {
    nested_models <- my_objects
  }

  r2_values <- vapply(nested_models, function(m) summary(m)$r.squared, numeric(1))
  delta <- c(NA_real_, diff(r2_values))

  result <- data.frame(
    Name = out$Name,
    Model = out$Model,
    R2 = unname(r2_values),
    R2_delta = delta,
    stringsAsFactors = FALSE
  )

  if (!is.null(ci)) {
    boot <- .test_r2_bootstrap(nested_models, iterations = iterations)
    alpha <- (1 - ci) / 2
    bounds <- apply(boot, 2, stats::quantile, probs = c(alpha, 1 - alpha), na.rm = TRUE)
    result$CI_low <- c(NA_real_, bounds[1, ])
    result$CI_high <- c(NA_real_, bounds[2, ])
  }

  result$df_diff <- out$df_diff
  result$F <- out$F
  result$p <- out$p

  attr(result, "is_nested") <- TRUE
  class(result) <- c("test_performance", class(result))
  result
}


# bootstrap delta R2 between consecutive models, returns an
# iterations x (n_models - 1) matrix
.test_r2_bootstrap <- function(objects, iterations = 1000) {
  # data of the largest model contains the variables of all models
  largest <- objects[[length(objects)]]
  model_data <- insight::get_data(largest, verbose = FALSE)
  n <- nrow(model_data)
  models <- unname(as.list(objects))

  boot <- matrix(NA_real_, nrow = iterations, ncol = length(models) - 1L)
  for (i in seq_len(iterations)) {
    sample_data <- model_data[sample.int(n, replace = TRUE), , drop = FALSE]
    r2_boot <- vapply(
      models,
      function(m) {
        tryCatch(
          summary(stats::update(m, data = sample_data))$r.squared,
          error = function(e) NA_real_
        )
      },
      numeric(1)
    )
    boot[i, ] <- diff(r2_boot)
  }
  boot
}
