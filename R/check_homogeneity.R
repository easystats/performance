#' Check model for homogeneity of variances
#'
#' Check model for homogeneity of variances between groups described
#' by independent variables in a model.
#'
#' @param x A linear model or an ANOVA object.
#' @param method Name of the method (underlying test) that should be performed
#'   to check the homogeneity of variances. May either be `"levene"` for
#'   Levene's Test for Homogeneity of Variance, `"bartlett"` for the
#'   Bartlett test (assuming normal distributed samples or groups),
#'   `"fligner"` for the Fligner-Killeen test (rank-based, non-parametric
#'   test), or `"auto"`. In the latter case, Bartlett test is used if the
#'   model response is normal distributed, else Fligner-Killeen test is used.
#' @param ... Arguments passed down to `car::leveneTest()`.
#'
#' @return Invisibly returns the p-value of the test statistics. A p-value <
#'   0.05 indicates a significant difference in the variance between the groups.
#'   The test statistic and degrees of freedom are available in the `statistic`
#'   and `df` attributes.
#'
#' @details Each unique value of a predictor, or each combination of values
#'   for more than one predictor, forms a group. The Bartlett and
#'   Fligner-Killeen tests need at least 2 observations in each group, so they
#'   cannot be used for models with continuous predictors. Use
#'   [`check_heteroscedasticity()`] for these models.
#'
#' @note There is also a [`plot()`-method](https://easystats.github.io/see/articles/performance.html)
#' implemented in the \href{https://easystats.github.io/see/}{\pkg{see}-package}.
#'
#' @family functions to check model assumptions and and assess model quality
#'
#' @examples
#' model <<- lm(len ~ supp + dose, data = ToothGrowth)
#' check_homogeneity(model)
#'
#' # plot results
#' @examplesIf insight::check_if_installed("see", minimum_version = "0.9.1", quietly = TRUE)
#' result <- check_homogeneity(model)
#' plot(result)
#' @export
check_homogeneity <- function(x, method = "bartlett", ...) {
  UseMethod("check_homogeneity")
}


# default -------------------------

#' @export
check_homogeneity.default <- function(x, method = "bartlett", ...) {
  method <- insight::validate_argument(
    method,
    c("bartlett", "fligner", "levene", "auto")
  )

  resp <- insight::find_response(x)
  pred <- insight::find_predictors(x, component = "conditional", flatten = TRUE)

  if (!length(pred)) {
    insight::format_error(
      "The model has no predictors, so there are no groups to compare variances between."
    )
  }

  # edge case, whitespace in name, so surround with backticks
  ws_pred <- pred != make.names(pred)
  if (any(ws_pred)) {
    pred[ws_pred] <- paste0("`", pred[ws_pred], "`")
  }

  if (length(pred) > 1) {
    pred <- paste0("interaction(", toString(pred), ")", collapse = "")
  }

  f <- stats::as.formula(sprintf("%s ~ %s", resp, pred))

  if (method == "auto") {
    check <- tryCatch(
      {
        utils::capture.output(p <- check_normality(x)) # nolint
        p
      },
      error = function(e) {
        NULL
      }
    )

    if (is.null(check)) {
      insight::print_color(
        "'check_homogeneity()' cannot perform check for normality. Please specify the 'method'-argument for the test of equal variances.\n",
        "red"
      ) # nolint
      return(NULL)
    }

    method <- ifelse(check < 0.05, "fligner", "bartlett")
  }

  # each unique value of a predictor is a group, so continuous predictors give
  # groups with one observation, which have no variance
  if (method != "levene") {
    model_data <- stats::model.frame(f, data = insight::get_data(x, verbose = FALSE))
    if (any(table(factor(model_data[[2]])) < 2)) {
      insight::format_error(
        "Some groups formed by the predictors have fewer than 2 observations, so their variances cannot be compared.",
        "This happens with continuous predictors. Use `check_heteroscedasticity()` for such models."
      )
    }
  }

  if (method == "fligner") {
    # nolint
    r <- stats::fligner.test(f, data = insight::get_data(x, verbose = FALSE))
  } else if (method == "bartlett") {
    r <- stats::bartlett.test(f, data = insight::get_data(x, verbose = FALSE))
  } else {
    insight::check_if_installed("car")
    r <- .levene_test_result(car::leveneTest(x, ...))
  }

  method.string <- switch(
    method,
    bartlett = "Bartlett Test",
    fligner = "Fligner-Killeen Test",
    levene = "Levene's Test"
  )

  p.val <- r$p.value
  attr(p.val, "statistic") <- r$statistic
  attr(p.val, "df") <- r$parameter
  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  attr(p.val, "method") <- method.string
  class(p.val) <- unique(c("check_homogeneity", "see_check_homogeneity", class(p.val)))

  p.val
}


# methods -----------------------

#' @export
print.check_homogeneity <- function(x, ...) {
  method.string <- attributes(x)$method
  if (is.na(x)) {
    insight::format_warning(paste0("Could not perform ", method.string, "."))
  } else if (x < 0.05) {
    insight::print_color(
      sprintf(
        "Warning: Variances differ between groups (%s, p = %.3f).\n",
        method.string,
        x
      ),
      "red"
    )
  } else {
    insight::print_color(
      sprintf(
        "OK: There is not clear evidence for different variances across groups (%s, p = %.3f).\n",
        method.string,
        x
      ),
      "green"
    )
  }
  invisible(x)
}


#' @export
plot.check_homogeneity <- function(x, ...) {
  insight::check_if_installed("see", "for homogeneity plots")
  NextMethod()
}


# other classes -----------------------------

#' @rdname check_homogeneity
#' @export
check_homogeneity.afex_aov <- function(x, method = "levene", ...) {
  insight::check_if_installed("car")

  if (tolower(method) != "levene") {
    insight::format_alert(
      "Only Levene's test for homogeneity supported for `afex_aov()`."
    )
  }

  if (length(attr(x, "between")) == 0) {
    insight::format_error(
      "Levene test is only aplicable to ANOVAs with between-subjects factors."
    )
  }

  long_data <- x$data$long # Use this to also get id column
  dv <- attr(x, "dv")
  id <- attr(x, "id")
  between <- names(attr(x, "between"))
  is_covar <- vapply(attr(x, "between"), is.null, logical(1))

  ag_data <- stats::aggregate(long_data[, dv], long_data[, c(between, id)], mean)
  colnames(ag_data)[length(c(between, id)) + 1] <- dv

  if (any(is_covar)) {
    between <- between[!is_covar]
    if (!length(between)) {
      insight::format_error(
        "Levene's test is not appropriate when all between-subjects variables are quantitative covariates."
      )
    }
    insight::format_alert(
      "Levene's test is not appropriate with quantitative explanatory variables. Testing assumption of homogeneity among factor groups only." # nolint
    )
  }

  # ## TODO maybe add as option?
  # warning("Testing assumption of homogeneity on residualzied data among factor groups only.", call. = FALSE)
  # ag_data[dv] <- stats::residuals(stats::lm(ag_data[,dv] ~ as.matrix(ag_data[between[is_covar]])))

  form <- stats::formula(paste0(dv, "~", paste(between, collapse = "*")))
  test <- .levene_test_result(car::leveneTest(form, ag_data, center = mean, ...))

  p.val <- test$p.value
  attr(p.val, "statistic") <- test$statistic
  attr(p.val, "df") <- test$parameter
  attr(p.val, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  attr(p.val, "method") <- "Levene's Test"
  class(p.val) <- unique(c("check_homogeneity", "see_check_homogeneity", class(p.val)))

  p.val
}


.levene_test_result <- function(test) {
  list(
    p.value = test[1, "Pr(>F)"],
    statistic = c(F = test[1, "F value"]),
    parameter = c("num df" = test[1, "Df"], "denom df" = test[2, "Df"])
  )
}
