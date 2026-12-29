#' @title Check model for (non-)constant error variance
#' @name check_heteroscedasticity
#'
#' @description Significance testing for linear regression models assumes that
#'   the model errors (or residuals) have constant variance. If this assumption
#'   is violated the p-values from the model are no longer reliable. For
#'   generalized linear models, or models from package *glmmTMB* with other
#'   families than Gaussian, no formal test is carried out, but a `plot()`
#'   method is available, i.e. you can run
#'   `plot(check_heteroscedasticity(model))`.
#'
#' @param x A model object.
#' @param ... Currently not used.
#'
#' @return The p-value of the test statistics. A p-value < 0.05 indicates a
#'   non-constant variance (heteroskedasticity). When a test is performed, the
#'   chi-squared statistic and degrees of freedom are available in the
#'   `statistic` and `df` attributes.
#'
#' @note There is also a [`plot()`-method](https://easystats.github.io/see/articles/performance.html)
#' implemented in the \href{https://easystats.github.io/see/}{\pkg{see}-package}.
#'
#' @details This test of the hypothesis of (non-)constant error is also called
#'   *Breusch-Pagan test* (\cite{1979}).
#'
#' @references Breusch, T. S., and Pagan, A. R. (1979) A simple test for heteroscedasticity
#' and random coefficient variation. Econometrica 47, 1287-1294.
#'
#' @family functions to check model assumptions and and assess model quality
#'
#' @examples
#' m <<- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
#' check_heteroscedasticity(m)
#'
#' # plot results
#' @examplesIf insight::check_if_installed("see", minimum_version = "0.9.1", quietly = TRUE)
#' x <- check_heteroscedasticity(m)
#' plot(x)
#' @export
check_heteroscedasticity <- function(x, ...) {
  UseMethod("check_heteroscedasticity")
}

#' @name check_heteroscedasticity
#' @aliases check_heteroscedasticity
#' @export
check_heteroskedasticity <- check_heteroscedasticity


# default ---------------------

#' @export
check_heteroscedasticity.default <- function(x, ...) {
  .is_model_valid(x)

  # only for linear models
  info <- insight::model_info(x)
  if (!info$is_linear) {
    msg <- "This Breusch-Pagan Test currently only works Gaussian models."
    if (info$is_count) {
      msg <- paste0(
        msg,
        " You may check your model for overdispersion or zero-inflation instead (see 'check_overdispersion()' and 'check_zeroinflation()')."
      )
    }
    insight::format_alert(msg)
    return(NULL)
  }

  r <- insight::get_residuals(x, type = "pearson")
  .check_heteroscedasticity_bp(x, r, object_name = insight::safe_deparse_symbol(substitute(x)))
}


#' @export
check_heteroscedasticity.Arima <- function(x, ...) {
  .is_model_valid(x)
  if (is.null(stats::fitted(x))) {
    insight::format_error(
      "Fitted values are not available for this model. Please fit the model with `forecast::Arima()`."
    )
  }
  .check_heteroscedasticity_bp(
    x,
    .arima_standardized_residuals(x),
    object_name = insight::safe_deparse_symbol(substitute(x))
  )
}


.check_heteroscedasticity_bp <- function(x, r, object_name = NULL) {
  # Scale by the mean squared residual, as in the original Breusch-Pagan test.
  # For `lm()` this equals df * sigma^2 / n, but it also keeps the statistic
  # independent of the units of the response for mixed models and for models
  # whose Pearson residuals are already divided by sigma (`lme()`, `gls()`).
  S.sq <- mean(r^2, na.rm = TRUE)

  .U <- (r^2) / S.sq
  mod <- stats::lm(.U ~ stats::fitted(x))

  SS <- stats::anova(mod)$`Sum Sq`
  RegSS <- sum(SS) - SS[length(SS)]
  Chisq <- RegSS / 2

  degrees_of_freedom <- 1L
  p.val <- stats::pchisq(Chisq, df = degrees_of_freedom, lower.tail = FALSE)

  attr(p.val, "statistic") <- c(BP = Chisq)
  attr(p.val, "df") <- c(df = degrees_of_freedom)
  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- object_name
  class(p.val) <- unique(c(
    "check_heteroscedasticity",
    "see_check_heteroscedasticity",
    class(p.val)
  ))

  p.val
}


#' @export
check_heteroscedasticity.glmmTMB <- function(x, ...) {
  # for linear models, compute p-value
  info <- insight::model_info(x)
  if (info$is_linear) {
    return(check_heteroscedasticity.default(x))
  }

  # no formal test for p-values for other families, only plots
  p.val <- NA
  obj_name <- insight::safe_deparse_symbol(substitute(x))

  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- obj_name
  class(p.val) <- unique(c(
    "check_heteroscedasticity",
    "see_check_heteroscedasticity",
    class(p.val)
  ))

  insight::format_alert(
    paste0(
      "There is only a `plot()` method for this model family. Please run `plot(check_heteroscedasticity(",
      obj_name,
      "))`."
    )
  )

  invisible(p.val)
}

#' @export
check_heteroscedasticity.glm <- check_heteroscedasticity.glmmTMB


# methods -----------------------

#' @export
print.check_heteroscedasticity <- function(x, ...) {
  # no formal test available, only plots
  if (is.na(x)) {
    insight::print_color(
      "No test available for this model family. Please use `plot()`.\n",
      "yellow"
    )
    return(invisible(x))
  }

  if (x < 0.05) {
    insight::print_color(
      sprintf(
        "Warning: Heteroscedasticity (non-constant error variance) detected (%s).\n",
        insight::format_p(x)
      ),
      "red"
    )
  } else {
    insight::print_color(
      sprintf(
        "OK: Error variance appears to be homoscedastic (%s).\n",
        insight::format_p(x)
      ),
      "green"
    )
  }
  invisible(x)
}


#' @export
plot.check_heteroscedasticity <- function(x, ...) {
  insight::check_if_installed("see", "for residual plots")
  NextMethod()
}
