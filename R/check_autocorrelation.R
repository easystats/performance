#' @title Check model for independence of residuals.
#' @name check_autocorrelation
#'
#' @description Check model for independence of residuals, i.e. for autocorrelation
#' of error terms.
#'
#' @param x A model object, or an object returned by `simulate_residuals()`.
#' @param nsim Number of simulations for the Durbin-Watson-Test.
#' @param lag Number of lags for the Ljung-Box test of `Arima` models. If `NULL`
#' (default), the lag is `2 * frequency` for seasonal series and `10` otherwise,
#' limited to `n / 5`, following `forecast::checkresiduals()`.
#' @param time A vector with time values to specify the temporal order of the data.
#' Only used if `x` is an object returned by `simulate_residuals()` or by `DHARMa`.
#' @param maximum_lag Maximum lag of the residual autocorrelation function. Defaults
#' to the default selected by `stats::acf()`.
#' @param ... Currently not used for models. For simulated residuals, arguments are
#' passed to `DHARMa::testTemporalAutocorrelation()`.
#'
#' @return Invisibly returns the p-value of the test statistics. A p-value < 0.05
#' indicates autocorrelated residuals. The Durbin-Watson statistic is available
#' in the `statistic` attribute. The attribute `acf` is a data frame with the
#' columns `Lag`, `ACF`, `CI_low` and `CI_high`. It holds the autocorrelation of
#' the residuals at positive lags in observation steps and the bounds
#' `+-qnorm(0.975) / sqrt(n)` for independent residuals. Here, `n` counts
#' nonmissing residuals.
#' `plot()` draws this residual autocorrelogram and requires the *see* package.
#'
#' @family functions to check model assumptions and and assess model quality
#'
#' @details Performs a Durbin-Watson-Test to check for autocorrelated residuals.
#' For models of class `Arima` (from package *forecast* or `stats::arima()`), a
#' Ljung-Box test of the residuals is performed instead, with the degrees of
#' freedom adjusted for the number of estimated ARMA coefficients.
#'
#' In case of autocorrelation, robust standard errors return more accurate
#' results for the estimates, or maybe a mixed model with error term for the
#' cluster groups should be used.
#'
#' The autocorrelogram uses the residuals in the order of the observations in
#' the model. For simulated residuals, the (mean) scaled residuals are ordered
#' by `time`. Missing values are passed through by `stats::acf()`.
#'
#' @examples
#' m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
#' check_autocorrelation(m)
#' attr(check_autocorrelation(m), "acf")
#'
#' \donttest{
#' if (insight::check_if_installed("see", quietly = TRUE)) {
#'   plot(check_autocorrelation(m))
#' }
#' }
#' @export
check_autocorrelation <- function(x, ...) {
  UseMethod("check_autocorrelation")
}

#' @rdname check_autocorrelation
#' @export
check_autocorrelation.default <- function(x, nsim = 1000, maximum_lag = NULL, ...) {
  .is_model_valid(x)

  .residuals <- stats::residuals(x)
  n <- length(.residuals)
  dw <- .durbWats(.residuals)

  X <- insight::get_modelmatrix(x)
  mu <- stats::fitted(x)
  Y <- matrix(sample(.residuals, n * nsim, replace = TRUE), n, nsim) + matrix(mu, n, nsim)
  E <- stats::residuals(stats::lm(Y ~ X - 1))
  DW <- rbind(apply(E, 2, .durbWats))

  p <- (sum(dw < DW[1, ], na.rm = TRUE)) / nsim
  p.val <- 2 * (min(p, 1 - p))

  attr(p.val, "statistic") <- c(DW = dw)
  attr(p.val, "acf") <- .residual_acf(.residuals, maximum_lag)
  class(p.val) <- c("check_autocorrelation", "see_check_autocorrelation", class(p.val))
  p.val
}

#' @rdname check_autocorrelation
#' @export
check_autocorrelation.Arima <- function(x, lag = NULL, maximum_lag = NULL, ...) {
  .is_model_valid(x)

  .residuals <- as.numeric(stats::residuals(x))
  n <- length(.residuals)
  period <- x$arma[5]
  if (is.null(lag)) {
    lag <- if (period > 1) 2 * period else 10
    lag <- max(min(lag, floor(n / 5)), 1)
  }
  # degrees of freedom: number of estimated ARMA coefficients (p, q, P, Q)
  fitdf <- min(sum(x$arma[1:4]), lag - 1)
  test <- stats::Box.test(.residuals, lag = lag, type = "Ljung-Box", fitdf = fitdf)

  p.val <- unname(test$p.value)
  attr(p.val, "statistic") <- c(`Q*` = unname(test$statistic))
  attr(p.val, "df") <- c(df = unname(test$parameter))
  attr(p.val, "acf") <- .residual_acf(.residuals, maximum_lag)
  class(p.val) <- c("check_autocorrelation", "see_check_autocorrelation", class(p.val))
  p.val
}

#' @rdname check_autocorrelation
#' @export
check_autocorrelation.performance_simres <- function(
  x,
  time = NULL,
  maximum_lag = NULL,
  ...
) {
  insight::check_if_installed("DHARMa")

  if (is.null(time)) {
    insight::format_warning(
      "Data are assumed to be ordered by time. If this is not the case, please provide a `time` argument."
    )
    time <- seq_along(x$scaledResiduals)
  }

  # Use DHARMa's temporal autocorrelation test
  # This requires the residuals to be ordered by time
  # DHARMa::testTemporalAutocorrelation expects a DHARMa object
  result <- DHARMa::testTemporalAutocorrelation(x, time = time, plot = FALSE, ...)

  # Extract p-value from the result
  p.val <- result$p.value

  attr(p.val, "statistic") <- result$statistic
  # DHARMa averages residuals that share a time point and sorts by time
  res_by_time <- tapply(x$scaledResiduals, time, mean)
  attr(p.val, "acf") <- .residual_acf(as.vector(res_by_time), maximum_lag)
  class(p.val) <- c("check_autocorrelation", "see_check_autocorrelation", class(p.val))
  p.val
}

#' @export
check_autocorrelation.DHARMa <- check_autocorrelation.performance_simres

# methods ------------------------------

#' @export
plot.check_autocorrelation <- function(x, ...) {
  insight::check_if_installed("see", "for autocorrelation plots")
  NextMethod()
}


#' @export
print.check_autocorrelation <- function(x, ...) {
  if (x < 0.05) {
    insight::print_color(
      sprintf(
        "Warning: Autocorrelated residuals detected (%s).",
        insight::format_p(x)
      ),
      "red"
    )
  } else {
    insight::print_color(
      sprintf(
        "OK: Residuals appear to be independent and not autocorrelated (%s).",
        insight::format_p(x)
      ),
      "green"
    )
  }
  invisible(x)
}


# utilities -------------------------------

# residuals of `Arima` models, divided by the residual standard deviation
.arima_standardized_residuals <- function(model) {
  as.numeric(stats::residuals(model)) / sqrt(model$sigma2)
}

.durbWats <- function(.residuals) {
  n <- length(.residuals)
  den <- sum(.residuals^2, na.rm = TRUE)
  (sum((.residuals[2:n] - .residuals[1:(n - 1)])^2, na.rm = TRUE)) / den
}

.residual_acf <- function(.residuals, maximum_lag = NULL) {
  n <- sum(!is.na(.residuals))
  out <- stats::acf(
    .residuals,
    lag.max = maximum_lag,
    plot = FALSE,
    na.action = stats::na.pass
  )
  # drop lag 0, which is always 1
  keep <- as.vector(out$lag) > 0
  # acf() stores lag in time units for time series.
  lag <- round(as.vector(out$lag)[keep] * stats::frequency(.residuals))
  ci <- rep(stats::qnorm(0.975) / sqrt(n), length(lag))
  data.frame(
    Lag = lag,
    ACF = as.vector(out$acf)[keep],
    CI_low = -ci,
    CI_high = ci
  )
}
