#' @title Prediction-based R2
#' @name r2_prediction
#'
#' @description Calculates R2 from the model's predictions and the observed
#'   response. The result does not depend on how the model is parameterized.
#'   In contrast, `summary.lm()` and [`r2()`] for linear models change the
#'   formula of R2 when the formula contains no intercept, even if the model
#'   matrix contains an intercept column (see #491). R2 values from models
#'   without an intercept are not comparable to those from models with one.
#'
#' @param model A statistical model with a numeric response. Predictions are
#'   obtained on the scale of the response with [`insight::get_predicted()`].
#' @param method Character. Either `"variance"` (default) or
#'   `"correlation"`. See 'Details'.
#' @param verbose Toggle warnings and messages.
#' @param ... Currently not used.
#'
#' @return A list of class `r2_generic` with the element `R2`.
#'
#' @details
#' With `method = "variance"`, R2 is `1 - Var(y - y_hat) / Var(y)`, where `y` is
#' the observed response and `y_hat` the predicted value. This version can be
#' negative if the predictions are worse than the mean of the response.
#'
#' With `method = "correlation"`, R2 is the squared Pearson correlation between
#' `y` and `y_hat`. This version is never negative and ignores differences in
#' location and scale between predictions and observations.
#'
#' For linear models with an intercept, both methods equal the usual R2.
#'
#' @seealso [`r2()`], [`r2_efron()`]
#'
#' @examples
#' data <- mtcars
#' data$M <- model.matrix(~ 1 + hp, data = data)
#' m1 <- lm(mpg ~ 1 + hp, data = data)
#' m2 <- lm(mpg ~ 0 + M, data = data) # same model, no intercept term
#'
#' r2(m1)
#' r2(m2)
#'
#' r2_prediction(m1)
#' r2_prediction(m2)
#' r2_prediction(m2, method = "correlation")
#' @export
r2_prediction <- function(model, method = c("variance", "correlation"), ...) {
  UseMethod("r2_prediction")
}


#' @rdname r2_prediction
#' @export
r2_prediction.default <- function(
  model,
  method = "variance",
  verbose = TRUE,
  ...
) {
  method <- insight::validate_argument(method, c("variance", "correlation"))

  y <- datawizard::to_numeric(
    insight::get_response(model, verbose = FALSE),
    dummy_factors = FALSE,
    preserve_levels = TRUE
  )
  y_hat <- as.numeric(
    insight::get_predicted(model, predict = "expectation", ci = NULL, verbose = FALSE)
  )

  if (!is.numeric(y) || is.matrix(y) || length(y) != length(y_hat)) {
    if (isTRUE(verbose)) {
      insight::format_alert(
        sprintf(
          "`r2_prediction()` does not support models of class `%s`.",
          class(model)[1]
        )
      )
    }
    return(NULL)
  }

  complete <- stats::complete.cases(y, y_hat)
  y <- y[complete]
  y_hat <- y_hat[complete]

  r2 <- if (method == "variance") {
    1 - stats::var(y - y_hat) / stats::var(y)
  } else {
    stats::cor(y, y_hat)^2
  }

  out <- list(R2 = c(`prediction R2` = r2))
  attr(out, "model_type") <- "Prediction-based"
  class(out) <- c("r2_generic", class(out))
  out
}
