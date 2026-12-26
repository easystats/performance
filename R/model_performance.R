#' @title Model Performance
#' @name model_performance
#'
#' @description See the documentation for your object's class:
#'
#'  - [Frequentist Regressions][model_performance.lm]
#'  - [Instrumental Variables Regressions][model_performance.ivreg]
#'  - [Mixed models][model_performance.merMod]
#'  - [Bayesian models][model_performance.stanreg]
#'  - [CFA / SEM lavaan models][model_performance.lavaan]
#'  - [Meta-analysis models][model_performance.rma]
#'
#' @seealso [`compare_performance()`][compare_performance] to compare performance of many different models.
#'
#' @param model Statistical model.
#' @param ... Arguments passed to or from other methods, resp. for
#'   `compare_performance()`, one or multiple model objects (also of
#'   different classes). Methods that compute regression indices accept the
#'   argument `metrics`. In addition to a character vector of metric names,
#'   `metrics` can be a named list that contains functions, see section
#'   "Custom metrics".
#'
#' @return A data frame (with one row) and one column per "index" (see `metrics`).
#'
#' @details `model_performance()` correctly detects transformed response and
#' returns the "corrected" AIC and BIC value on the original scale. To get back
#' to the original scale, the likelihood of the model is multiplied by the
#' Jacobian/derivative of the transformation.
#'
#' @section Custom metrics:
#' `metrics` can be a list. Unnamed character elements are metric names that
#' the method for the model class computes. Named elements that are functions
#' are called with the model as only argument. Each function must return a
#' single value, or a named vector or one-row data frame, which adds one column
#' per element. For a single value, the list name is the column name.
#' A function that returns `NULL` or another empty result raises an
#' error. Built-in and custom metric columns must have unique names.
#'
#' @examples
#' model <- lm(mpg ~ wt + cyl, data = mtcars)
#' model_performance(model)
#'
#' # add custom metrics
#' model_performance(
#'   model,
#'   metrics = list("R2", N = insight::n_obs, Sigma = insight::get_sigma)
#' )
#'
#' model <- glm(vs ~ wt + mpg, data = mtcars, family = "binomial")
#' model_performance(model)
#' @export
model_performance <- function(model, ...) {
  if (is.list(list(...)$metrics)) {
    return(.model_performance_custom(model, ...))
  }
  UseMethod("model_performance")
}


# compute built-in metrics and add the results of user-supplied functions
.model_performance_custom <- function(model, metrics, ...) {
  metrics <- as.list(metrics)
  is_fun <- vapply(metrics, is.function, logical(1))
  fun_names <- names(metrics)
  if (is.null(fun_names)) {
    fun_names <- rep("", length(metrics))
  }
  is_chr <- !is_fun & vapply(metrics, is.character, logical(1))
  if (!all(is_fun | is_chr) || any(is_fun & !nzchar(fun_names))) {
    insight::format_error(
      "Elements of `metrics` must be metric names or named functions."
    )
  }

  built_in <- unlist(metrics[is_chr], use.names = FALSE)
  if (length(built_in)) {
    out <- model_performance(model, metrics = built_in, ...)
  } else {
    out <- NULL
  }

  extra <- lapply(which(is_fun), function(i) {
    result <- unlist(metrics[[i]](model))
    if (!length(result)) {
      insight::format_error(sprintf("Custom metric `%s` must return at least one value.", fun_names[i]))
    }
    if (length(result) == 1L) {
      names(result) <- fun_names[i]
    } else if (is.null(names(result))) {
      names(result) <- paste0(fun_names[i], seq_along(result))
    }
    as.list(result)
  })
  extra <- as.data.frame(do.call(c, unname(extra)), check.names = FALSE)
  extra_names <- names(extra)
  duplicates <- unique(c(intersect(names(out), extra_names), extra_names[duplicated(extra_names)]))
  if (length(duplicates)) {
    insight::format_error(sprintf("Duplicate metric column names: %s.", paste0("`", duplicates, "`", collapse = ", ")))
  }

  if (is.null(out)) {
    return(.as_performance_model(extra))
  }
  if (!ncol(extra)) {
    return(out)
  }

  attr_out <- attributes(out)
  out <- cbind(out, extra)
  attributes(out)[setdiff(names(attr_out), c("names", "row.names"))] <-
    attr_out[setdiff(names(attr_out), c("names", "row.names"))]
  out
}


#' @rdname model_performance
#' @export
performance <- model_performance


.as_performance_model <- function(x) {
  class(x) <- c("performance_model", "data.frame")
  x
}
