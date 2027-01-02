#' @title Classification indices from a confusion matrix
#' @name performance_classification
#'
#' @description
#' Computes indices derived from the confusion matrix of predicted versus
#' observed classes. Overall indices are accuracy (with confidence interval),
#' the no information rate (NIR), and Cohen's Kappa. Per-class indices (one
#' class versus all others) are sensitivity, specificity, positive and negative
#' predictive value, prevalence, detection rate, detection prevalence,
#' balanced accuracy, and F1. The definitions follow
#' `caret::confusionMatrix()`, but no additional package is required.
#'
#' @param x A vector or factor of predicted classes, or a model with binary
#'   outcome (e.g., a `glm` with binomial family).
#' @param observed A vector or factor of observed classes with the same length
#'   as `x`. Only used if `x` is not a model.
#' @param positive Level that is treated as the positive class for binary
#'   outcomes. By default, this is the last level of the observed outcome,
#'   which is the modeled event for binary models. Ignored for outcomes with
#'   more than two levels, where indices are reported for each class.
#' @param threshold Probability above which a model predicts the positive
#'   class. Only used if `x` is a model.
#' @param ci Confidence level for the accuracy, based on an exact binomial
#'   test.
#' @param ... Currently not used.
#'
#' @details
#' Predicted and observed values are aligned to the union of their values, so
#' that the confusion matrix is square. This avoids releveling the inputs
#' manually. Observations with missing predicted or observed values are
#' dropped. The levels of a factor `observed` keep their order. Other values are
#' sorted, numbers as numbers.
#'
#' For binomial models, each case counts as often as its prior weight says. A
#' proportion or `cbind(successes, failures)` response is expanded into the
#' single successes and failures. These counts must be whole numbers.
#'
#' For binary outcomes, the returned data frame has one row for the positive
#' class. For outcomes with more than two classes, it has one row per class.
#' Overall indices (`Accuracy`, its confidence limits, `NIR`, `p_Accuracy_NIR`
#' for the one-sided test of accuracy against `NIR`, and `Kappa`) are stored in
#' the `"overall"` attribute. The confusion matrix is stored in the
#' `"confusion_matrix"` attribute.
#'
#' @return A data frame of class `performance_classification` with the columns
#' `Class`, `Sensitivity`, `Specificity`, `PPV`, `NPV`, `Prevalence`,
#' `Detection_Rate`, `Detection_Prevalence`, `Balanced_Accuracy`, and `F1`.
#'
#' @references
#' Kuhn, M. (2008). Building predictive models in R using the caret package.
#' Journal of Statistical Software, 28(5), 1-26. \doi{10.18637/jss.v028.i05}
#'
#' @examples
#' predicted <- c("a", "a", "b", "b", "b", "a", "b", "a")
#' observed <- c("a", "b", "b", "b", "a", "a", "b", "a")
#' performance_classification(predicted, observed, positive = "b")
#'
#' # more than two classes
#' set.seed(123)
#' cl <- kmeans(iris[1:4], 3)$cluster
#' performance_classification(cl, as.numeric(iris$Species))
#'
#' # binary model
#' m <- glm(vs ~ wt + mpg, data = mtcars, family = binomial())
#' performance_classification(m)
#' @export
performance_classification <- function(x, ...) {
  UseMethod("performance_classification")
}


#' @rdname performance_classification
#' @export
performance_classification.default <- function(
  x,
  observed = NULL,
  positive = NULL,
  threshold = 0.5,
  ci = 0.95,
  ...
) {
  if (insight::is_model(x)) {
    return(.performance_classification_model(x, positive, threshold, ci))
  }
  if (is.null(observed)) {
    insight::format_error("Argument `observed` is required if `x` is not a model.")
  }
  .performance_classification(x, observed, positive, ci)
}


# helpers --------------------------------------

.performance_classification_model <- function(model, positive, threshold, ci) {
  if (!insight::model_info(model, verbose = FALSE)$is_binomial) {
    insight::format_error("`x` must be a model with a binary outcome.")
  }
  # the model frame has the response as modeled (e.g., `cbind()`) and the
  # weights as given by the user
  mf <- .safe(stats::model.frame(model))
  observed <- if (!is.null(mf)) .safe(stats::model.response(mf))
  if (is.null(observed)) {
    observed <- insight::get_response(model, verbose = FALSE)
  }
  if (is.data.frame(observed)) {
    insight::format_error("`x` must be a model with a binary outcome.")
  }
  prob <- stats::predict(model, type = "response")
  # `na.action = na.exclude` pads predictions, but not the response
  omitted <- attr(mf, "na.action")
  if (inherits(omitted, "exclude")) {
    prob <- prob[-omitted]
  }
  w <- if (!is.null(mf)) stats::model.weights(mf)
  if (is.null(w)) {
    w <- rep(1, length(prob))
  }
  if (is.matrix(observed)) {
    lev <- c("0", "1")
    successes <- observed[, 1] * w
    failures <- observed[, 2] * w
  } else if (is.factor(observed) || is.character(observed)) {
    lev <- levels(factor(observed))
    successes <- (observed == lev[2]) * w
    failures <- (observed == lev[1]) * w
  } else {
    lev <- c("0", "1")
    successes <- as.numeric(observed) * w
    failures <- (1 - as.numeric(observed)) * w
  }
  if (length(lev) != 2) {
    insight::format_error("`x` must be a model with a binary outcome.")
  }
  counts <- c(failures, successes)
  if (any(abs(counts - round(counts)) > 1e-6)) {
    insight::format_error(
      "The numbers of successes and failures (response times weights) must be whole numbers.",
      "For other weights, pass the predicted and the observed classes to `performance_classification()`."
    )
  }
  counts <- round(counts)
  # the second level is the modeled event
  predicted <- ifelse(prob > threshold, lev[2], lev[1])
  if (is.null(positive)) {
    positive <- lev[2]
  }
  # one case per success and failure
  .performance_classification(
    rep(rep(predicted, 2), counts),
    rep(rep(lev, each = length(predicted)), counts),
    positive,
    ci,
    lev
  )
}


.performance_classification <- function(predicted, observed, positive, ci, lev = NULL) {
  if (length(predicted) != length(observed)) {
    insight::format_error("`x` and `observed` must have the same length.")
  }
  ok <- !is.na(predicted) & !is.na(observed)
  predicted <- predicted[ok]
  observed <- observed[ok]
  if (length(observed) == 0) {
    insight::format_error("No complete observations.")
  }
  if (is.null(lev)) {
    lev <- .classification_levels(predicted, observed)
  }
  predicted <- as.character(predicted)
  observed <- as.character(observed)
  tab <- table(
    Prediction = factor(predicted, levels = lev),
    Reference = factor(observed, levels = lev)
  )
  n <- sum(tab)
  n_correct <- sum(diag(tab))
  row_tot <- rowSums(tab)
  col_tot <- colSums(tab)

  # overall indices
  acc <- n_correct / n
  expected <- sum(row_tot * col_tot) / n^2
  nir <- max(col_tot) / n
  ci_acc <- stats::binom.test(n_correct, n, conf.level = ci)$conf.int
  overall <- data.frame(
    Accuracy = acc,
    Accuracy_CI_low = ci_acc[1],
    Accuracy_CI_high = ci_acc[2],
    NIR = nir,
    p_Accuracy_NIR = stats::binom.test(n_correct, n, p = nir, alternative = "greater")$p.value,
    Kappa = if (expected == 1) NA_real_ else (acc - expected) / (1 - expected),
    stringsAsFactors = FALSE
  )

  # per-class indices (one versus rest)
  classes <- lev
  if (length(lev) == 2) {
    if (is.null(positive)) {
      positive <- lev[2]
    }
    positive <- as.character(positive)
    if (!positive %in% lev) {
      insight::format_error(
        paste0("`positive` must be one of: ", toString(paste0("\"", lev, "\"")), ".")
      )
    }
    classes <- positive
  }
  safe_div <- function(a, b) if (is.na(b) || b == 0) NA_real_ else a / b
  out <- do.call(
    rbind,
    lapply(classes, function(cl) {
      tp <- tab[cl, cl]
      fp <- row_tot[[cl]] - tp
      fn <- col_tot[[cl]] - tp
      tn <- n - tp - fp - fn
      sens <- safe_div(tp, tp + fn)
      spec <- safe_div(tn, tn + fp)
      ppv <- safe_div(tp, tp + fp)
      data.frame(
        Class = cl,
        Sensitivity = sens,
        Specificity = spec,
        PPV = ppv,
        NPV = safe_div(tn, tn + fn),
        Prevalence = (tp + fn) / n,
        Detection_Rate = tp / n,
        Detection_Prevalence = (tp + fp) / n,
        Balanced_Accuracy = (sens + spec) / 2,
        F1 = safe_div(2 * ppv * sens, ppv + sens),
        stringsAsFactors = FALSE
      )
    })
  )
  rownames(out) <- NULL
  attr(out, "overall") <- overall
  attr(out, "confusion_matrix") <- tab
  attr(out, "ci") <- ci
  class(out) <- c("performance_classification", "data.frame")
  out
}


# levels of a factor `observed` keep their order, other values are sorted
# (numbers as numbers)
.classification_levels <- function(predicted, observed) {
  declared <- if (is.factor(observed)) levels(observed)
  values <- if (is.numeric(observed) && is.numeric(predicted)) {
    as.character(sort(unique(c(observed, predicted))))
  } else {
    sort(unique(c(as.character(observed), as.character(predicted))))
  }
  lev <- c(declared, setdiff(values, declared))
  # unused factor levels are only kept for binary outcomes
  if (length(lev) > 2) {
    lev <- lev[lev %in% values]
  }
  lev
}


#' @export
print.performance_classification <- function(x, digits = 3, ...) {
  overall <- attr(x, "overall")
  insight::print_color("# Classification indices\n\n", "blue")
  cat("Confusion matrix (rows: predicted, columns: observed)\n\n")
  print(attr(x, "confusion_matrix"))
  cat("\n")
  cat(sprintf(
    "Accuracy: %s (%s%% CI [%s, %s]), NIR: %s, p (Accuracy > NIR): %s, Kappa: %s\n\n",
    insight::format_value(overall$Accuracy, digits = digits),
    format(100 * attr(x, "ci")),
    insight::format_value(overall$Accuracy_CI_low, digits = digits),
    insight::format_value(overall$Accuracy_CI_high, digits = digits),
    insight::format_value(overall$NIR, digits = digits),
    insight::format_p(overall$p_Accuracy_NIR, stars = FALSE, name = NULL),
    insight::format_value(overall$Kappa, digits = digits)
  ))
  cat(insight::export_table(insight::format_table(as.data.frame(x), digits = digits)))
  invisible(x)
}
