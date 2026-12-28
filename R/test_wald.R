#' @rdname test_performance
#' @export
test_wald <- function(..., f2 = FALSE, ci = 0.95, verbose = TRUE) {
  UseMethod("test_wald")
}


#' @export
test_wald.default <- function(..., f2 = FALSE, ci = 0.95, verbose = TRUE) {
  # Attribute class to list and get names from the global environment
  my_objects <- insight::ellipsis_info(..., only_models = TRUE)

  # validation checks (will throw error if non-valid objects)
  my_objects <- .test_performance_checks(my_objects, verbose = verbose)

  # ensure proper object names
  my_objects <- .check_objectnames(
    my_objects,
    sapply(match.call(expand.dots = FALSE)[["..."]], as.character)
  )

  # If a suitable class is found, run the more specific method on it
  if (
    inherits(
      my_objects,
      c("ListNestedRegressions", "ListNonNestedRegressions", "ListLavaan")
    )
  ) {
    test_wald(my_objects, f2 = f2, ci = ci, verbose = verbose)
  } else {
    insight::format_error("The models cannot be compared for some reason :/")
  }
}


#' @export
test_wald.ListNestedRegressions <- function(
  objects,
  f2 = FALSE,
  ci = 0.95,
  verbose = TRUE,
  ...
) {
  # for binomial models, only chisq-test (except quasi-binomial)
  is_quasibinomial <- any(vapply(
    objects,
    function(x) identical(insight::model_info(x)$family, "quasibinomial"),
    logical(1)
  ))
  if (all(attributes(objects)$is_binomial) && !is_quasibinomial) {
    if (verbose) {
      insight::format_alert(
        "Using Wald's F-Test is inappropriate for models with `binomial` family.",
        "Running Likelihood Ratio Test (LRT) now."
      )
    }
    return(test_likelihoodratio(objects))
  }

  out <- .test_wald(objects, test = "F")

  if (isTRUE(f2)) {
    out <- .add_cohens_f2(out, ci = ci)
  }

  attr(out, "is_nested") <- TRUE
  class(out) <- c("test_performance", class(out))
  out
}


#' @export
test_wald.ListNonNestedRegressions <- function(objects, verbose = TRUE, ...) {
  insight::format_error(
    "Wald tests cannot be run on non-nested models. Try `test_vuong()`."
  )
}


#' @export
test_wald.ListLavaan <- function(objects, verbose = TRUE, ...) {
  insight::format_error(
    "Wald tests are not available for lavaan models. Try `test_likelihoodratio()`."
  )
}

# Helpers --------------------------

.test_wald <- function(objects, test = "F") {
  # Compute stuff
  dfs <- sapply(objects, insight::get_df, type = "residual")

  # sort by df
  if (is.unsorted(dfs) && is.unsorted(rev(dfs))) {
    objects <- objects[order(dfs)]
    dfs <- sort(dfs, na.last = TRUE)
  }

  dfs_diff <- c(NA, diff(sapply(objects, insight::get_df, type = "model")))
  dev <- as.numeric(lapply(objects, insight::get_deviance))
  dev_diff <- c(NA, -diff(dev))

  out <- data.frame(
    df = dfs,
    df_diff = round(dfs_diff),
    stringsAsFactors = FALSE
  )

  # Find reference-model related stuff
  refmodel <- order(dfs)[1]
  ref_obj <- objects[[refmodel]]
  my_scale <- if (inherits(ref_obj, "glm")) {
    summary(ref_obj)$dispersion
  }
  if (is.null(my_scale)) {
    my_scale <- dev[refmodel] / dfs[refmodel]
  }

  # test = "F"
  if (test == "F") {
    f_value <- (dev_diff / dfs_diff) / my_scale
    f_value[!is.na(f_value) & f_value < 0] <- NA # rather than p = 0
    out[["F"]] <- f_value
    p <- stats::pf(f_value, abs(dfs_diff), dfs[refmodel], lower.tail = FALSE)

    # test = "LRT"
  } else {
    chi2 <- dev_diff / my_scale * sign(dfs_diff)
    chi2[!is.na(chi2) & chi2 < 0] <- NA # rather than p = 0
    out$Chi2 <- chi2
    p <- stats::pchisq(chi2, abs(dfs_diff), lower.tail = FALSE)
  }
  out$p <- p

  row.names(out) <- NULL
  out <- cbind(.test_performance_init(objects), out)
  out
}

# Partial Cohen's f2 for each model against its predecessor, derived from the
# F-statistic with the residual df of the reference (largest) model.
.add_cohens_f2 <- function(out, ci = 0.95) {
  insight::check_if_installed("effectsize")
  out$Cohens_f2 <- out$CI_low_f2 <- out$CI_high_f2 <- NA_real_
  valid <- !is.na(out[["F"]]) & !is.na(out$df_diff)
  if (any(valid)) {
    f2 <- effectsize::F_to_f2(
      out[["F"]][valid],
      df = abs(out$df_diff[valid]),
      df_error = min(out$df),
      ci = ci,
      alternative = "two.sided"
    )
    out$Cohens_f2[valid] <- f2$Cohens_f2_partial
    out$CI_low_f2[valid] <- f2$CI_low
    out$CI_high_f2[valid] <- f2$CI_high
  }
  out
}
