#' @title Check for multicollinearity of model terms
#' @name check_collinearity
#'
#' @description
#' `check_collinearity()` checks regression models for multicollinearity by
#' calculating the (generalized) variance inflation factor (VIF, Fox & Monette
#' 1992). `multicollinearity()` is an alias for `check_collinearity()`.
#' `check_concurvity()` is a wrapper around `mgcv::concurvity()`, and can be
#' considered as a collinearity check for smooth terms in GAMs. Confidence
#' intervals for VIF and tolerance invert the noncentral F distribution of the
#' auxiliary regression of each term on the other terms (Kelley 2007).
#'
#' @param x A model object (that should at least respond to `vcov()`, and if
#' possible, also to `model.matrix()` - however, it also should work without
#' `model.matrix()`).
#' @param component For models with zero-inflation component, multicollinearity
#' can be checked for the conditional model (count component, `component =
#' "conditional"` or `component = "count"`), zero-inflation component
#' (`component = "zero_inflated"` or `component = "zi"`) or both components
#' (`component = "all"`). Following model-classes are currently supported:
#' `hurdle`, `zeroinfl`, `zerocount`, `MixMod` and `glmmTMB`.
#' @param ci Confidence Interval (CI) level for VIF and tolerance values.
#' @param vcov Only for models of class `glmgee` (package *glmtoolbox*). The
#'   type of variance-covariance matrix used to compute the VIFs. Can be
#'   `"robust"` (default), `"df-adjusted"`, `"model"`, `"bias-corrected"` or
#'   `"jackknife"`, see [`insight::get_varcov()`]. The VIFs of a `glm` match
#'   the model-based matrix (`"model"`). The robust (sandwich) matrix also
#'   depends on the residual variation and the working correlation, so the VIFs
#'   can differ from the VIFs of an equivalent `glm`.
#' @param verbose Toggle off warnings or messages.
#' @param ... Currently not used.
#'
#' @return A data frame with information about name of the model term, the
#' (generalized) variance inflation factor and associated confidence intervals,
#' the adjusted VIF, which is the factor by which the standard error is
#' increased due to possible correlation with other terms (inflation due to
#' collinearity), and tolerance values (including confidence intervals), where
#' `tolerance = 1/vif`.
#'
#' @seealso [`see::plot.see_check_collinearity()`] for options to customize the plot.
#'
#' @details
#' `check_collinearity()` calculates the generalized variance inflation factor
#' (Fox & Monette 1992), which also returns valid results for categorical
#' variables. The *adjusted* VIF is calculated as `VIF^(1/(2*<n>))` (Fox &
#' Monette 1992), where `<n>` is the number of coefficients of the term. It is
#' the square root of the VIF for terms with one coefficient.
#'
#' For multinomial models from `nnet::multinom()`, `mclogit::mblogit()`,
#' `brglm2::brmultinom()` and `brglm2::bracl()`, and for `VGAM::vglm()` models
#' with the multinomial, cumulative, sratio, cratio, or acat family, each term
#' can have its own set of slopes for each outcome level except one.
#' These models get one VIF per term, computed from the slopes of that term
#' across all outcome levels, so the VIF does not depend on the reference
#' level. Parallel models, such as `bracl(parallel = TRUE)`, and `vglm()`
#' models with the poissonff family have one slope per model matrix column. The adjusted VIF is then `VIF^(1/(2*<n>))`, where
#' `<n>` is the number of slopes of the term across all outcome levels.
#'
#' The confidence interval of a VIF is an interval for the population R2 of the
#' auxiliary regression of that term on the other terms. The R2 limits map to
#' the VIF by `1 / (1 - R2)`. The interval inverts the noncentral F
#' distribution of the F statistic of that regression, as `MBESS::ci.R2()` does
#' for fixed predictors (Kelley 2007). The interval assumes a linear model with
#' fixed predictors. For other models, and for terms with more than one
#' coefficient, it is an approximation. Its degrees of freedom depend on the
#' number of coefficients of the other terms, so two terms with the same VIF can
#' get different intervals. For a VIF very close to 1, both limits can be 1.
#'
#' If the correlation matrix of the coefficients is singular because of
#' collinearity between model terms, for example for exactly collinear
#' predictors in a model that keeps all coefficients, such as
#' `nnet::multinom()`, `check_collinearity()` gives a warning and returns
#' `NULL`.
#'
#' @section Multicollinearity:
#' Multicollinearity should not be confused with a raw strong correlation
#' between predictors. What matters is the association between one or more
#' predictor variables, *conditional on the other variables in the
#' model*. In a nutshell, multicollinearity means that once you know the
#' effect of one predictor, the value of knowing the other predictor is rather
#' low. Thus, one of the predictors doesn't help much in terms of better
#' understanding the model or predicting the outcome. As a consequence, if
#' multicollinearity is a problem, the model seems to suggest that the
#' predictors in question don't seems to be reliably associated with the
#' outcome (low estimates, high standard errors), although these predictors
#' actually are strongly associated with the outcome, i.e. indeed might have
#' strong effect (_McElreath 2020, chapter 6.1_).
#'
#' Multicollinearity might arise when a third, unobserved variable has a causal
#' effect on each of the two predictors that are associated with the outcome.
#' In such cases, the actual relationship that matters would be the association
#' between the unobserved variable and the outcome.
#'
#' Remember: "Pairwise correlations are not the problem. It is the conditional
#' associations - not correlations - that matter." (_McElreath 2020, p. 169_)
#'
#' @section Interpretation of the Variance Inflation Factor:
#' The variance inflation factor is a measure to analyze the magnitude of
#' multicollinearity of model terms. A VIF less than 5 indicates a low
#' correlation of that predictor with other predictors. A value between 5 and
#' 10 indicates a moderate correlation, while VIF values larger than 10 are a
#' sign for high, not tolerable correlation of model predictors (_James et al.
#' 2013_). The *adjusted VIF* column in the output indicates how much larger
#' the standard error is due to the association with other predictors
#' conditional on the remaining variables in the model. Note that these
#' thresholds, although commonly used, are also criticized for being too high.
#' _Zuur et al. (2010)_ suggest using lower values, e.g. a VIF of 3 or larger
#' may already no longer be considered as "low".
#'
#' Severity groups and plots use `GVIF^(1/df)`, the square of the adjusted
#' VIF, where `df` is the number of coefficients of the term. This equals
#' ordinary VIF for one-coefficient terms. The 5 and 10 cutoffs are heuristics
#' on this dimension-adjusted scale. The table retains the raw GVIF and its
#' confidence interval.
#'
#' @section Multicollinearity and Interaction Terms:
#' If interaction terms are included in a model, high VIF values are expected.
#' This portion of multicollinearity among the component terms of an
#' interaction is also called "inessential ill-conditioning", which leads to
#' inflated VIF values that are typically seen for models with interaction
#' terms _(Francoeur 2013)_. Centering interaction terms can resolve this
#' issue _(Kim and Jung 2024)_.
#'
#' @section Multicollinearity and Polynomial Terms:
#' Polynomial transformations are considered a single term and thus VIFs are
#' not calculated between them.
#'
#' @section Concurvity for Smooth Terms in Generalized Additive Models:
#' `check_concurvity()` is a wrapper around `mgcv::concurvity()`, and can be
#' considered as a collinearity check for smooth terms in GAMs."Concurvity
#' occurs when some smooth term in a model could be approximated by one or more
#' of the other smooth terms in the model." (see `?mgcv::concurvity`).
#' `check_concurvity()` returns a column named _VIF_, which is the "worst"
#' measure. While `mgcv::concurvity()` range between 0 and 1, the _VIF_ value
#' is `1 / (1 - worst)`, to make interpretation comparable to classical VIF
#' values, i.e. `1` indicates no problems, while higher values indicate
#' increasing lack of identifiability. The _VIF proportion_ column equals the
#' "estimate" column from `mgcv::concurvity()`, ranging from 0 (no problem) to
#' 1 (total lack of identifiability).
#'
#' @references
#'
#' - Fox, J., & Monette, G. (1992). Generalized Collinearity Diagnostics.
#'   Journal of the American Statistical Association, 87(417), 178–183.
#'
#' - Francoeur, R. B. (2013). Could Sequential Residual Centering Resolve
#'   Low Sensitivity in Moderated Regression? Simulations and Cancer Symptom
#'   Clusters. Open Journal of Statistics, 03(06), 24-44.
#'
#' - James, G., Witten, D., Hastie, T., and Tibshirani, R. (eds.). (2013). An
#'   introduction to statistical learning: with applications in R. New York:
#'   Springer.
#'
#' - Kelley, K. (2007). Confidence Intervals for Standardized Effect Sizes:
#'   Theory, Application, and Implementation. Journal of Statistical Software,
#'   20(8), 1–24. \doi{10.18637/jss.v020.i08}
#'
#' - Kim, Y., & Jung, G. (2024). Understanding linear interaction analysis with
#'   causal graphs. British Journal of Mathematical and Statistical Psychology,
#'   00, 1–14.
#'
#' - McElreath, R. (2020). Statistical rethinking: A Bayesian course with
#'   examples in R and Stan. 2nd edition. Chapman and Hall/CRC.
#'
#' - Vanhove, J. (2021) Collinearity Isn’t a Disease That Needs Curing.
#'   Meta-Psychology, 5. \doi{10.15626/MP.2021.2548}
#'
#' - Zuur AF, Ieno EN, Elphick CS. A protocol for data exploration to avoid
#'   common statistical problems: Data exploration. Methods in Ecology and
#'   Evolution (2010) 1:3–14.
#'
#' @family functions to check model assumptions and and assess model quality
#'
#' @note There is also a [`plot()`-method](https://easystats.github.io/see/articles/performance.html)
#' implemented in the \href{https://easystats.github.io/see/}{\pkg{see}-package}.
#'
#' @examples
#' m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
#' check_collinearity(m)
#'
#' @examplesIf insight::check_if_installed("see", minimum_version = "0.9.1", quietly = TRUE)
#' # plot results
#' x <- check_collinearity(m)
#' plot(x)
#' @export
check_collinearity <- function(x, ...) {
  UseMethod("check_collinearity")
}


#' @rdname check_collinearity
#' @export
multicollinearity <- check_collinearity


# default ------------------------------

#' @rdname check_collinearity
#' @export
check_collinearity.default <- function(x, ci = 0.95, verbose = TRUE, ...) {
  .is_model_valid(x)
  .check_collinearity(x, component = "conditional", ci = ci, verbose = verbose)
}


# methods -------------------------------------------

#' @rdname check_collinearity
#' @export
check_collinearity.glmgee <- function(
  x,
  ci = 0.95,
  vcov = "robust",
  verbose = TRUE,
  ...
) {
  .is_model_valid(x)
  vcov <- insight::validate_argument(
    vcov,
    c("robust", "df-adjusted", "model", "bias-corrected", "jackknife")
  )
  .check_collinearity(
    x,
    component = "conditional",
    ci = ci,
    vcov = vcov,
    verbose = verbose
  )
}

#' @export
print.check_collinearity <- function(x, ...) {
  insight::print_color("# Check for Multicollinearity\n", "blue")

  if ("Component" %in% colnames(x)) {
    comp <- split(x, x$Component)
    for (i in seq_along(comp)) {
      cat(paste0("\n* ", comp[[i]]$Component[1], " component:\n"))
      .print_collinearity(datawizard::data_remove(comp[[i]], "Component"))
    }
  } else {
    .print_collinearity(x)
  }

  invisible(x)
}


#' @export
plot.check_collinearity <- function(x, ...) {
  insight::check_if_installed("see", "to plot collinearity-check")
  NextMethod()
}


.print_collinearity <- function(x) {
  vifs <- x$SE_factor^2
  low_vif <- which(vifs < 5)
  mid_vif <- which(vifs >= 5 & vifs < 10)
  high_vif <- which(vifs >= 10)

  all_vifs <- insight::compact_list(list(low_vif, mid_vif, high_vif))

  # if we have no CIs, remove those columns
  x <- datawizard::remove_empty_columns(x)

  # format table for each "ViF" group - this ensures that CIs are properly formatted
  x <- insight::format_table(x)
  x <- datawizard::data_rename(
    x,
    select = "SE_factor",
    replacement = "adj. VIF",
    verbose = FALSE
  )

  if (length(low_vif)) {
    cat("\n")
    insight::print_color("Low Correlation\n\n", "green")
    print.data.frame(x[low_vif, ], row.names = FALSE)
  }

  if (length(mid_vif)) {
    cat("\n")
    insight::print_color("Moderate Correlation\n\n", "yellow")
    print.data.frame(x[mid_vif, ], row.names = FALSE)
  }

  if (length(high_vif)) {
    cat("\n")
    insight::print_color("High Correlation\n\n", "red")
    print.data.frame(x[high_vif, ], row.names = FALSE)
  }
}


# other classes ----------------------------------

#' @export
check_collinearity.afex_aov <- function(x, verbose = TRUE, ...) {
  if (length(attr(x, "within")) == 0L) {
    return(check_collinearity(x$lm, verbose = verbose, ...))
  }

  f <- insight::find_formula(x)[[1]]
  f <- Reduce(paste, deparse(f))
  f <- sub("\\+\\s*Error\\(.*\\)$", "", f)
  f <- stats::as.formula(f)

  d <- insight::get_data(x, verbose = FALSE)
  is_num <- vapply(d, is.numeric, logical(1))
  d[is_num] <- sapply(d[is_num], datawizard::center, simplify = TRUE)
  is_fac <- !is_num
  contrs <- lapply(is_fac, function(...) stats::contr.sum)[is_fac]

  if (verbose) {
    insight::format_alert(
      "All predictors have been centered (factors with `contr.sum()`, numerics with `scale()`)."
    )
  }

  check_collinearity(suppressWarnings(stats::lm(
    formula = f,
    data = d,
    contrasts = contrs
  )))
}

#' @export
check_collinearity.BFBayesFactor <- function(x, verbose = TRUE, ...) {
  if (!insight::is_model(x)) {
    insight::format_error("Collinearity only applicable to regression models.")
  }

  f <- insight::find_formula(x)[[1]]
  d <- insight::get_data(x, verbose = FALSE)
  check_collinearity(stats::lm(f, d))
}

# mfx models -------------------------------

#' @export
check_collinearity.logitor <- function(x, ci = 0.95, verbose = TRUE, ...) {
  .check_collinearity(x$fit, component = "conditional", ci = ci, verbose = verbose)
}

#' @export
check_collinearity.logitmfx <- check_collinearity.logitor

#' @export
check_collinearity.probitmfx <- check_collinearity.logitor

#' @export
check_collinearity.poissonirr <- check_collinearity.logitor

#' @export
check_collinearity.poissonmfx <- check_collinearity.logitor

#' @export
check_collinearity.negbinirr <- check_collinearity.logitor

#' @export
check_collinearity.negbinmfx <- check_collinearity.logitor

#' @export
check_collinearity.betaor <- check_collinearity.logitor

#' @export
check_collinearity.betamfx <- check_collinearity.logitor


# zi-models -------------------------------------

#' @rdname check_collinearity
#' @export
check_collinearity.glmmTMB <- function(
  x,
  component = "all",
  ci = 0.95,
  verbose = TRUE,
  ...
) {
  component <- insight::validate_argument(
    component,
    c("all", "conditional", "count", "zi", "zero_inflated")
  )
  .check_collinearity_zi_model(x, component, ci = ci, verbose = verbose)
}


#' @export
check_collinearity.MixMod <- function(
  x,
  component = "all",
  ci = 0.95,
  verbose = TRUE,
  ...
) {
  component <- insight::validate_argument(
    component,
    c("all", "conditional", "count", "zi", "zero_inflated")
  )
  .check_collinearity_zi_model(x, component, ci = ci, verbose = verbose)
}


#' @export
check_collinearity.hurdle <- function(
  x,
  component = "all",
  ci = 0.95,
  verbose = TRUE,
  ...
) {
  component <- insight::validate_argument(
    component,
    c("all", "conditional", "count", "zi", "zero_inflated")
  )
  .check_collinearity_zi_model(x, component, ci = ci, verbose = verbose)
}


#' @export
check_collinearity.zeroinfl <- function(
  x,
  component = "all",
  ci = 0.95,
  verbose = TRUE,
  ...
) {
  component <- insight::validate_argument(
    component,
    c("all", "conditional", "count", "zi", "zero_inflated")
  )
  .check_collinearity_zi_model(x, component, ci = ci, verbose = verbose)
}


#' @export
check_collinearity.zerocount <- function(
  x,
  component = "all",
  ci = 0.95,
  verbose = TRUE,
  ...
) {
  component <- insight::validate_argument(
    component,
    c("all", "conditional", "count", "zi", "zero_inflated")
  )
  .check_collinearity_zi_model(x, component, ci = ci, verbose = verbose)
}


# utilities ---------------------------------

.check_collinearity_zi_model <- function(x, component, ci = 0.95, verbose = TRUE) {
  if (component == "count") {
    component <- "conditional"
  }
  if (component == "zi") {
    component <- "zero_inflated"
  }

  mi <- insight::model_info(x, verbose = FALSE)
  if (!mi$is_zero_inflated) {
    component <- "conditional"
  }

  if (component == "all") {
    cond <- .check_collinearity(x, "conditional", ci = ci, verbose = verbose)
    zi <- .check_collinearity(x, "zero_inflated", ci = ci, verbose = FALSE)
    # the zero-inflation part is checked without messages, so say why it has
    # no VIFs
    if (is.null(zi) && isTRUE(verbose)) {
      .alert_no_zi_vif(x)
    }
    if (is.null(cond) && is.null(zi)) {
      return(NULL)
    }
    if (is.null(cond)) {
      zi$Component <- "zero inflated"
      return(zi)
    }
    if (is.null(zi)) {
      cond$Component <- "conditional"
      return(cond)
    }

    # retrieve data for plotting
    dat_cond <- attr(cond, "data")
    dat_zi <- attr(zi, "data")
    ci_cond <- attr(cond, "CI")
    ci_zi <- attr(zi, "CI")

    # add component
    cond$Component <- "conditional"
    zi$Component <- "zero inflated"
    dat_cond$Component <- "conditional"
    dat_zi$Component <- "zero inflated"
    ci_cond$Component <- "conditional"
    ci_zi$Component <- "zero inflated"

    # create final data
    dat <- rbind(cond, zi)
    attr(dat, "data") <- rbind(dat_cond, dat_zi)
    attr(dat, "CI") <- rbind(ci_cond, ci_zi)
    dat
  } else {
    .check_collinearity(x, component, ci = ci, verbose = verbose)
  }
}


.alert_no_zi_vif <- function(x) {
  f <- insight::find_formula(x, verbose = FALSE)
  zi_formula <- f$zero_inflated
  if (is.null(zi_formula)) {
    if (inherits(x, c("hurdle", "zeroinfl", "zerocount"))) {
      # hurdle and zeroinfl models without a zero-inflation formula use the
      # conditional formula for both parts
      zi_formula <- f$conditional
    } else {
      # glmmTMB models with `ziformula = ~0` have no zero-inflation part, but
      # `find_formula()` also drops an intercept-only `ziformula = ~1`
      zi_mm <- .safe(stats::model.matrix(x, component = "zi"))
      if (is.null(zi_mm) || ncol(zi_mm) == 0) {
        return(invisible(NULL))
      }
    }
  }
  zi_terms <- character(0)
  if (!is.null(zi_formula)) {
    zi_terms <- .safe(labels(stats::terms(zi_formula)))
  }
  if (length(zi_terms) < 2) {
    insight::format_alert(
      "Not enough model terms in the zero-inflation part of the model to check for multicollinearity."
    )
  } else {
    insight::format_alert(
      "Could not compute VIFs for the zero-inflation part of the model.",
      "Use `component = \"zero_inflated\"` to see why."
    )
  }
}


# the zero-inflation part has an intercept if its own formula has one, which
# `insight::has_intercept()` does not check
.component_has_intercept <- function(x, component) {
  if (identical(component, "zero_inflated")) {
    f <- insight::find_formula(x, verbose = FALSE)
    zi_formula <- f$zero_inflated
    if (is.null(zi_formula) && inherits(x, c("hurdle", "zeroinfl", "zerocount"))) {
      zi_formula <- f$conditional
    }
    if (!is.null(zi_formula)) {
      return(attr(stats::terms(zi_formula), "intercept") == 1)
    }
    # glmmTMB models with `ziformula = ~1`, whose zero-inflation formula
    # `find_formula()` drops, have only an intercept in that part
    if (inherits(x, "glmmTMB")) {
      zi_mm <- .safe(stats::model.matrix(x, component = "zi"))
      if (!is.null(zi_mm)) {
        return("(Intercept)" %in% colnames(zi_mm))
      }
    }
  }
  insight::has_intercept(x)
}


.check_collinearity <- function(x, component, ci = 0.95, vcov = NULL, verbose = TRUE) {
  if (is.null(vcov)) {
    v <- .safe(insight::get_varcov(x, component = component, verbose = FALSE))
  } else {
    v <- .safe(insight::get_varcov(
      x,
      component = component,
      verbose = FALSE,
      vcov = vcov
    ))
  }

  # fix class for fixest, which returns a "fixest_vcov" here
  if (inherits(v, "fixest_vcov")) {
    v <- array(v, dim = dim(v), dimnames = dimnames(v))
  }

  # sanity check
  if (is.null(v)) {
    if (isTRUE(verbose)) {
      insight::format_alert(
        paste(
          sprintf(
            "Could not extract the variance-covariance matrix for the %s component of the model.",
            component
          ),
          "Please try to run `vcov(model)`, which may help identifying the problem."
        )
      )
    }
    return(NULL)
  }

  # mgcv, survreg and coxph models match coefficients to terms by name, below
  if (.has_term_assignment_by_name(x)) {
    term_assign <- NULL
  } else {
    term_assign <- .term_assignments(x, component, verbose = verbose)
  }

  # only used for models with a term assignment by name
  term_names <- NULL
  aliased_cols <- NULL

  # any assignment found? multinomial models and models with a term assignment
  # by name build their own assignment below
  if (
    !.is_multinom_model(x) &&
      !.has_term_assignment_by_name(x) &&
      (is.null(term_assign) || all(is.na(term_assign)))
  ) {
    if (verbose) {
      insight::format_alert(
        sprintf(
          "Could not extract model terms for the %s component of the model.",
          component
        )
      )
    }
    return(NULL)
  }

  # ordinal models have one threshold for each outcome level except one, in
  # place of one intercept. polr, svyolr and stan_polr put the thresholds after
  # the slopes, clm2 puts them first, so keep the slopes by name
  if (.is_threshold_model(x)) {
    slopes <- .threshold_slopes(x, component)
    if (inherits(x, "clm") && is.logical(x$aliased$alpha)) {
      # clm puts the thresholds first, including those of nominal effects,
      # then the location slopes without aliased ones, then the scale effects.
      # A scale effect can have the same name as a location slope, so keep
      # the slopes by position
      n_alpha <- sum(!x$aliased$alpha)
      keep_idx <- seq_len(ncol(v)) %in% (n_alpha + seq_along(slopes$names))
      # no message when there are too few terms for VIFs
      if (isTRUE(verbose) && length(unique(stats::na.omit(slopes$assign))) > 1) {
        .alert_clm_effects(x)
      }
    } else {
      keep_idx <- colnames(v) %in% slopes$names
    }
    term_assign <- slopes$assign[match(colnames(v)[keep_idx], slopes$names)]
    if (!length(term_assign) || anyNA(term_assign)) {
      if (verbose) {
        insight::format_alert(
          sprintf(
            "Could not extract model terms for the %s component of the model.",
            component
          )
        )
      }
      return(NULL)
    }
    if (length(slopes$aliased) && isTRUE(verbose)) {
      .warn_rank_deficient(slopes$aliased)
    }
  } else if (.is_multinom_model(x)) {
    # multinomial models have one intercept and one set of slopes for each
    # outcome level except one, so drop all intercepts and
    # match coefficients to terms by name. All slopes of a term, across the
    # outcome levels, are one block of the generalized VIF.
    # brglm2 models store their model matrix, which also works for
    # transformed terms like `log(x)` or `poly(x, 2)`
    if (inherits(x, "brmultinom") && is.matrix(x$x)) {
      mm <- x$x
    } else {
      mm <- .safe(insight::get_modelmatrix(x))
    }
    # the column names of the variance-covariance matrix from insight have no
    # backticks, but coefficient and model matrix names can keep them
    mm_names <- gsub("`", "", colnames(mm), fixed = TRUE)
    coef_names <- .multinom_coef_names(
      x,
      gsub("`", "", colnames(v), fixed = TRUE),
      mm_names
    )
    keep_idx <- !is.na(coef_names) & coef_names != "(Intercept)"
    term_assign <- attr(mm, "assign")[match(coef_names[keep_idx], mm_names)]
    # a coefficient without a term would give VIFs for the wrong terms
    if (!length(term_assign) || anyNA(term_assign) || anyNA(coef_names)) {
      if (verbose) {
        insight::format_alert(
          sprintf(
            "Could not extract model terms for the %s component of the model.",
            component
          )
        )
      }
      return(NULL)
    }
    if (all(keep_idx) && isTRUE(verbose)) {
      insight::format_alert("Model without intercept. VIFs may not be sensible.")
    }
  } else if (.is_vglm_categorical(x)) {
    # VGAM models can have more than one intercept and more than one slope per
    # model matrix column. The "assign" attribute of the model matrix is a list
    # that maps each term to its columns of the variance-covariance matrix.
    assign_list <- attr(.safe(insight::get_modelmatrix(x)), "assign")
    coef_terms <- rep(NA_character_, ncol(v))
    if (is.list(assign_list)) {
      coef_terms[unlist(assign_list)] <- rep(names(assign_list), lengths(assign_list))
    }
    keep_idx <- !is.na(coef_terms) & coef_terms != "(Intercept)"
    vglm_terms <- labels(stats::terms(insight::find_formula(x, verbose = FALSE)[[
      component
    ]]))
    term_assign <- match(coef_terms[keep_idx], vglm_terms)
    # a coefficient without a term would give VIFs for the wrong terms
    if (!length(term_assign) || anyNA(term_assign) || anyNA(coef_terms)) {
      if (verbose) {
        insight::format_alert(
          sprintf(
            "Could not extract model terms for the %s component of the model.",
            component
          )
        )
      }
      return(NULL)
    }
    if (all(keep_idx) && isTRUE(verbose)) {
      insight::format_alert("Model without intercept. VIFs may not be sensible.")
    }
  } else if (inherits(x, "brmsfit")) {
    # brms models can have more than one intercept, for example ordinal
    # models, so drop all intercepts and match coefficients to terms by name
    keep_idx <- !.is_intercept(colnames(v))
    term_assign <- term_assign[match(
      insight::clean_names(colnames(v)[keep_idx]),
      names(term_assign)
    )]
    # a coefficient without a term would give VIFs for the wrong terms
    if (!length(term_assign) || anyNA(term_assign)) {
      if (verbose) {
        insight::format_alert(
          sprintf(
            "Could not extract model terms for the %s component of the model.",
            component
          )
        )
      }
      return(NULL)
    }
    if (all(keep_idx) && isTRUE(verbose)) {
      insight::format_alert("Model without intercept. VIFs may not be sensible.")
    }
  } else if (.has_term_assignment_by_name(x)) {
    # mgcv, survreg and coxph models: match columns to terms by name. Other
    # columns, like the scale parameters of survreg models, are dropped
    named_assign <- .term_assignment_by_name(x, colnames(v))
    if (is.null(named_assign)) {
      if (verbose) {
        insight::format_alert(
          sprintf(
            "Could not extract model terms for the %s component of the model.",
            component
          )
        )
      }
      return(NULL)
    }
    # aliased coefficients have zero variance, not NA, so the check for NA
    # columns below does not find them
    is_aliased <- colnames(v) %in% named_assign$aliased
    keep_idx <- !is.na(named_assign$assign) & named_assign$assign != 0 & !is_aliased
    term_assign <- named_assign$assign[keep_idx]
    term_names <- named_assign$terms
    aliased_cols <- colnames(v)[is_aliased]
    # Cox models have no intercept
    if (
      !any(named_assign$assign == 0, na.rm = TRUE) &&
        !inherits(x, "coxph") &&
        isTRUE(verbose)
    ) {
      insight::format_alert("Model without intercept. VIFs may not be sensible.")
    }
  } else {
    keep_idx <- rep(TRUE, ncol(v))
    if (.component_has_intercept(x, component)) {
      # Standard behavior: drop the first column/row (the singular intercept)
      keep_idx[1] <- FALSE
    } else if (isTRUE(verbose)) {
      insight::format_alert("Model without intercept. VIFs may not be sensible.")
    }
  }

  # we have rank-deficiency here. remove NA columns from assignment
  if (isTRUE(attr(v, "rank_deficient")) || anyNA(v) || length(aliased_cols)) {
    na_cols <- aliased_cols
    if (!is.null(attr(v, "na_columns_index"))) {
      # If this attribute exists, then NA values were already removed from v.
      # The term assignment by name already matches the columns of v
      if (is.null(term_names)) {
        term_assign <- term_assign[-attr(v, "na_columns_index")]
      }
      na_cols <- unique(c(na_cols, names(attr(v, "na_columns_name"))))
    } else if (anyNA(v)) {
      # If no attribute exists, then we need to identify NA columns manually
      ## FIXME: this should be fixed in insight::get_varcov() to avoid this step
      idx_na <- apply(is.na(v), 2, all)
      na_cols <- unique(c(na_cols, colnames(v)[idx_na]))
      keep_idx[idx_na] <- FALSE
    }

    if (isTRUE(verbose)) {
      .warn_rank_deficient(na_cols)
    }
  }

  # Safely subset the matrix
  if (sum(keep_idx) < ncol(v)) {
    if (!is.null(term_names)) {
      # NA columns can have been removed from `keep_idx` above
      term_assign <- named_assign$assign[keep_idx]
    } else if (!is.null(term_assign) && length(term_assign) == ncol(v)) {
      term_assign <- term_assign[keep_idx]
    }
    v <- v[keep_idx, keep_idx, drop = FALSE]
  }

  f <- insight::find_formula(x, verbose = FALSE)

  # hurdle or zeroinfl model can have no zero-inflation formula, in which case
  # we have the same formula as for conditional formula part
  if (
    inherits(x, c("hurdle", "zeroinfl", "zerocount")) &&
      component == "zero_inflated" &&
      is.null(f[["zero_inflated"]])
  ) {
    f$zero_inflated <- f$conditional
  }

  if (inherits(x, "mixor")) {
    model_terms <- labels(x$terms)
  } else if (is.null(f[[component]])) {
    # for example glmmTMB models with `ziformula = ~1`, whose zero-inflation
    # formula `find_formula()` drops
    model_terms <- character(0)
  } else {
    model_terms <- labels(stats::terms(f[[component]]))
  }

  # brms formulas like `y ~ 0 + Intercept + x` list "Intercept" as a term, but
  # it is the model's intercept, which is not part of the term assignment
  if (inherits(x, "brmsfit")) {
    model_terms <- setdiff(model_terms, "Intercept")
  }

  if ("instruments" %in% names(f)) {
    model_terms <- unique(c(model_terms, labels(stats::terms(f[["instruments"]]))))
  }

  if (!is.null(term_names)) {
    model_terms <- term_names
  }

  n.terms <- length(model_terms)

  if (n.terms < 2) {
    if (isTRUE(verbose)) {
      insight::format_alert(
        sprintf(
          "Not enough model terms in the %s part of the model to check for multicollinearity.",
          component
        )
      )
    }
    return(NULL)
  }

  R <- stats::cov2cor(v)
  detR <- det(R)

  result <- vector("numeric")
  na_terms <- vector("numeric")
  n_coef <- vector("numeric")

  if (length(term_assign) > ncol(v)) {
    term_assign <- term_assign[seq_len(ncol(v))]
  }

  for (term in 1:n.terms) {
    subs <- which(term_assign == term)
    if (length(subs)) {
      result <- c(
        result,
        det(as.matrix(R[subs, subs])) * det(as.matrix(R[-subs, -subs])) / detR
      )
      n_coef <- c(n_coef, length(subs))
    } else {
      na_terms <- c(na_terms, term)
    }
  }

  # a singular correlation matrix, for example from exactly collinear
  # predictors whose model keeps all coefficients, gives meaningless VIFs,
  # some of them below 1
  if (
    .is_singular_between_terms(R, term_assign) ||
      any(is.finite(result) & result < 1 - 1e-6)
  ) {
    if (isTRUE(verbose)) {
      insight::format_warning(
        "The correlation matrix of the model coefficients is singular, so VIFs cannot be computed.",
        "Check for predictors that are linear combinations of other predictors."
      )
    }
    return(NULL)
  }

  # any terms to remove, due to rank deficiency?
  if (length(na_terms)) {
    model_terms <- model_terms[-na_terms]
  }

  # check for interactions, VIF might be inflated...
  if (
    !is.null(insight::find_interactions(x)) &&
      any(result^(1 / n_coef) > 10) &&
      isTRUE(verbose)
  ) {
    insight::format_alert(
      "Model has interaction terms. VIFs might be inflated.",
      "Try to center the variables used for the interaction, or check multicollinearity among predictors of a model without interaction terms." # nolint
    )
  }

  # check if CIs are requested
  conf_ints <- .vif_ci(x, result, ci, n_coef)

  # the adjusted VIF uses the number of coefficients of each term, as
  # car::vif() does. For multinomial and VGAM models, this is the number of
  # slopes of the term across all outcome levels
  se_factor <- result^(1 / (2 * n_coef))

  out <- insight::text_remove_backticks(
    data.frame(
      Term = model_terms,
      VIF = result,
      VIF_CI_low = 1 / (1 - conf_ints$CI_low),
      VIF_CI_high = 1 / (1 - conf_ints$CI_high),
      SE_factor = se_factor,
      Tolerance = 1 / result,
      Tolerance_CI_low = 1 - conf_ints$CI_high,
      Tolerance_CI_high = 1 - conf_ints$CI_low,
      stringsAsFactors = FALSE
    ),
    column = "Term"
  )
  attr(out, "ci") <- ci

  attr(out, "data") <- insight::text_remove_backticks(
    data.frame(
      Term = model_terms,
      VIF = result^(1 / n_coef),
      SE_factor = se_factor,
      df = n_coef,
      stringsAsFactors = FALSE
    ),
    column = "Term"
  )

  attr(out, "CI") <- data.frame(
    VIF_CI_low = (1 / (1 - conf_ints$CI_low))^(1 / n_coef),
    VIF_CI_high = (1 / (1 - conf_ints$CI_high))^(1 / n_coef),
    Tolerance_CI_low = 1 - conf_ints$CI_high,
    Tolerance_CI_high = 1 - conf_ints$CI_low,
    stringsAsFactors = FALSE
  )

  class(out) <- c("check_collinearity", "see_check_collinearity", "data.frame")
  out
}


.vif_ci <- function(x, result, ci, n_coef) {
  # CIs for the population R2 of each term's auxiliary regression, which is
  # 1 - 1 / VIF. The F statistic of the auxiliary regression follows a
  # noncentral F distribution with k and n - k - 1 df, where k is the number
  # of the other coefficients, and noncentrality lambda = n * R2 / (1 - R2).
  # The limits for lambda are inverted from that distribution and mapped to
  # R2 = lambda / (n + lambda), see Kelley (2007, Equations 68, 73, 75, 76).
  # This is the interval of MBESS::ci.R2() for fixed predictors.
  ci_lo <- ci_up <- rep(NA_real_, length(result))
  n <- .safe(insight::n_obs(x))

  if (
    is.null(ci) ||
      length(ci) != 1 ||
      !is.numeric(ci) ||
      is.na(ci) ||
      ci <= 0 ||
      ci >= 1 ||
      !is.numeric(n) ||
      length(n) != 1 ||
      is.na(n)
  ) {
    return(list(CI_low = ci_lo, CI_high = ci_up))
  }

  alpha <- (1 - ci) / 2
  k <- sum(n_coef) - n_coef
  df2 <- n - k - 1

  for (i in seq_along(result)) {
    if (is.na(result[i]) || k[i] < 1 || df2[i] < 1) {
      next
    }
    # VIFs a hair below 1 come from rounding, so R2 is at least 0
    r2 <- max(0, 1 - 1 / result[i])
    f_value <- (r2 / k[i]) / ((1 - r2) / df2[i])
    # integrate() can fail for extreme F values with df2 = 1, so the limit is
    # then NA rather than an error
    lambda_lo <- tryCatch(
      .ncp_limit(f_value, k[i], df2[i], 1 - alpha),
      error = function(e) NA_real_
    )
    lambda_up <- tryCatch(
      .ncp_limit(f_value, k[i], df2[i], alpha),
      error = function(e) NA_real_
    )
    ci_lo[i] <- .ncp_to_r2(lambda_lo, n)
    ci_up[i] <- .ncp_to_r2(lambda_up, n)
  }
  list(CI_low = ci_lo, CI_high = ci_up)
}


# an infinite noncentrality (infinite VIF) maps to R2 = 1, not NaN
.ncp_to_r2 <- function(lambda, n) {
  if (isTRUE(is.infinite(lambda))) {
    return(1)
  }
  lambda / (n + lambda)
}


# noncentrality lambda at which P(F <= f_value | lambda) = prob. The
# probability decreases in lambda, so the limit is 0 when it is already below
# prob at lambda = 0, which happens for very small F
.ncp_limit <- function(f_value, df1, df2, prob) {
  if (!is.finite(f_value)) {
    return(Inf)
  }
  fun <- function(lambda) .pf_ncp(f_value, df1, df2, lambda) - prob
  if (fun(0) <= 0) {
    return(0)
  }
  upper <- max(10, 2 * f_value * df1)
  while (fun(upper) > 0) {
    upper <- upper * 2
  }
  stats::uniroot(fun, c(0, upper), tol = 1e-10 * upper, maxiter = 1000)$root
}


# distribution function of the noncentral F distribution. stats::pf() loses
# precision for a noncentrality above about 1e6, so above 1e5 the numerator
# chi-square uses the cube-root normal approximation of Abdel-Aty (1954), and
# the denominator chi-square is integrated out
.pf_ncp <- function(q, df1, df2, ncp) {
  if (ncp <= 1e5) {
    return(stats::pf(q, df1, df2, ncp = ncp))
  }
  h <- 2 * (df1 + 2 * ncp) / (9 * (df1 + ncp)^2)
  p_num <- function(z) {
    stats::pnorm(((z / (df1 + ncp))^(1 / 3) - (1 - h)) / sqrt(h))
  }
  stats::integrate(
    function(y) p_num(q * df1 * y / df2) * stats::dchisq(y, df2),
    lower = stats::qchisq(1e-12, df2),
    upper = stats::qchisq(1e-12, df2, lower.tail = FALSE),
    rel.tol = 1e-10
  )$value
}


.term_assignments <- function(x, component, verbose = TRUE) {
  # the fallback below would take the terms of the conditional formula
  if (inherits(x, "glmmTMB") && component == "zero_inflated") {
    return(.zi_term_assignment(x))
  }
  tryCatch(
    {
      if (inherits(x, c("hurdle", "zeroinfl", "zerocount"))) {
        term_assign <- switch(
          component,
          conditional = attr(insight::get_modelmatrix(x, model = "count"), "assign"),
          zero_inflated = attr(insight::get_modelmatrix(x, model = "zero"), "assign")
        )
      } else if (inherits(x, "glmmTMB")) {
        term_assign <- attr(insight::get_modelmatrix(x), "assign")
      } else if (inherits(x, "MixMod")) {
        term_assign <- switch(
          component,
          conditional = attr(insight::get_modelmatrix(x, type = "fixed"), "assign"),
          zero_inflated = attr(insight::get_modelmatrix(x, type = "zi_fixed"), "assign")
        )
      } else if (inherits(x, "brmsfit")) {
        # the model matrix of brms models drops interaction terms, so build
        # the term assignment from the model formula instead
        term_assign <- .find_term_assignment(x, component, verbose = verbose)
        if (!length(term_assign)) {
          mm <- insight::get_modelmatrix(x)
          term_assign <- stats::setNames(
            attr(mm, "assign"),
            insight::clean_names(colnames(mm))
          )
        }
      } else {
        term_assign <- attr(insight::get_modelmatrix(x), "assign")
      }

      if (is.null(term_assign)) {
        term_assign <- .find_term_assignment(x, component, verbose = verbose)
      }

      term_assign
    },
    error = function(e) {
      .find_term_assignment(x, component, verbose = verbose)
    }
  )
}


# mgcv models, and survreg and coxph models of package survival, name the
# coefficients of each term, see `.term_assignment_by_name()`
.has_term_assignment_by_name <- function(x) {
  # multi-state Cox models have one coefficient of each term for each
  # transition, which `assign` does not map
  .is_mgcv_gam(x) ||
    inherits(x, "survreg") ||
    (inherits(x, "coxph") && !inherits(x, "coxphms"))
}


# mgcv models with one linear predictor. Models with a list of formulas, like
# `family = gaulss()`, have a list of parametric terms
.is_mgcv_gam <- function(x) {
  inherits(x, "gam") && inherits(x$pterms, "terms") && is.list(x$smooth)
}


# the term of each column `col_names` of the variance-covariance matrix: 0 for
# the intercept, NA for the scale parameters of survreg models, else the
# position of the term in `terms`. `aliased` names the columns of aliased
# coefficients. NULL if a coefficient or another column has no term
.term_assignment_by_name <- function(x, col_names) {
  coef_names <- names(stats::coef(x))
  if (.is_mgcv_gam(x)) {
    # the parametric terms, then one term for each smooth, with the columns
    # from `first.para` to `last.para`. A smooth with `by = <factor>` is one
    # smooth for each factor level
    parametric_labels <- labels(x$pterms)
    smooth_labels <- vapply(x$smooth, function(s) s$label, character(1))
    term_labels <- c(parametric_labels, smooth_labels)
    coef_assign <- rep(NA_integer_, length(coef_names))
    coef_assign[seq_along(x$assign)] <- x$assign
    for (i in seq_along(x$smooth)) {
      cols <- x$smooth[[i]]$first.para:x$smooth[[i]]$last.para
      coef_assign[cols] <- length(parametric_labels) + i
    }
  } else if (inherits(x, "coxph")) {
    # a list with the columns of each term, without `strata()` and
    # `cluster()` terms. A sparse `frailty()` term has an index past the
    # coefficients and no column, so it gets no VIF
    term_labels <- names(x$assign)
    coef_assign <- rep(NA_integer_, length(coef_names))
    for (i in seq_along(x$assign)) {
      cols <- x$assign[[i]]
      coef_assign[cols[cols <= length(coef_names)]] <- i
    }
  } else {
    # survreg: the "assign" attribute of the model matrix skips `strata()` and
    # `cluster()` terms, which have no columns. Their interactions with other
    # variables, like `age:strata(sex)`, have columns
    tt <- stats::terms(x)
    factors <- attr(tt, "factors")
    term_labels <- labels(tt)
    specials <- unlist(attr(tt, "specials"), use.names = FALSE)
    if (length(specials) && length(term_labels)) {
      is_special <- colSums(factors[specials, , drop = FALSE] != 0) > 0 &
        colSums(factors != 0) == 1
      term_labels <- term_labels[!is_special]
    }
    coef_assign <- attr(.safe(stats::model.matrix(x)), "assign")
  }

  if (
    length(coef_assign) != length(coef_names) ||
      anyNA(coef_assign) ||
      any(coef_assign > length(term_labels))
  ) {
    return(NULL)
  }

  # the column names from insight have no backticks, but coefficient names
  # can keep them
  col_clean <- gsub("`", "", col_names, fixed = TRUE)
  coef_clean <- gsub("`", "", coef_names, fixed = TRUE)
  col_assign <- coef_assign[match(col_clean, coef_clean)]

  # a column without a term would be left out of the VIFs without notice
  no_term <- is.na(col_assign)
  if (inherits(x, "survreg")) {
    no_term <- no_term & !startsWith(col_clean, "Log(scale")
  }
  if (any(no_term)) {
    return(NULL)
  }

  list(
    assign = col_assign,
    terms = term_labels,
    aliased = col_names[col_clean %in% coef_clean[is.na(stats::coef(x))]]
  )
}


.find_term_assignment <- function(x, component, verbose = TRUE) {
  f <- insight::find_formula(x, verbose = FALSE)[[component]]
  if (is.null(f)) {
    return(NULL)
  }

  mm <- NULL
  mf <- insight::get_data(x, source = "mf", verbose = FALSE)
  if (!is.null(mf)) {
    mf_terms <- attr(mf, "terms")
    if (!is.null(mf_terms)) {
      mm <- tryCatch(
        stats::model.matrix(mf_terms, data = mf),
        error = function(e) NULL
      )
    }
  }

  if (is.null(mm)) {
    dat <- insight::get_data(x, verbose = FALSE)
    if (is.null(dat)) {
      return(NULL)
    }
    # without the response, a response such as `r | trials(n)` in brms is
    # not evaluated
    fallback_terms <- list(
      .safe(stats::terms(x)),
      .safe(stats::terms(f)),
      .safe(stats::delete.response(stats::terms(f))),
      f
    )
    for (trm in fallback_terms) {
      if (is.null(trm)) {
        next
      }
      dat_trm <- tryCatch(
        stats::model.frame(trm, data = dat, na.action = stats::na.pass),
        error = function(e) NULL
      )
      if (is.null(dat_trm)) {
        next
      }
      mm <- tryCatch(
        stats::model.matrix(trm, data = dat_trm),
        error = function(e) NULL
      )
      if (!is.null(mm)) {
        break
      }
    }
  }

  if (is.null(mm)) {
    return(NULL)
  }

  term_assign <- attr(mm, "assign")
  if (is.null(term_assign)) {
    return(NULL)
  }

  if (insight::is_gam_model(x)) {
    model_params <- as.vector(unlist(insight::find_parameters(x)[c(
      component,
      "smooth_terms"
    )]))
  } else {
    model_params <- insight::find_parameters(x)[[component]]
  }

  # brms names population-level effects "b_<name>"
  if (inherits(x, "brmsfit")) {
    model_params <- sub("^b_", "", model_params)
  }

  coef_names <- insight::clean_names(colnames(mm))
  param_names <- insight::clean_names(model_params)

  if (!.has_intercept(param_names) && .has_intercept(coef_names)) {
    int_pos <- which(tolower(coef_names) %in% .intercepts())[1]
    coef_names <- coef_names[-int_pos]
    term_assign <- term_assign[-int_pos]
  }

  # brms models match coefficients to terms by name, see `.check_collinearity()`
  if (inherits(x, "brmsfit")) {
    names(term_assign) <- coef_names
  }
  idx <- match(
    param_names,
    coef_names
  )

  if (anyNA(idx)) {
    idx <- idx[!is.na(idx)]
  }

  term_assign[idx]
}


# the zero-inflation model matrix of glmmTMB has the fixed effects of the
# zero-inflation formula, from the rows used in the fit
.zi_term_assignment <- function(x) {
  .safe(attr(stats::model.matrix(x, component = "zi"), "assign"))
}

# TRUE if the correlation matrix is singular after the columns of each term
# are made uncorrelated with each other. Correlation between the columns of
# one term, for example of raw polynomials, does not change the VIFs, so
# only collinearity between terms counts. The cutoff is the one solve() uses.
# Without a term for each column, or when the columns of one term cannot be
# made uncorrelated, this returns FALSE.
.is_singular_between_terms <- function(R, term_assign) {
  if (anyNA(R) || length(term_assign) != ncol(R)) {
    return(FALSE)
  }
  w <- diag(ncol(R))
  for (term in unique(stats::na.omit(term_assign))) {
    idx <- which(term_assign == term)
    if (length(idx) > 1) {
      chol_r <- .safe(chol(R[idx, idx, drop = FALSE]))
      if (is.null(chol_r)) {
        return(FALSE)
      }
      w[idx, idx] <- backsolve(chol_r, diag(length(idx)))
    }
  }
  rc <- .safe(rcond(crossprod(w, R %*% w)))
  !is.null(rc) && is.finite(rc) && rc < .Machine$double.eps
}

# multinomial models from nnet, mclogit and brglm2 (brmultinom, and bracl,
# which inherits from brmultinom)
.is_multinom_model <- function(x) {
  inherits(x, c("multinom", "mblogit", "brmultinom"))
}

# ordinal models with thresholds in place of one intercept. clmm2 inherits
# from clm2, and stan_polr fits from polr
.is_threshold_model <- function(x) {
  inherits(x, c("clm", "clmm", "clm2", "polr", "svyolr"))
}

# names of the estimated slopes of an ordinal model, the term each one belongs
# to, and the model matrix columns the fit dropped as aliased
.threshold_slopes <- function(x, component) {
  if (inherits(x, c("clm", "clmm", "clm2"))) {
    beta <- x$beta
  } else {
    beta <- x$coefficients
  }
  # clm keeps aliased slopes as NA, polr and clmm drop them. Coefficient names
  # can keep backticks, which the column names of the variance-covariance
  # matrix do not have
  slope_names <- gsub("`", "", names(beta)[!is.na(beta)], fixed = TRUE)

  # build the model matrix from the rows of the fit and with its contrasts,
  # which can differ from the contrasts in options(). insight cannot build the
  # model matrix of clm2 and clmm2 models, and returns a list without an
  # "assign" attribute for clm models
  f <- insight::find_formula(x, verbose = FALSE)[[component]]
  mm <- .safe(stats::model.matrix(
    stats::delete.response(stats::terms(f)),
    data = insight::get_data(x, verbose = FALSE),
    contrasts.arg = x$contrasts
  ))
  if (is.null(mm)) {
    mm <- .safe(insight::get_modelmatrix(x))
  }
  if (!is.matrix(mm) || is.null(attr(mm, "assign"))) {
    return(list(names = slope_names, assign = NULL, aliased = character(0)))
  }
  colnames(mm) <- gsub("`", "", colnames(mm), fixed = TRUE)

  # a factor level that no row of the fit has gives a column of zeros, which
  # the fit drops, but it is not an aliased predictor
  used <- colSums(abs(mm), na.rm = TRUE) > 0
  mm_names <- setdiff(colnames(mm)[used], "(Intercept)")

  # clm drops a location term that is also a nominal effect, which is not
  # collinearity
  aliased <- setdiff(mm_names, slope_names)
  if (inherits(x, "clm")) {
    nominal <- .safe(labels(stats::terms(x$formulas$nominal)))
    aliased_terms <- labels(stats::terms(f))[
      attr(mm, "assign")[match(aliased, colnames(mm))]
    ]
    aliased <- aliased[!aliased_terms %in% nominal]
  }

  list(
    names = slope_names,
    assign = attr(mm, "assign")[match(slope_names, colnames(mm))],
    aliased = aliased
  )
}

# clm models can have scale and nominal effects, which are not slopes of the
# linear predictor, so the VIFs leave them out
.alert_clm_effects <- function(x) {
  left_out <- NULL
  for (i in c("scale", "nominal")) {
    effects <- .safe(labels(stats::terms(x$formulas[[i]])))
    if (length(effects)) {
      left_out <- c(left_out, sprintf("%s effects (%s)", i, toString(effects)))
    }
  }
  if (length(left_out)) {
    insight::format_alert(
      "VIFs are computed for the location effects only.",
      sprintf("Left out: %s.", paste(left_out, collapse = " and "))
    )
  }
}

.warn_rank_deficient <- function(na_cols = NULL) {
  if (length(na_cols) > 0) {
    insight::format_warning(
      "Model matrix is rank deficient. VIFs may not be sensible.",
      paste0(
        "The following coefficients have VIF = Inf / tolerance = 0: ",
        paste0(na_cols, collapse = ", ")
      )
    )
  } else {
    insight::format_warning(
      "Model matrix is rank deficient. VIFs may not be sensible."
    )
  }
}

# VGAM models with the multinomial, cumulative, sratio, cratio, acat, or
# poissonff family, whose model matrix has an "assign" list
.is_vglm_categorical <- function(x) {
  inherits(x, "vglm") &&
    !inherits(x, "vgam") &&
    isTRUE(
      .safe(x@family@vfamily[1]) %in%
        c("multinomial", "cumulative", "sratio", "cratio", "acat", "poissonff")
    )
}

# coefficient names of multinomial models are prefixed with the outcome level,
# like "b:x1" (nnet::multinom, brglm2) or "b~x1" (mclogit::mblogit). This
# returns the names without that prefix, and NA for names that could not be
# matched. Names are returned unchanged when there is no prefix.
.multinom_coef_names <- function(x, coef_names, mm_names = NULL) {
  if (inherits(x, "mblogit")) {
    coef_mat <- x$coefmat
    sep <- "~"
  } else {
    coef_mat <- stats::coef(x)
    sep <- ":"
  }
  # brglm2::bracl returns a vector of coefficients, with the prefix only for
  # coefficients that differ between outcome levels, so match the names
  # against all prefixed and plain model matrix columns
  if (inherits(x, "bracl") && !is.matrix(coef_mat)) {
    if (!length(mm_names)) {
      return(rep(NA_character_, length(coef_names)))
    }
    prefixed <- outer(x$lev, mm_names, paste, sep = sep)
    lookup <- stats::setNames(rep(mm_names, each = length(x$lev)), as.vector(prefixed))
    # in parallel models, the slopes have no prefix
    if (!isFALSE(x$parallel)) {
      lookup <- c(lookup, stats::setNames(mm_names, mm_names))
    }
    if (anyDuplicated(names(lookup))) {
      return(rep(NA_character_, length(coef_names)))
    }
    return(unname(lookup[coef_names]))
  }
  # nnet::multinom models with two outcome levels have no prefix, because
  # coef() returns a vector
  if (!is.matrix(coef_mat)) {
    return(coef_names)
  }
  colnames(coef_mat) <- gsub("`", "", colnames(coef_mat), fixed = TRUE)
  prefixed <- outer(rownames(coef_mat), colnames(coef_mat), paste, sep = sep)
  # level and coefficient names can combine into the same name, for example
  # level "b" with "x1:x3" and level "b:x1" with "x3"
  if (anyDuplicated(as.vector(prefixed))) {
    return(rep(NA_character_, length(coef_names)))
  }
  predictors <- matrix(colnames(coef_mat), nrow(coef_mat), ncol(coef_mat), byrow = TRUE)
  predictors[match(coef_names, prefixed)]
}

#' @keywords internal
.intercepts <- function() {
  c(
    "(intercept)_zi",
    "intercept (zero-inflated)",
    "intercept (zero-inflation)",
    "intercept",
    "zi_intercept",
    "(intercept)",
    "b_intercept",
    "b_zi_intercept"
  )
}

#' @keywords internal
.has_intercept <- function(x) {
  any(.is_intercept(x))
}

#' @keywords internal
.is_intercept <- function(x) {
  tolower(x) %in% .intercepts() | startsWith(tolower(x), "intercept")
}

# ========================================================================
# old code - we keep this as backup for a while, to check whether
# https://github.com/easystats/performance/pull/952/ works as intended
# ========================================================================

# .find_term_assignment <- function(x, component, verbose = TRUE) {
#   pred <- insight::find_predictors(x)[[component]]
#
#   if (is.null(pred)) {
#     return(NULL)
#   }
#
#   dat <- insight::get_data(x, verbose = FALSE)[, pred, drop = FALSE]
#
#   parms <- unlist(lapply(seq_along(pred), function(i) {
#     p <- pred[i]
#     if (is.factor(dat[[p]])) {
#       ps <- paste0(p, levels(dat[[p]]))
#       names(ps)[seq_along(ps)] <- i
#       ps
#     } else {
#       names(p) <- i
#       p
#     }
#   }))
#
#   if (insight::is_gam_model(x)) {
#     model_params <- as.vector(unlist(insight::find_parameters(x)[c(
#       component,
#       "smooth_terms"
#     )]))
#   } else {
#     model_params <- insight::find_parameters(x)[[component]]
#   }
#
#   as.numeric(names(parms)[match(
#     insight::clean_names(model_params),
#     parms
#   )])
# }
