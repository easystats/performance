#' @title Compute the model's R2
#' @name r2
#'
#' @description Calculate the R2, also known as the coefficient of
#'   determination, value for different model objects. Depending on the model,
#'   R2, pseudo-R2, or marginal / adjusted R2 values are returned.
#'
#' @param model A statistical model.
#' @param verbose Logical. Should details about R2 and CI methods be given
#' (`TRUE`) or not (`FALSE`)?
#' @param ci Confidence interval level, as scalar. If `NULL` (default), no
#' confidence intervals for R2 are calculated.
#' @param multivariate Logical. Should multiple R2 values be reported as
#' separated by response (FALSE) or should a single R2 be reported as
#' combined across responses computed by [`r2_mlm`] (TRUE).
#' @param adjust Type of adjusted R2 for linear models (`lm`). One of
#' `"traditional"` (default, also `"fisher"`, `"ezekiel"`; the adjusted R2 of
#' [`summary.lm()`][stats::summary.lm]), `"olkin-pratt"` (exact Olkin-Pratt
#' estimator of the population R2), `"pratt"` (Pratt approximation of the
#' Olkin-Pratt estimator), `"population"` (positive-part Pratt estimator of the
#' population R2, also `"pratt-positive"`), or `"cross-validity"` (Browne
#' estimator of the cross-validity R2 based on the positive-part Pratt
#' estimator, also `"browne"`). See 'Details'. Other models ignore this
#' argument.
#' @param ... Arguments passed down to the related r2-methods.
#' @inheritParams r2_nakagawa
#'
#' @return Returns a list containing values related to the most appropriate R2
#'   for the given model (or `NULL` if no R2 could be extracted). See the
#'   list below:
#'   - Logistic models: [Tjur's R2][r2_tjur]
#'   - Generalized linear models: [Nagelkerke's R2][r2_nagelkerke]
#'   - Multinomial Logit: [McFadden's R2][r2_mcfadden]
#'   - Beta or ordered Beta: [Ferrari's R2][r2_ferrari]
#'   - Dirichlet regression (package *DirichletReg*): squared correlation
#'     between observed and fitted proportions, averaged across categories
#'     (see 'Details'). The per-category values are returned as `R2_categories`.
#'   - Models with zero-inflation: [R2 for zero-inflated models][r2_zeroinflated]
#'   - Mixed models: [Nakagawa's R2][r2_nakagawa]
#'   - GAMMs from *gamm4* and *mgcv* (`gamm4::gamm4()`, `mgcv::gamm()`):
#'     conditional and marginal R2 computed from the predictions of the whole
#'     model, including smooth terms and random effects. The conditional R2 is
#'     the variance of the conditional predictions divided by the sum of this
#'     variance and the variance of the conditional residuals. The marginal R2
#'     uses the variance of the marginal predictions in the numerator. For models
#'     without random effects, the R2 of the fitted values is returned.
#'   - Bayesian models: [R2 bayes][r2_bayes]
#'   - Additional model families from package *glmmTMB* that are not mentioned
#'     above (like `nbinom1`, `compois`, `betabinomial` etc.) default to
#'     [McFadden's R2][r2_mcfadden].
#'   - R2 for models from package *gamlss* is extracted directly from the
#'     `summary()`, if available. Else, [McFadden's R2][r2_mcfadden] is returned.
#'   - Quantile regression (package *quantreg*): R1 of Koenker and Machado
#'     (1999), returned as `R2` (see 'Details').
#'
#' @details
#' For `DirichletRegModel` objects, `r2()` returns the pseudo-R2 of Riera et al.
#' (2025). It is the squared correlation between the observed proportions and
#' the fitted (expected) proportions of each response category, averaged across
#' categories. Riera et al. (2025) use Spearman's rank correlation, which is the
#' default here. Use `method = "pearson"` for the squared Pearson correlation.
#' Nagelkerke's R2 and McFadden's R2 are not defined for most Dirichlet models,
#' because their log-likelihood is a log density and mostly positive (see
#' [`r2_nagelkerke()`] and [`r2_mcfadden()`]). Cox and Snell's R2 depends only on
#' the likelihood-ratio statistic and stays defined. It is available via
#' [`r2_coxsnell()`].
#'
#' For quantile regression models (`rq` and `rqs` from package *quantreg*),
#' `r2()` returns the R1 of Koenker and Machado (1999). It compares the check
#' loss of the model with the check loss of the intercept-only model at the
#' same quantile. The value is returned as `R2`, so that functions that use the
#' `R2` column, such as [`model_performance()`] and [`compare_performance()`],
#' find it. Its name and the printed output label it R1. `rqs` objects give one
#' value per quantile.
#'
#' @references
#' Koenker, R., and Machado, J. A. F. (1999). Goodness of fit and related
#' inference processes for quantile regression. Journal of the American
#' Statistical Association, 94(448), 1296-1310.
#' \doi{10.1080/01621459.1999.10473882}
#'
#' Riera, M., Vila, M., Melero, Y., Saez, L., and Pino, J. (2025). Climatic
#' niche conservatism in non-native plants is largely dependent on their
#' climatic niche breadth in the native range. Journal of Ecology.
#' \doi{10.1111/1365-2745.70092}
#'
#' @section Comparing R2 values across model families:
#' The interpretation of R2 depends on the model. For linear models, R2 is
#' the proportion of explained variance. Tjur's R2 for logistic models is the
#' difference in mean predicted probabilities between the observed outcome
#' classes. Nagelkerke's R2 rescales a likelihood-ratio measure against the
#' null model. Nakagawa's marginal and conditional R2 for mixed models use
#' variance components on the model scale. The distribution-specific variance
#' depends on the model family.
#'
#' Pseudo-R2 measures can have different ranges and typical values. Compare
#' values that use the same R2 definition, model family, link, response scale,
#' and observations. To compare predictions across models of the same outcome,
#' use a common measure such as [`performance_rmse()`] for quantitative outcomes
#' or [`performance_logloss()`] for binary outcomes. Evaluate each model on
#' the same held-out observations or use the same cross-validation splits.
#'
#' @details
#' For linear models, `adjust` selects the estimator of the adjusted R2. The
#' traditional adjusted R2 (Fisher, Ezekiel) is a biased estimator of
#' the population R2. With \eqn{n} observations, \eqn{p} predictors, and the
#' observed \eqn{R^2}, the Olkin-Pratt estimator is
#' \deqn{1 - \frac{n - 3}{n - p - 1}(1 - R^2)\,
#' {}_2F_1\left(1, 1; \frac{n - p + 1}{2}; 1 - R^2\right)}
#' The Pratt approximation replaces the hypergeometric function with
#' \eqn{1 + 2(1 - R^2) / (n - p - 2.3)} (Shieh, 2008). The positive-part
#' estimators are truncated at zero. The cross-validity estimator (Browne,
#' 1975) estimates the R2 of the model when applied to new data. These
#' alternative formulas assume a model with an intercept and \eqn{n - p - 1}
#' residual degrees of freedom. They return `NA` for intercept-only models or
#' when `n - p - 1` is not positive. Information criteria are more suitable for
#' model selection than any R2 estimator.
#'
#' @references
#' - Browne, M. W. (1975). Predictive validity of a linear regression equation.
#'   British Journal of Mathematical and Statistical Psychology, 28(1), 79-87.
#'   \doi{10.1111/j.2044-8317.1975.tb00550.x}
#' - Olkin, I., and Pratt, J. W. (1958). Unbiased estimation of certain
#'   correlation coefficients. The Annals of Mathematical Statistics, 29(1),
#'   201-211. \doi{10.1214/aoms/1177706717}
#' - Shieh, G. (2008). Improved shrinkage estimation of squared multiple
#'   correlation coefficient and squared cross-validity coefficient.
#'   Organizational Research Methods, 11(2), 387-407.
#'   \doi{10.1177/1094428106292901}
#'
#' @note
#' If there is no `r2()`-method defined for the given model class, `r2()` tries
#' to return a "generic" r-quared value, calculated as following:
#' `1-sum((y-y_hat)^2)/sum((y-y_bar)^2)`
#'
#' @seealso
#' [`r2_bayes()`], [`r2_coxsnell()`], [`r2_kullback()`], [`r2_loo()`],
#' [`r2_mcfadden()`], [`r2_multilevel()`], [`r2_nagelkerke()`],
#' [`r2_nakagawa()`], [`r2_tjur()`], [`r2_xu()`], [`r2_zeroinflated()`], and
#' [`r2_mlm()`].
#'
#' @examplesIf require("lme4")
#' # Pseudo r-quared for GLM
#' model <- glm(vs ~ wt + mpg, data = mtcars, family = "binomial")
#' r2(model)
#'
#' # r-squared including confidence intervals
#' model <- lm(mpg ~ wt + hp, data = mtcars)
#' r2(model, ci = 0.95)
#'
#' # other estimators of the adjusted r-squared
#' r2(model, adjust = "olkin-pratt")
#' r2(model, adjust = "cross-validity")
#'
#' model <- lme4::lmer(Sepal.Length ~ Petal.Length + (1 | Species), data = iris)
#' r2(model)
#' @export
r2 <- function(model, ...) {
  UseMethod("r2")
}


# Default models -----------------------------------------------

#' @rdname r2
#' @export
r2.default <- function(model, ci = NULL, verbose = TRUE, ...) {
  # CI has own function
  if (!is.null(ci) && !is.na(ci)) {
    return(.r2_ci(model, ci = ci, verbose = verbose, ...))
  }

  minfo <- list(...)$model_info
  if (is.null(minfo)) {
    minfo <- suppressWarnings(insight::model_info(model, verbose = FALSE))
  }

  ## TODO: implement bootstrapped CIs later?
  # check input
  # ci <- .check_r2_ci_args(ci, ci_method, "bootstrap", verbose)

  out <- tryCatch(
    {
      if (minfo$is_binomial) {
        resp <- .recode_to_zero(insight::get_response(model, verbose = FALSE))
      } else {
        resp <- datawizard::to_numeric(
          insight::get_response(model, verbose = FALSE),
          dummy_factors = FALSE,
          preserve_levels = TRUE
        )
      }
      mean_resp <- mean(resp, na.rm = TRUE)
      pred <- insight::get_predicted(model, ci = NULL, verbose = FALSE)
      list(R2 = 1 - sum((resp - pred)^2) / sum((resp - mean_resp)^2))
    },
    error = function(e) {
      NULL
    }
  )

  if (is.null(out) && isTRUE(verbose)) {
    insight::print_color(
      sprintf("`r2()` does not support models of class `%s`.\n", class(model)[1]),
      "red"
    )
  }

  if (!is.null(out)) {
    names(out$R2) <- "R2"
    class(out) <- c("r2_generic", class(out))
  }

  out
}


#' @rdname r2
#' @export
r2.lm <- function(model, ci = NULL, adjust = "traditional", ...) {
  adjust <- .check_r2_adjust(adjust)
  if (!is.null(ci) && !is.na(ci)) {
    return(.r2_ci(model, ci = ci, adjust = adjust, ...))
  }
  .r2_lm(summary(model), adjust = adjust)
}

#' @export
r2.phylolm <- r2.lm

# helper -------------

.r2_lm <- function(model_summary, ci = NULL, adjust = "traditional") {
  out <- list(
    R2 = model_summary$r.squared,
    R2_adjusted = model_summary$adj.r.squared
  )

  if (adjust != "traditional") {
    # number of predictors (without intercept) and number of observations
    p <- unname(model_summary$fstatistic[2])
    n <- unname(sum(model_summary$df[1:2]))
    out$R2_adjusted <- .r2_adjust(out$R2, n = n, p = p, type = adjust)
  }

  names(out$R2) <- "R2"
  names(out$R2_adjusted) <- "adjusted R2"

  f.stat <- model_summary$fstatistic[1]
  DoF <- model_summary$fstatistic[2]
  DoF_residual <- model_summary$fstatistic[3]

  if (!is.null(f.stat)) {
    attr(out, "p") <- stats::pf(f.stat, DoF, DoF_residual, lower.tail = FALSE)
    attr(out, "F") <- f.stat
    attr(out, "df") <- DoF
    attr(out, "df_residual") <- DoF_residual
  }

  attr(out, "model_type") <- "Linear"
  structure(class = "r2_generic", out)
}


#' @export
r2.summary.lm <- function(model, ci = NULL, adjust = "traditional", ...) {
  adjust <- .check_r2_adjust(adjust)
  if (!is.null(ci) && !is.na(ci)) {
    return(.r2_ci(model, ci = ci, adjust = adjust, ...))
  }
  .r2_lm(model, adjust = adjust)
}


#' @export
r2.systemfit <- function(model, ...) {
  out <- lapply(summary(model)$eq, function(model_summary) {
    s <- list(
      R2 = model_summary$r.squared,
      R2_adjusted = model_summary$adj.r.squared
    )

    names(s$R2) <- "R2"
    names(s$R2_adjusted) <- "adjusted R2"

    s
  })

  names(out) <- names(insight::find_formula(model))
  out
}


#' @export
r2.lm_robust <- function(model, ...) {
  out <- list(
    R2 = tryCatch(
      model[["r.squared"]],
      error = function(e) NULL
    ),
    R2_adjusted = tryCatch(
      model[["adj.r.squared"]],
      error = function(e) NULL
    )
  )
  names(out$R2) <- "R2"
  names(out$R2_adjusted) <- "adjusted R2"
  attr(out, "model_type") <- "Linear"
  structure(class = "r2_generic", out)
}


# Koenker & Machado (1999), R1 = 1 - V_hat / V_tilde, where V_hat is the
# minimized check loss of the model and V_tilde the check loss of the
# intercept-only model at the same tau. `rho` stores the minimized loss. For
# `rqs` objects, there is one value per tau. The value is stored as `R2`,
# because other functions look for the `R2` column. Its name says R1.
#' @export
r2.rq <- function(model, ...) {
  rho_null <- .safe({
    null_call <- stats::update(model, . ~ 1, evaluate = FALSE)
    # `quantreg` may not be attached
    null_call[[1]] <- quote(quantreg::rq)
    eval(null_call, envir = environment(stats::formula(model)))$rho
  })
  if (is.null(rho_null)) {
    insight::format_warning("Could not fit the intercept-only quantile regression model.")
    return(NULL)
  }
  r1 <- 1 - model$rho / rho_null
  tau <- model$tau
  if (length(r1) == 1L) {
    names(r1) <- "R1 (Koenker-Machado)"
  } else {
    names(r1) <- paste0("R1 (Koenker-Machado, tau = ", tau, ")")
  }
  out <- list(R2 = r1)
  attr(out, "model_type") <- "Quantile"
  class(out) <- c("r2_pseudo", class(out))
  out
}

#' @export
r2.rqs <- r2.rq


#' @export
r2.ols <- function(model, ...) {
  out <- list(R2 = model$stats["R2"])
  names(out$R2) <- "R2"

  attr(out, "model_type") <- "Linear"
  structure(class = "r2_generic", out)
}

#' @export
r2.lrm <- r2.ols

#' @export
r2.cph <- r2.ols


#' @export
r2.mhurdle <- function(model, ...) {
  resp <- insight::get_response(model, verbose = FALSE)
  mean_resp <- mean(resp, na.rm = TRUE)
  ftd <- model$fitted.values[, "pos", drop = TRUE] *
    (1 - model$fitted.values[, "zero", drop = TRUE])
  n <- length(resp)
  K <- insight::n_parameters(model)
  Ko <- length(model$naive$coefficients)

  out <- list(
    R2 = 1 - sum((resp - ftd)^2) / sum((resp - mean_resp)^2),
    R2_adjusted = 1 - (n - Ko) / (n - K) * sum((resp - ftd)^2) / sum((resp - mean_resp)^2)
  )

  names(out$R2) <- "R2"
  names(out$R2_adjusted) <- "adjusted R2"

  attr(out, "model_type") <- "Limited Dependent Variable"
  structure(class = "r2_generic", out)
}


#' @export
r2.aov <- function(model, ci = NULL, ...) {
  if (!is.null(ci) && !is.na(ci)) {
    return(.r2_ci(model, ci = ci, ...))
  }

  model_summary <- stats::summary.lm(model)

  out <- list(
    R2 = model_summary$r.squared,
    R2_adjusted = model_summary$adj.r.squared
  )

  names(out$R2) <- "R2"
  names(out$R2_adjusted) <- "adjusted R2"

  attr(out, "model_type") <- "Anova"
  structure(class = "r2_generic", out)
}

#' @rdname r2
#' @export
r2.mlm <- function(model, multivariate = TRUE, ...) {
  if (multivariate) {
    out <- r2_mlm(model)
  } else {
    model_summary <- summary(model)

    out <- lapply(names(model_summary), function(i) {
      tmp <- list(
        R2 = model_summary[[i]]$r.squared,
        R2_adjusted = model_summary[[i]]$adj.r.squared,
        Response = sub("Response ", "", i, fixed = TRUE)
      )
      names(tmp$R2) <- "R2"
      names(tmp$R2_adjusted) <- "adjusted R2"
      names(tmp$Response) <- "Response"
      tmp
    })

    names(out) <- names(model_summary)
  }

  attr(out, "model_type") <- "Multivariate Linear"
  structure(class = "r2_mlm", out)
}


#' @export
r2.glm <- function(model, ci = NULL, verbose = TRUE, ...) {
  if (!is.null(ci) && !is.na(ci)) {
    return(.r2_ci(model, ci = ci, verbose = verbose, ...))
  }

  info <- list(...)$model_info
  if (is.null(info)) {
    info <- suppressWarnings(insight::model_info(model, verbose = FALSE))
  }

  if (info$family %in% c("gaussian", "inverse.gaussian")) {
    out <- r2.default(model, ...)
  } else if (info$is_logit && info$is_bernoulli) {
    out <- list(R2_Tjur = r2_tjur(model, model_info = info, ...))
    attr(out, "model_type") <- "Logistic"
    names(out$R2_Tjur) <- "Tjur's R2"
    class(out) <- c("r2_pseudo", class(out))
  } else if (info$is_binomial && !info$is_bernoulli && class(model)[1] == "glm") {
    if (verbose) {
      insight::format_warning(
        "Can't calculate accurate R2 for binomial models that are not Bernoulli models."
      )
    }
    out <- NULL
  } else if (info$is_orderedbeta) {
    # ordered-beta-regression
    out <- r2_ferrari(model, correct_bounds = TRUE)
  } else if (info$is_beta) {
    # beta-regression
    out <- r2_ferrari(model)
  } else {
    r2_val <- r2_nagelkerke(model, verbose = verbose, ...)
    if (is.null(r2_val)) {
      out <- NULL
    } else {
      out <- list(R2_Nagelkerke = r2_val)
      names(out$R2_Nagelkerke) <- "Nagelkerke's R2"
      attr(out, "model_type") <- "Generalized Linear"
      class(out) <- c("r2_pseudo", class(out))
    }
  }
  out
}

#' @export
r2.glmx <- r2.glm


#' @export
r2.nestedLogit <- function(model, ci = NULL, verbose = TRUE, ...) {
  out <- list(R2_Tjur = r2_tjur(model, ...))
  attr(out, "model_type") <- "Logistic"
  class(out) <- c("r2_pseudo", class(out))
  out
}


# mfx models ---------------------

#' @export
r2.logitmfx <- function(model, ...) {
  r2(model$fit, ...)
}

#' @export
r2.logitor <- r2.logitmfx

#' @export
r2.poissonirr <- r2.logitmfx

#' @export
r2.poissonmfx <- r2.logitmfx

#' @export
r2.probitmfx <- r2.logitmfx

#' @export
r2.negbinirr <- r2.logitmfx

#' @export
r2.negbinmfx <- r2.logitmfx

#' @export
r2.betamfx <- r2.logitmfx

#' @export
r2.betaor <- r2.logitmfx

#' @export
r2.model_fit <- r2.logitmfx


# Cox & Snell R2 ---------------------

#' @export
r2.BBreg <- function(model, ...) {
  out <- list(R2_CoxSnell = r2_coxsnell(model))
  names(out$R2_CoxSnell) <- "Cox & Snell's R2"
  class(out) <- c("r2_pseudo", class(out))
  out
}

#' @export
r2.crch <- r2.BBreg

#' @export
r2.bayesx <- r2.BBreg


# Nagelkerke R2 ----------------------

#' @export
r2.censReg <- function(model, ...) {
  out <- list(R2_Nagelkerke = r2_nagelkerke(model))
  names(out$R2_Nagelkerke) <- "Nagelkerke's R2"
  class(out) <- c("r2_pseudo", class(out))
  out
}

#' @export
r2.cpglm <- r2.censReg

#' @export
r2.serp <- r2.censReg

#' @export
r2.clm <- r2.censReg

#' @export
r2.clm2 <- r2.censReg

#' @export
r2.coxph <- r2.censReg

#' @export
r2.polr <- r2.censReg

#' @export
r2.survreg <- r2.censReg

#' @export
r2.truncreg <- r2.censReg

#' @export
r2.bracl <- r2.censReg

#' @export
r2.brmultinom <- r2.censReg

#' @export
r2.bife <- r2.censReg

#' @export
r2.mclogit <- function(model, ...) {
  r2_nagelkerke(model)
}

#' @export
r2.mblogit <- function(model, ...) {
  r2_nagelkerke(model)
}


# McFadden ----------------------

#' @export
r2.multinom <- function(model, ...) {
  out <- r2_mcfadden(model)
  class(out) <- c("r2_pseudo", class(out))
  out
}

#' @export
r2.mlogit <- r2.multinom


# Zeroinflated R2 ------------------

#' @export
r2.hurdle <- function(model, ...) {
  r2_zeroinflated(model)
}

#' @export
r2.zerotrunc <- r2.hurdle

#' @export
r2.zeroinfl <- r2.hurdle


# Nakagawa R2 ----------------------

#' @rdname r2
#' @export
r2.merMod <- function(model, ci = NULL, tolerance = 1e-5, ...) {
  r2_nakagawa(model, ci = ci, tolerance = tolerance, ...)
}

#' @export
r2.cpglmm <- r2.merMod

#' @export
r2.glmmadmb <- r2.merMod

#' @export
r2.lme <- r2.merMod

#' @export
r2.clmm <- r2.merMod

#' @export
r2.mixed <- r2.merMod

#' @export
r2.MixMod <- r2.merMod

#' @export
r2.rlmerMod <- r2.merMod

#' @export
r2.glmmTMB <- function(model, ci = NULL, tolerance = 1e-5, verbose = TRUE, ...) {
  # most models are mixed models
  if (insight::is_mixed_model(model)) {
    return(r2_nakagawa(model, ci = ci, tolerance = tolerance, ...))
  }

  # retrieve information about model
  info <- insight::model_info(model, verbose = FALSE)

  # R2 is not unique for models with a dispersion model (#435)
  if (verbose && !is.null(insight::find_predictors(model, component = "dispersion", flatten = TRUE))) {
    insight::format_warning("Effects of dispersion model are ignored.")
  }

  # all zero-inflated models use the default method
  if (info$is_zero_inflated) {
    return(r2_zeroinflated(model))
  }

  # call default method again, and calculate confidence intervals. ".r2_ci()"
  # will just call the default "r2()" with "ci = NULL" again.
  if (!is.null(ci) && !is.na(ci)) {
    return(.r2_ci(model, ci = ci, ...))
  }

  # calculate r2 for non-mixed glmmTMB models here -------------------------
  model_family <- info$family
  matrix_response <- grepl("cbind", insight::find_response(model), fixed = TRUE)

  switch(
    model_family,
    gaussian = .safe(.r2_lm_manual(model)),
    binomial = {
      if (!info$is_bernoulli) {
        # currently, non-bernoulli binomial models are not supported
        if (verbose) {
          insight::format_warning(
            "Can't calculate accurate R2 for binomial models that are not Bernoulli models."
          )
        }
        NULL
      } else {
        # logistic regression with binary outcome
        out <- list(R2_Tjur = r2_tjur(model, model_info = info, ...))
        attr(out, "model_type") <- "Logistic"
        names(out$R2_Tjur) <- "Tjur's R2"
        class(out) <- c("r2_pseudo", class(out))
        out
      }
    },
    betabinomial = {
      # currently, beta-binomial models without proportion response are not
      # supported
      if (matrix_response) {
        if (verbose) {
          insight::format_warning(
            "Can't calculate accurate R2 for beta-binomial models with matrix-response formulation."
          )
        }
        NULL
      } else {
        r2_mcfadden(model)
      }
    },
    # Poisson-regression or Gamma uses Nagelkerke's R2
    Gamma = ,
    poisson = {
      r2_val <- r2_nagelkerke(model, verbose = verbose, ...)
      if (is.null(r2_val)) {
        NULL
      } else {
        out <- list(R2_Nagelkerke = r2_val)
        names(out$R2_Nagelkerke) <- "Nagelkerke's R2"
        attr(out, "model_type") <- "Generalized Linear"
        class(out) <- c("r2_pseudo", class(out))
        out
      }
    },
    ordbeta = r2_ferrari(model, correct_bounds = TRUE),
    beta = r2_ferrari(model),
    # all remaining families default to McFadden (#928)
    # Nagelkerke is unreliable for GLMs with non-fixed dispersion parameters
    r2_mcfadden(model)
  )
}


#' @export
r2.wbm <- function(model, tolerance = 1e-5, ...) {
  out <- r2_nakagawa(model, tolerance = tolerance)

  if (is.null(out) || is.na(out)) {
    s <- summary(model)

    r2_marginal <- s$mod_info_list$pR2_fe
    r2_conditional <- s$mod_info_list$pR2_total

    names(r2_conditional) <- "Conditional R2"
    names(r2_marginal) <- "Marginal R2"

    out <- list(
      R2_conditional = r2_conditional,
      R2_marginal = r2_marginal
    )

    attr(out, "model_type") <- "Fixed Effects"
    class(out) <- "r2_nakagawa"
  }

  out
}


#' @export
r2.sem <- function(model, ...) {
  r2_conditional <- model$r2c
  r2_marginal <- model$r2m

  names(r2_conditional) <- "Conditional R2"
  names(r2_marginal) <- "Marginal R2"

  structure(
    class = "r2_nakagawa",
    list(
      R2_conditional = r2_conditional,
      R2_marginal = r2_marginal
    )
  )
}


# Bayes R2 ------------------------

#' @export
r2.brmsfit <- function(model, ...) {
  r2_bayes(model, ...)
}

#' @export
r2.stanreg <- r2.brmsfit


#' @export
r2.BFBayesFactor <- r2.brmsfit


# Other methods ------------------------------

#' @export
r2.gamlss <- function(model, ...) {
  # summary.gamlss prints results automatically for some families
  printout <- utils::capture.output({
    s <- summary(model)
  })

  # ... but not for all families, so try safe extraction
  gamlss_r2 <- .safe(s$r.sq)

  # default to McFadden if R2 is not provided in the summary
  if (is.null(gamlss_r2)) {
    r2_mcfadden(model)
  } else {
    list(R2 = c(`Adjusted R2` = gamlss_r2))
  }
}

#' @export
r2.gam <- function(model, ...) {
  NextMethod()
}

#' @export
r2.scam <- r2.gam


#' @export
r2.betareg <- function(model, ...) {
  out <- list(R2 = c(`Pseudo R2` = model$pseudo.r.squared))
  attr(out, "model_type") <- "Beta"
  class(out) <- c("r2_generic", class(out))
  out
}


#' @export
r2.rma <- function(model, ...) {
  s <- summary(model)

  if (is.null(s$R2)) {
    return(NULL)
  }

  out <- list(R2 = s$R2 / 100)
  attr(out, "model_type") <- "Meta-Analysis"
  structure(class = "r2_generic", out)
}


#' @export
r2.feis <- function(model, ...) {
  out <- list(
    R2 = c(R2 = model$r2),
    R2_adjusted = c(`adjusted R2` = model$adj.r2)
  )

  attr(out, "model_type") <- "Fixed Effects Individual Slope"
  structure(class = "r2_generic", out)
}


#' @export
r2.fixest <- function(model, ...) {
  insight::check_if_installed("fixest")

  r2 <- fixest::r2(model)

  out_normal <- insight::compact_list(
    list(
      R2 = r2["r2"],
      R2_adjusted = r2["ar2"],
      R2_within = r2["wr2"],
      R2_within_adjusted = r2["war2"]
    ),
    remove_na = TRUE
  )

  out_pseudo <- insight::compact_list(
    list(
      R2 = r2["pr2"],
      R2_adjusted = r2["apr2"],
      R2_within = r2["wpr2"],
      R2_within_adjusted = r2["wapr2"]
    ),
    remove_na = TRUE
  )

  if (length(out_normal)) {
    out <- out_normal
  } else {
    out <- out_pseudo
  }

  attr(out, "model_type") <- "Fixed Effects"
  structure(class = "r2_generic", out)
}


#' @export
r2.fixest_multi <- function(model, ...) {
  lapply(model, r2.fixest)
}


#' @export
r2.oohbchoice <- function(model, ...) {
  NULL
}


#' @export
r2.felm <- function(model, ...) {
  model_summary <- summary(model)
  out <- list(
    R2 = c(R2 = model_summary$r2),
    R2_adjusted = c(`adjusted R2` = model_summary$r2adj)
  )

  attr(out, "model_type") <- "Fixed Effects"
  structure(class = "r2_generic", out)
}


#' @export
r2.iv_robust <- function(model, ...) {
  out <- list(
    R2 = c(R2 = model$r.squared),
    R2_adjusted = c(`adjusted R2` = model$adj.r.squared)
  )

  attr(out, "model_type") <- "Two-Stage Least Squares Instrumental-Variable"
  structure(class = "r2_generic", out)
}


#' @export
r2.ivreg <- function(model, ...) {
  model_summary <- summary(model)
  out <- list(
    R2 = c(R2 = model_summary$r.squared),
    R2_adjusted = c(`adjusted R2` = model_summary$adj.r.squared)
  )

  attr(out, "model_type") <- "Instrumental-Variable"
  structure(class = "r2_generic", out)
}


#' @export
r2.bigglm <- function(model, ...) {
  out <- list(R2_CoxSnell = summary(model)$rsq)
  names(out$R2_CoxSnell) <- "Cox & Snell's R2"
  class(out) <- c("r2_pseudo", class(out))
  out
}


#' @export
r2.biglm <- function(model, ...) {
  df.int <- as.numeric(insight::has_intercept(model))
  n <- suppressWarnings(insight::n_obs(model))

  rsq <- summary(model)$rsq
  adj.rsq <- 1 - (1 - rsq) * ((n - df.int) / model$df.resid)

  out <- list(
    R2 = rsq,
    R2_adjusted = adj.rsq
  )

  names(out$R2) <- "R2"
  names(out$R2_adjusted) <- "adjusted R2"

  attr(out, "model_type") <- "Linear"
  structure(class = "r2_generic", out)
}


#' @export
r2.lmrob <- function(model, ...) {
  model_summary <- summary(model)
  out <- list(
    R2 = c(R2 = model_summary$r.squared),
    R2_adjusted = c(`adjusted R2` = model_summary$adj.r.squared)
  )

  attr(out, "model_type") <- "Robust Linear"
  structure(class = "r2_generic", out)
}

#' @export
r2.complmrob <- r2.lmrob


#' @export
r2.mmclogit <- function(model, ...) {
  list(R2 = NA)
}


#' @export
r2.Arima <- function(model, ...) {
  if (requireNamespace("forecast", quietly = TRUE)) {
    list(
      R2 = stats::cor(stats::fitted(model), insight::get_data(model, verbose = FALSE))^2
    )
  } else {
    list(R2 = NA)
  }
}


#' @export
r2.plm <- function(model, ...) {
  model_summary <- summary(model)
  out <- list(
    R2 = c(R2 = model_summary$r.squared[1]),
    R2_adjusted = c(`adjusted R2` = model_summary$r.squared[2])
  )

  attr(out, "model_type") <- "Panel Data"
  structure(class = "r2_generic", out)
}


#' @export
r2.selection <- function(model, ...) {
  model_summary <- summary(model)
  if (is.null(model_summary$rSquared)) {
    return(NULL)
  }
  out <- list(
    R2 = c(R2 = model_summary$rSquared$R2),
    R2_adjusted = c(`adjusted R2` = model_summary$rSquared$R2adj)
  )

  attr(out, "model_type") <- "Tobit 2"
  structure(class = "r2_generic", out)
}


#' @export
r2.svyglm <- function(model, ...) {
  # `model$df.residual` is the design degrees of freedom, not n - p, and no
  # adjusted R2 is defined for design-based fits, so only R2 is returned
  rsq <- (model$null.deviance - model$deviance) / model$null.deviance

  out <- list(R2 = c(R2 = rsq))

  attr(out, "model_type") <- "Survey"
  structure(class = "r2_generic", out)
}


#' @export
r2.vglm <- function(model, ...) {
  out <- list(R2_McKelvey = r2_mckelvey(model))
  names(out$R2_McKelvey) <- "McKelvey's R2"
  class(out) <- c("r2_pseudo", class(out))
  out
}

#' @export
r2.vgam <- r2.vglm


#' @export
r2.DirichletRegModel <- function(model, method = c("spearman", "pearson"), ...) {
  method <- match.arg(method)
  # squared correlation between the observed and the fitted proportions of each
  # category (Riera et al., 2025), averaged across categories
  observed <- unclass(model$Y)[, seq_len(ncol(model$Y)), drop = FALSE]
  fitted_values <- stats::fitted(model)
  r2_categories <- vapply(
    seq_len(ncol(observed)),
    function(i) stats::cor(observed[, i], fitted_values[, i], method = method)^2,
    numeric(1)
  )
  names(r2_categories) <- colnames(observed)
  out <- list(
    R2 = c(`Dirichlet R2` = mean(r2_categories)),
    R2_categories = r2_categories
  )
  attr(out, "model_type") <- "Dirichlet"
  structure(class = "r2_generic", out)
}


# helper -------------------

.check_r2_ci_args <- function(
  ci = NULL,
  ci_method = "bootstrap",
  valid_ci_method = NULL,
  verbose = TRUE
) {
  if (
    !is.null(ci) &&
      !is.na(ci) &&
      !is.null(valid_ci_method) &&
      !ci_method %in% valid_ci_method
  ) {
    if (verbose) {
      insight::format_warning(
        paste0(
          "Method `",
          ci_method,
          "` to compute confidence intervals for R2 not supported."
        )
      )
    }
    return(NULL)
  }
  ci
}


.r2_lm_manual <- function(model) {
  w <- insight::get_weights(model, verbose = FALSE)
  r <- stats::residuals(model)
  f <- stats::fitted(model)
  n <- length(r)
  rdf <- .safe(stats::df.residual(model))
  df_int <- .safe(as.numeric(insight::has_intercept(model)))

  if (insight::has_intercept(model)) {
    if (is.null(w)) {
      mss <- sum((f - mean(f))^2)
    } else {
      m <- sum(w * f / sum(w))
      mss <- sum(w * (f - m)^2)
    }
  } else if (is.null(w)) {
    mss <- sum(f^2)
  } else {
    mss <- sum(w * f^2)
  }
  if (is.null(w)) {
    rss <- sum(r^2)
  } else {
    rss <- sum(w * r^2)
  }
  r_squared <- mss / (mss + rss)
  if (is.null(df_int) || is.null(rdf)) {
    adj_r2 <- NULL
  } else {
    adj_r2 <- 1 - (1 - r_squared) * ((n - df_int) / rdf)
  }
  out <- list(R2 = r_squared, R2_adjusted = adj_r2)

  names(out$R2) <- "R2"
  names(out$R2_adjusted) <- "adjusted R2"
  attr(out, "model_type") <- "Linear"
  structure(class = "r2_generic", out)
}


# adjusted R2 estimators -------------

.r2_adjust_types <- c(
  "traditional", "fisher", "ezekiel", "olkin-pratt", "pratt", "population",
  "pratt-positive", "cross-validity", "browne"
)

.check_r2_adjust <- function(adjust) {
  adjust <- tolower(adjust[1])
  if (!adjust %in% .r2_adjust_types) {
    insight::format_error(paste0(
      "`adjust` must be one of ",
      toString(paste0("\"", .r2_adjust_types, "\"")), "."
    ))
  }
  switch(adjust,
    fisher = ,
    ezekiel = "traditional",
    `pratt-positive` = "population",
    browne = "cross-validity",
    adjust
  )
}


# Gauss hypergeometric function 2F1(1, 1; c; z) for 0 <= z < 1 and c > 1
.hyper2f1_11 <- function(c, z, tol = 1e-12, max_iter = 1e6) {
  term <- 1
  total <- 1
  k <- 0
  while (abs(term) > tol * abs(total) && k < max_iter) {
    k <- k + 1
    # ratio of consecutive terms: k! / (c)_k * z^k
    term <- term * k * z / (c + k - 1)
    total <- total + term
  }
  total
}


# adjusted R2 following Shieh (2008). `n` observations, `p` predictors.
.r2_adjust <- function(rsq, n, p, type = "traditional") {
  if (type == "traditional") {
    return(1 - (1 - rsq) * (n - 1) / (n - p - 1))
  }
  if (is.null(p) || n - p - 1 <= 0) {
    return(NA_real_)
  }
  if (type == "olkin-pratt") {
    hyper <- .hyper2f1_11((n - p + 1) / 2, 1 - rsq)
    return(1 - (n - 3) / (n - p - 1) * (1 - rsq) * hyper)
  }
  pratt <- 1 - (n - 3) / (n - p - 1) * (1 - rsq) *
    (1 + 2 * (1 - rsq) / (n - p - 2.3))
  if (type == "pratt") {
    return(pratt)
  }
  r2_pop <- max(pratt, 0)
  if (type == "population") {
    return(r2_pop)
  }
  # cross-validity (Browne), based on the positive-part Pratt estimator
  r4_browne <- r2_pop^2 - 2 * p * (1 - r2_pop)^2 / ((n - 1) * (n - p - 1))
  max(((n - p - 3) * r4_browne + r2_pop) / ((n - 2 * p - 2) * r2_pop + p), 0)
}
