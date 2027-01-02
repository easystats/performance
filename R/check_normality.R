#' @title Check model for (non-)normality of residuals.
#' @name check_normality
#'
#' @description Check model for (non-)normality of residuals.
#'
#' @param x A model object.
#' @param effects Should normality for residuals (`"fixed"`) or random
#'   effects (`"random"`) be tested? Only applies to mixed-effects models and
#'   to ANOVAs from package *afex* with within-subjects factors. For the latter,
#'   the random deviations are the residuals of the error strata of the
#'   underlying `aov()` fit, which requires `include_aov = TRUE` when fitting
#'   the model. Each stratum (like `id`, `id:phase`) is tested separately.
#'   Random effects of Bayesian models are not supported. May be abbreviated.
#' @param ... Currently not used.
#'
#' @return The p-value of the test statistics. A p-value < 0.05 indicates a
#'   significant deviation from normal distribution. When a test is performed,
#'   the `statistic` attribute contains the test statistic for each p-value.
#'   For regression models (with `effects = "fixed"`), the `qq` attribute
#'   contains the data for the Q-Q plot, the same data that [`check_model()`]
#'   uses with `residual_type = "normal"`: the sorted residuals (`y`) and their
#'   theoretical quantiles (`x`). Its `qq_type` attribute is `"normal"` for
#'   signed residuals against normal quantiles, or `"halfnormal"` for absolute
#'   deviance residuals against half-normal quantiles.
#'
#' @note For mixed-effects models, studentized residuals, and *not*
#' standardized residuals, are used for the test. There is also a
#' [`plot()`-method](https://easystats.github.io/see/articles/performance.html)
#'  implemented in the [**see**-package](https://easystats.github.io/see/).
#'
#' @seealso [`see::plot.see_check_normality()`] for options to customize the plot.
#'
#' @details `check_normality()` calls `stats::shapiro.test` and checks the
#' standardized residuals (or studentized residuals for mixed models) for
#' normal distribution. Note that this formal test almost always yields
#' significant results for the distribution of residuals and visual inspection
#' (e.g. Q-Q plots) are preferable. For generalized linear models, no formal
#' statistical test is carried out. Rather, there's only a `plot()` method for
#' GLMs. For Gaussian models, the Q-Q plot data are signed residuals against
#' normal quantiles. For other families, they are the absolute values of the
#' (standardized, where available) deviance residuals against half-normal
#' quantiles (in line with changes in `plot.lm()` for R 4.3+).
#'
#' @examplesIf insight::check_if_installed("see", minimum_version = "0.9.1", quietly = TRUE)
#' m <<- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
#' check_normality(m)
#'
#' # plot results
#' x <- check_normality(m)
#' plot(x)
#'
#' \donttest{
#' # QQ-plot
#' plot(check_normality(m), type = "qq")
#'
#' # PP-plot
#' plot(check_normality(m), type = "pp")
#' }
#' @export
check_normality <- function(x, ...) {
  UseMethod("check_normality")
}


# default -------------------------

#' @export
check_normality.default <- function(x, ...) {
  .is_model_valid(x)

  if (!insight::model_info(x)$is_linear) {
    insight::format_alert(
      "Checking normality of residuals is only appropriate for linear models.",
      "Instead, please use `simulate_residuals()` and `check_residuals()` to test whether quantile residuals follow a uniform distribution." # nolint
    )
    return(NULL)
  }

  # check for normality of residuals
  p.val <- .check_normality(stats::rstandard(x), x)

  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  attr(p.val, "effects") <- "fixed"
  attr(p.val, "qq") <- .normality_qq_data(x)
  class(p.val) <- unique(c("check_normality", "see_check_normality", class(p.val)))

  p.val
}

# PCA / FA ---------------

#' @export
check_normality.parameters_efa <- function(x, ...) {
  # check for normality of residuals
  p.val <- .check_normality(insight::get_residuals(x), x)

  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  attr(p.val, "effects") <- "fixed"
  attr(p.val, "is_fa") <- TRUE
  class(p.val) <- unique(c("check_normality", "see_check_normality", class(p.val)))

  p.val
}

#' @export
check_normality.fa <- check_normality.parameters_efa

#' @export
check_normality.principal <- check_normality.parameters_efa

#' @export
check_normality.omega <- check_normality.parameters_efa

#' @export
check_normality.item_omega <- function(x, ...) {
  model <- attributes(x)$model
  check_normality(model, ...)
}


# glm ---------------

#' @export
check_normality.glm <- function(x, ...) {
  out <- 1
  attr(out, "data") <- x
  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  attr(out, "effects") <- "fixed"
  attr(out, "model_info") <- insight::model_info(x)
  attr(out, "qq") <- .normality_qq_data(x, attr(out, "model_info"))
  class(out) <- unique(c("check_normality", "see_check_normality", class(out)))

  insight::format_alert(
    "Generalized linear model residuals are not expected to follow a normal distribution.",
    "Instead, please use `simulate_residuals()` and `check_residuals()` to test whether quantile residuals follow a uniform distribution." # nolint
  )
  invisible(out)
}

# simulated residuals ----------

#' @export
check_normality.performance_simres <- function(x, ...) {
  # check for normality of residuals
  res <- stats::residuals(x, quantile_function = stats::qnorm)
  p.val <- .check_normality(res[!is.infinite(res) & !is.na(res)], x)

  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  attr(p.val, "effects") <- "fixed"
  class(p.val) <- unique(c("check_normality", "see_check_normality", class(p.val)))

  p.val
}


# numeric -------------------

#' @export
check_normality.numeric <- function(x, ...) {
  # check for normality of residuals
  p.val <- .check_normality(x, NULL, type = "raw")

  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- insight::safe_deparse(substitute(x))
  attr(p.val, "effects") <- "fixed"
  class(p.val) <- unique(c(
    "check_normality",
    "see_check_normality",
    "check_normality_numeric",
    class(p.val)
  ))

  p.val
}


# methods ----------------------

#' @importFrom stats residuals
#' @export
residuals.check_normality_numeric <- function(object, ...) {
  attr(object, "data")
}


#' @importFrom stats rstudent
#' @export
rstudent.check_normality_numeric <- function(model, ...) {
  attr(model, "data")
}


#' @export
plot.check_normality <- function(x, ...) {
  insight::check_if_installed("see", "for residual plots")
  NextMethod()
}


#' @export
print.check_normality <- function(x, ...) {
  pstring <- insight::format_p(x)
  type <- attributes(x)$type

  if (identical(attributes(x)$effects, "random")) {
    re_groups <- attributes(x)$re_groups
    for (i in seq_along(x)) {
      if (x[i] < 0.05) {
        insight::print_color(
          sprintf(
            "Warning: Non-normality for random effects '%s' detected (%s).\n",
            re_groups[i],
            pstring[i]
          ),
          "red"
        )
      } else {
        insight::print_color(
          sprintf(
            "OK: Random effects '%s' appear as normally distributed (%s).\n",
            re_groups[i],
            pstring[i]
          ),
          "green"
        )
      }
    }
  } else {
    if (length(x) > 1 && "units" %in% names(attributes(x))) {
      type <- attributes(x)$units
    }
    for (i in seq_along(x)) {
      if (x[i] < 0.05) {
        insight::print_color(
          sprintf("Warning: Non-normality of %s detected (%s).\n", type[i], pstring[i]),
          "red"
        )
      } else {
        insight::print_color(
          sprintf("OK: %s appear as normally distributed (%s).\n", type[i], pstring[i]),
          "green"
        )
      }
    }
  }

  # add FA / PCA information
  if (isTRUE(attributes(x)$is_fa)) {
    res <- insight::get_residuals(attributes(x)$data)
    lge_resid_tot <- sum(abs(res) > 0.05)
    lge_resid_pct <- lge_resid_tot / length(res)
    cat(paste0(
      "\nAbsolute residuals > 0.05 = ",
      lge_resid_tot,
      " (",
      insight::format_percent(lge_resid_pct),
      ")\n"
    ))
  }

  invisible(x)
}


# other classes --------------------

# mixed models ---------------------

#' @rdname check_normality
#' @export
check_normality.merMod <- function(x, effects = "fixed", ...) {
  # args
  effects <- insight::validate_argument(effects, c("fixed", "random"))
  info <- insight::model_info(x)

  # valid model?
  if (!info$is_linear && effects == "fixed") {
    insight::format_alert(
      "Checking normality of residuals is only appropriate for linear models.",
      "Instead, please use `simulate_residuals()` and `check_residuals()` to test whether quantile residuals follow a uniform distribution." # nolint
    )
    return(NULL)
  }

  if (effects == "random") {
    insight::check_if_installed("lme4")

    re <- tryCatch(
      {
        if (inherits(x, "glmmTMB")) {
          var_attr <- "condVar"
          .collapse_cond(lme4::ranef(x, condVar = TRUE))
        } else {
          var_attr <- "postVar"
          lme4::ranef(x, condVar = TRUE)
        }
      },
      error = function(e) {
        NULL
      }
    )

    p.val <- statistics <- re_groups <- NULL

    if (!is.null(re)) {
      for (i in names(re)) {
        for (j in colnames(re[[i]])) {
          re_groups <- c(re_groups, paste0(i, ": ", j))
          test <- .check_normality(re[[i]][[j]], x, "random effects")
          p.val <- c(p.val, test)
          statistics <- c(statistics, attr(test, "statistic"))
        }
      }
      attr(p.val, "re_qq") <- .model_diagnostic_ranef_qq(
        x,
        level = 0.95,
        model_info = info
      )
      attr(p.val, "type") <- "random effects"
      attr(p.val, "re_groups") <- re_groups
      attr(p.val, "statistic") <- statistics
    }
  } else if (inherits(x, "glmmTMB")) {
    p.val <- .check_normality(stats::residuals(x, type = "deviance"), x)
  } else {
    # check for normality of residuals
    p.val <- .check_normality(stats::rstudent(x), x)
  }

  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  attr(p.val, "effects") <- effects
  if (effects == "fixed") {
    attr(p.val, "qq") <- .normality_qq_data(x, info)
  }
  class(p.val) <- unique(c("check_normality", "see_check_normality", class(p.val)))

  p.val
}


#' @export
check_normality.glmmTMB <- check_normality.merMod


#' @export
check_normality.lmerModLmerTest <- check_normality.merMod


#' @export
check_normality.stanreg <- function(x, effects = "fixed", ...) {
  effects <- insight::validate_argument(effects, c("fixed", "random"))

  if (effects == "random") {
    insight::format_alert(
      "Checking normality of random effects is not supported for Bayesian models.",
      "Instead, please use `bayestestR::bayesian_as_frequentist()` to refit the model, and check the random effects of the refitted model." # nolint
    )
    return(NULL)
  }

  if (!insight::model_info(x, verbose = FALSE)$is_linear) {
    insight::format_alert(
      "Checking normality of residuals is only appropriate for linear models.",
      "Instead, please use `simulate_residuals()` and `check_residuals()` to test whether quantile residuals follow a uniform distribution." # nolint
    )
    return(NULL)
  }

  p.val <- .check_normality(.residuals_stan(x), x)
  # the test is not available, e.g. for constant residuals
  if (is.null(p.val)) {
    return(NULL)
  }

  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  attr(p.val, "effects") <- "fixed"
  attr(p.val, "qq") <- .normality_qq_data(x)
  class(p.val) <- unique(c("check_normality", "see_check_normality", class(p.val)))

  p.val
}


#' @export
check_normality.brmsfit <- check_normality.stanreg


#' @export
check_normality.afex_aov <- function(x, effects = "fixed", ...) {
  effects <- insight::validate_argument(effects, c("fixed", "random"))

  if (effects == "random") {
    p.val <- .check_normality_afex_random(x)
    if (is.null(p.val)) {
      return(NULL)
    }
  } else {
    r <- suppressMessages(stats::residuals(x, append = FALSE))
    p.val <- .check_normality(r, x)
  }

  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  attr(p.val, "effects") <- effects
  if (effects == "fixed") {
    attr(p.val, "qq") <- .normality_qq_data(x)
  }
  class(p.val) <- unique(c("check_normality", "see_check_normality", class(p.val)))

  invisible(p.val)
}


#' @export
check_normality.BFBayesFactor <- function(x, ...) {
  r <- suppressMessages(stats::residuals(x, append = FALSE))
  p.val <- .check_normality(r, x)

  attr(p.val, "data") <- x
  attr(p.val, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  attr(p.val, "qq") <- .normality_qq_data(x)
  class(p.val) <- unique(c("check_normality", "see_check_normality", class(p.val)))

  invisible(p.val)
}


# The random deviations of an ANOVA with within-subjects factors are the
# residuals of the error strata ("id", "id:phase", ...) of the underlying
# `aov()` fit. Each stratum holds one deviation per level combination of the
# grouping variables in its name. Test them separately by stratum.
.check_normality_afex_random <- function(x) {
  aov_fit <- x$aov
  if (!inherits(aov_fit, "aovlist")) {
    insight::format_alert(
      paste(
        "Random deviations are only available for ANOVAs with within-subjects factors,",
        "fitted with `include_aov = TRUE`. Refit the model with `afex::aov_car()`,",
        "`afex::aov_ez()`, or `afex::aov_4()` and `include_aov = TRUE`."
      )
    )
    return(NULL)
  }

  long_data <- x$data$long
  strata <- stats::proj(aov_fit)
  strata <- strata[vapply(strata, function(i) "Residuals" %in% colnames(i), logical(1))]

  p.val <- statistics <- re_groups <- NULL
  for (i in names(strata)) {
    # one deviation per level combination of the variables in the stratum name
    groups <- long_data[intersect(
      strsplit(i, ":", fixed = TRUE)[[1]],
      colnames(long_data)
    )]
    first_row <- !duplicated(groups)
    test <- .check_normality(strata[[i]][first_row, "Residuals"], x, "random effects")
    if (!is.null(test)) {
      re_groups <- c(re_groups, i)
      p.val <- c(p.val, test)
      statistics <- c(statistics, attr(test, "statistic"))
    }
  }

  if (is.null(p.val)) {
    return(NULL)
  }

  attr(p.val, "type") <- "random effects"
  attr(p.val, "re_groups") <- re_groups
  attr(p.val, "statistic") <- statistics
  p.val
}


# helper ---------------------

# Residuals of Bayesian models. `residuals()` returns a matrix with intervals for
# brms models. They use expected predictions, so the residuals do not depend on
# the random seed.
.residuals_stan <- function(model) {
  if (inherits(model, "brmsfit")) {
    res <- insight::get_residuals(model, method = "posterior_epred", verbose = FALSE)
  } else {
    res <- insight::get_residuals(model, verbose = FALSE)
  }
  as.vector(res)
}

# Data for the Q-Q plot, the same as in `check_model()`: signed residuals
# against normal quantiles for linear models, or absolute deviance residuals
# against half-normal quantiles for other GLMs (see `attr(, "qq_type")`).
# NULL if the residuals cannot be extracted.
.normality_qq_data <- function(model, model_info = NULL) {
  if (is.null(model_info)) {
    model_info <- .safe(insight::model_info(model, verbose = FALSE))
  }
  .safe(suppressMessages(suppressWarnings(
    .model_diagnostic_qq(model, model_info = model_info, verbose = FALSE)
  )))
}

.check_normality <- function(x, model, type = "residuals") {
  ts_result <- .safe({
    if (length(x) >= 5000) {
      # we compare two normal distributions with same center and scale
      suppressWarnings(stats::ks.test(
        x,
        y = "pnorm",
        alternative = "two.sided",
        mean = mean(x, na.rm = TRUE),
        sd = stats::sd(x, na.rm = TRUE)
      ))
    } else {
      stats::shapiro.test(x)
    }
  })

  if (is.null(ts_result)) {
    insight::print_color(
      sprintf(
        "`check_normality()` does not support models of class `%s`.\n",
        class(model)[1]
      ),
      "red"
    )
    return(NULL)
  }

  out <- ts_result$p.value
  attr(out, "statistic") <- ts_result$statistic
  attr(out, "type") <- type

  out
}
