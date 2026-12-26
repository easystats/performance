#' @title Visual check of model assumptions
#' @name check_model
#'
#' @description
#' Visual check of various model assumptions (normality of residuals, normality
#' of random effects, linear relationship, homogeneity of variance,
#' multicollinearity).
#'
#' If `check_model()` doesn't work as expected, try setting `verbose = TRUE` to
#' get hints about possible problems.
#'
#' @param model A model object.
#' @param size_dot,size_line Size of line and dot-geoms.
#' @param base_size,size_title,size_axis_title Base font size for axis and plot titles.
#' @param panel Logical, if `TRUE`, plots are arranged as panels; else,
#' single plots for each diagnostic are returned.
#' @param check Character vector, indicating which checks for should be performed
#' and plotted. May be one or more of `"all"`, `"vif"`, `"qq"`, `"normality"`,
#' `"linearity"`, `"ncv"`, `"homogeneity"`, `"outliers"`, `"reqq"`, `"pp_check"`,
#' `"binned_residuals"` or `"overdispersion"`. Note that not all check apply
#' to all type of models (see 'Details'). `"reqq"` is a QQ-plot for random
#' effects and only available for mixed models. `"linearity"` and `"ncv"`
#' select the same residuals-versus-fitted plot. `"homogeneity"` selects a
#' separate scale-location plot, which is not available for binomial models
#' with a binary outcome. By default, all possible checks are performed and
#' plotted.
#' @param alpha,alpha_dot The alpha level of the confidence bands and dot-geoms.
#' Scalar from 0 to 1.
#' @param colors Character vector with color codes (hex-format). Must be of
#' length 3. First color is usually used for reference lines, second color
#' for dots, and third color for outliers or extreme values.
#' @param theme A ggplot2-theme function, e.g. `theme = see::theme_lucid()` or
#' `theme = ggplot2::theme_dark()`.
#' @param detrend Logical. Should Q-Q/P-P plots be detrended? Defaults to
#' `TRUE` for linear models or when `residual_type = "normal"`. Defaults to
#' `FALSE` for QQ plots based on simulated residuals (i.e. when
#' `residual_type = "simulated"`).
#' @param residual_type Character, indicating the type of residuals to be used
#' for QQ-plots and overdispersion tests. For non-Gaussian models, the default
#' is `"simulated"`, which uses simulated residuals. These are based on
#' [`simulate_residuals()`] and thus uses the **DHARMa** package to return
#' randomized quantile residuals. For Gaussian models, the default is
#' `"normal"`, which uses the default residuals from the model. Setting
#' `residual_type = "normal"` for non-Gaussian models will use a half-normal Q-Q
#' plot of the absolute value of the standardized deviance residuals. If
#' simulation fails when `residual_type` is omitted, `check_model()` uses the
#' model residuals for the Q-Q plot when possible.
#' @param show_dots Logical, if `TRUE`, will show data points in the plot. Set
#' to `FALSE` for models with many observations, if generating the plot is too
#' time-consuming. By default, `show_dots = NULL`. In this case `check_model()`
#' tries to guess whether performance will be poor due to a very large model
#' and thus automatically shows or hides dots.
#' @param show_ci Logical, if `TRUE`, confidence intervals in plots are shown.
#' For models with only categorical predictors, confidence intervals are not shown
#' by default, because in this case, these are usually on very large scales.
#' @param show_smooth Logical, if `FALSE`, the Linearity and Homogeneity of
#' Variance panels draw neither the LOESS smoother nor the cell means, and the
#' Influential Observations panel draws no LOESS smoother. This needs **see**
#' newer than 0.14.2. Older versions ignore the setting.
#' @param maximum_dots Limits the number of data points for models with many
#' observations, to reduce the time for rendering the plot. Defaults to a
#' maximum of 2000 data points to render
#' @param ppc_range An integer vector of length two specifying the x-axis limits
#' for the posterior predictive checks plot. Use this to zoom in on a specific
#' region of interest, especially if the response variable has a large range.
#' @param verbose If `FALSE` (default), suppress most warning messages.
#' @param ... Arguments passed down to the individual check functions, especially
#' to `check_predictions()` and `binned_residuals()`.
#' @param x Deprecated, please use `model` instead.
#'
#' @inheritParams check_predictions
#'
#' @seealso See documentation of [`see::plot.see_check_model()`] for available
#' arguments to change the plot appearance.
#'
#' @return The data frame that is used for plotting.
#'
#' @note This function just prepares the data for plotting. To create the plots,
#' **see** needs to be installed. Furthermore, this function suppresses
#' all possible warnings. In case you observe suspicious plots, please refer
#' to the dedicated functions (like `check_collinearity()`,
#' `check_normality()` etc.) to get informative messages and warnings.
#'
#' @details For Bayesian models from packages **rstanarm** or **brms**,
#' models will be "converted" to their frequentist counterpart, using
#' [`bayestestR::bayesian_as_frequentist`](https://easystats.github.io/bayestestR/reference/convert_bayesian_as_frequentist.html).
#' If this conversion fails for a **brms** model, `check_model()` returns only
#' the checks that work on the Bayesian model itself: the posterior predictive
#' check (`"pp_check"`), the check for multicollinearity (`"vif"`), and the
#' check for outliers (`"outliers"`, based on Pareto k values). A message
#' then lists the panels of the requested checks that were skipped (for
#' example, `NORM` for `"normality"`) and the reason why the conversion failed.
#' If none of the requested checks can be computed, `check_model()` gives an
#' error. For multivariate **brms** models (models with more than one
#' response), use the `response` argument to name one response, for example
#' `check_model(model, response = "y1")`. Only this response is checked. If
#' `response` is missing or does not name one response, `check_model()` gives
#' an error that lists the names of the responses. A more advanced model-check for
#' Bayesian models will be implemented at a later stage.
#'
#' See also the related [vignette](https://easystats.github.io/performance/articles/check_model.html).
#'
#' If you encounter problems with creating the plots, please see section
#' *Troubleshooting*.
#'
#' @section Posterior Predictive Checks:
#' Posterior predictive checks can be used to look for systematic discrepancies
#' between real and simulated data. It helps to see whether the type of model
#' (distributional family) fits well to the data. See [`check_predictions()`]
#' for further details.
#'
#' @section Linearity Assumption:
#' The **Linearity** plot shows residuals against fitted values. A curved
#' trend in the residuals may indicate that the model misses a non-linear
#' relationship. A change in the vertical spread may indicate non-constant
#' variance (heteroscedasticity), which is why `"ncv"` also selects this plot.
#' Use `"homogeneity"` to inspect the spread with a separate scale-location
#' plot. See [`check_heteroscedasticity()`] for further details.
#'
#' **Some caution is needed** when interpreting these plots. Although these
#' plots are helpful to check model assumptions, they do not necessarily indicate
#' so-called "lack of fit", e.g. missed non-linear relationships or interactions.
#' Thus, it is always recommended to also look at
#' [effect plots, including partial residuals](https://strengejacke.github.io/ggeffects/articles/introduction_partial_residuals.html).
#'
#' @section Homogeneity of Variance:
#' This plot checks the assumption of equal variance (homoscedasticity). The
#' desired pattern would be that dots spread equally above and below a straight,
#' horizontal line and show no apparent deviation. For binomial models with a
#' binary outcome, this plot is not shown, because its reference line is not
#' expected to be flat even when the model fits well; use the binned residuals
#' plot instead.
#'
#' @section Influential Observations:
#' This plot is used to identify influential observations. If any points in this
#' plot fall outside of Cook’s distance (the dashed lines) then it is considered
#' an influential observation. See [`check_outliers()`] for further details.
#' For models from package *glmmTMB*, this plot uses a one-step approximation
#' of Cook's distance from the hat values, while [`check_outliers()`] computes
#' Cook's distance by refitting the model without each observation.
#'
#' @section Multicollinearity:
#' This plot checks for potential collinearity among predictors. In a nutshell,
#' multicollinearity means that once you know the effect of one predictor, the
#' value of knowing the other predictor is rather low. Multicollinearity might
#' arise when a third, unobserved variable has a causal effect on each of the
#' two predictors that are associated with the outcome. In such cases, the actual
#' relationship that matters would be the association between the unobserved
#' variable and the outcome. See [`check_collinearity()`] for further details.
#'
#' @section Normality of Residuals:
#' This plot is used to determine if the residuals of the regression model are
#' normally distributed. Usually, dots should fall along the line. If there is
#' some deviation (mostly at the tails), this indicates that the model doesn't
#' predict the outcome well for that range that shows larger deviations from
#' the line. For generalized linear models and when `residual_type = "normal"`,
#' a half-normal Q-Q plot of the absolute value of the standardized deviance
#' residuals is shown, however, the interpretation of the plot remains the same.
#' See [`check_normality()`] for further details. Usually, for generalized linear
#' (mixed) models, a test comparing simulated quantile residuals against the
#' uniform distribution is conducted (see next section).
#'
#' @section Distribution of Simulated Quantile Residuals:
#' Fore non-Gaussian models, when `residual_type = "simulated"` (the default
#' for generalized linear (mixed) models), residuals are not expected to be
#' normally distributed. In this case, we generate simulated quantile residuals
#' to compare whether observed response values deviate from model expectations.
#' Simulated quantile residuals are generated by simulating a series of
#' values from a fitted model for each case, comparing the observed response
#' values to these simulations, and computing the empirical quantile of the
#' observed value in the distribution of simulated values. When the model is
#' correctly-specified, these quantile residuals will follow a *uniform* (flat)
#' distribution. The Q-Q plot compares the simulated quantile residuals against
#' a uniform distribution.  The plot is interpreted in the same way as for
#' a normal-distribution Q-Q plot in linear regression.
#' See [`simulate_residuals()`] and [`check_residuals()`] for further details.
#'
#' @section Overdispersion:
#' For count models, an *overdispersion plot* is shown. Overdispersion occurs
#' when the observed variance is higher than the variance of a theoretical model.
#' For Poisson models, variance increases with the mean and, therefore, variance
#' usually (roughly) equals the mean value. If the variance is much higher,
#' the data are "overdispersed". See [`check_overdispersion()`] for further
#' details.
#'
#' @section Binned Residuals:
#' For models from binomial families, a *binned residuals plot* is shown.
#' Binned residual plots are achieved by cutting the the data into bins and then
#' plotting the average residual versus the average fitted value for each bin.
#' If the model were true, one would expect about 95% of the residuals to fall
#' inside the error bounds. See [`binned_residuals()`] for further details.
#'
#' @section Residuals for (Generalized) Linear Models:
#' Plots that check the homogeneity of variance use the square root of the
#' absolute simulated quantile residuals, transformed to the normal scale, for
#' non-Gaussian models when `residual_type = "simulated"`. They use
#' standardized Pearson's residuals for generalized linear models when
#' `residual_type = "normal"`, and standardized residuals for linear models.
#' The plots for the normality of residuals (with overlayed
#' normal curve) and for the linearity assumption use the default residuals
#' for `lm` and `glm` (which are deviance residuals for `glm`). The Q-Q plots
#' use simulated quantile residuals (see [`simulate_residuals()`]) for
#' non-Gaussian models and standardized residuals for linear models.
#'
#' @section Meta-analysis Models:
#' For models of class `rma.uni` from package *metafor*, `check_model()` shows
#' the Q-Q plot and the normal curve of the standardized residuals from
#' `rstandard()`, the influential observations plot with the hat values from
#' `hatvalues()` and Cook's distances from `cooks.distance()`, and, for models
#' with at least two moderators, the variance inflation factors from `vif()`.
#' Observations are flagged as influential when the chi-squared probability of
#' Cook's distance, with degrees of freedom equal to the number of coefficients,
#' is above 0.5, the rule that `influence()` uses. The sampling variances of the
#' studies are known, so the checks of homogeneity of variance, linearity, and
#' posterior predictive checks are not shown.
#'
#' @section Troubleshooting:
#' For models with many observations, or for more complex models in general,
#' generating the plot might become very slow. One reason might be that the
#' underlying graphic engine becomes slow for plotting many data points. In
#' such cases, setting the argument `show_dots = FALSE` might help. Furthermore,
#' look at the `check` argument and see if some of the model checks could be
#' skipped, which also increases performance.
#'
#' If `check_model()` doesn't work as expected, try setting `verbose = TRUE` to
#' get hints about possible problems.
#'
#' If your plots are not rendering correctly in your IDE or you receive an error
#' stating that the viewport is too small, try the following steps to resolve
#' the issue:
#'
#' - *Enlarge the plotting window:* The most common cause is that the plotting
#'   pane is simply too small. If you are using RStudio, click and drag the
#'   edges of the 'Plots' pane to increase its dimensions, then try plotting
#'   again.
#' - *Reset your IDE zoom settings:* If resizing the window doesn't help, your
#'   IDE's zoom level might be causing scaling issues. In RStudio, navigate to
#'   the menu bar and select *View > Actual Size* to reset the zoom. If you are
#'   using a different IDE, look for a similar zoom reset option.
#' - *Adjust Windows display scaling:* On Windows, system-wide display scaling can
#'   sometimes interfere with graphical outputs in R. You can adjust this in
#'   your system settings: Go to *Start > Settings > System > Display* and locate
#'   the `"Scale and layout"` section. Try reducing the scaling percentage (e.g.,
#'   to 100%) and restart your IDE.
#' - *Decrease the base font size:* As a code-level workaround, you can reduce the
#'   base font size of your plots to help them fit into smaller viewports. If
#'   you are using **ggplot2**, load the library and adjust your theme before
#'   plotting. For example: `theme_set(theme_classic(base_size = 6))`.
#' - *Update relevant packages:* Ensure your graphics and layout packages are up
#'   to date. You can update your packages (paying special attention to
#'   **ggplot2**, **patchwork** and **qqplotr**) by running
#'   `update.packages(ask = FALSE)`.
#' - *Update relevant software:* Finally, ensure your R version, and the IDE
#'   you use, are up to date. Running the most recent versions of R and, e.g.,
#'   RStudio or Positron can resolve any remaining issues.
#' - *Plot single panels:* If none of the solutions above work, generate
#'   individual plots for each check using the `panel` argument:
#'   `plot(check_model(model, panel = FALSE))`
#' - *Save plot as file:* Instead of rendering plots interactively,
#'   you can save them directly to a file, for example:
#'   ```r
#'   pdf("myfile.pdf", width = 12, height = 16, pointsize = 20)
#'   check_model(model)
#'   dev.off()
#'   ```
#'
#' @family functions to check model assumptions and and assess model quality
#'
#' @examplesIf require("lme4") && FALSE
#' \donttest{
#' m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
#' check_model(m)
#'
#' data(sleepstudy, package = "lme4")
#' m <- lme4::lmer(Reaction ~ Days + (Days | Subject), sleepstudy)
#' check_model(m, panel = FALSE)
#' }
#' @export
check_model <- function(model = NULL, ...) {
  UseMethod("check_model")
}


# default ----------------------------

#' @rdname check_model
#' @export
check_model.default <- function(
  model = NULL,
  panel = TRUE,
  check = "all",
  detrend = TRUE,
  bandwidth = "nrd",
  type = "density",
  residual_type = NULL,
  show_dots = NULL,
  show_ci = NULL,
  maximum_dots = 2000,
  size_dot = 2,
  size_line = 0.8,
  size_title = 12,
  size_axis_title = base_size,
  base_size = 10,
  alpha = 0.2,
  alpha_dot = 0.8,
  ppc_range = NULL,
  colors = c("#3aaf85", "#1b6ca8", "#cd201f"),
  theme = see::theme_lucid(),
  verbose = FALSE,
  x = NULL,
  show_smooth = TRUE,
  ...
) {
  ## TODO remove deprecation warning later
  if (!is.null(x) && is.null(model)) {
    insight::format_warning(
      "Argument `x` is deprecated; please use `model` instead."
    )
    model <- x
  }

  .check_show_smooth(show_smooth)

  # check model formula
  if (verbose) {
    insight::formula_ok(model)
  }

  minfo <- insight::model_info(model, verbose = FALSE)

  default_residual_type <- is.null(residual_type)
  if (default_residual_type) {
    residual_type <- ifelse(minfo$is_linear && !minfo$is_gam, "normal", "simulated")
  } else {
    insight::validate_argument(residual_type, c("normal", "simulated"))
  }

  # catch models/families not supported by DHARMa - we need to add more
  # exceptions here as they appear, but for now, `check_model()` also
  # automatically falls back to normal Q-Q plot for all models not supported
  # by DHARMa
  if (
    minfo$family %in%
      c("quasipoisson", "quasibinomial") ||
      !requireNamespace("DHARMa", quietly = TRUE)
  ) {
    residual_type <- "normal"
  }

  # set default for detrend; methods that call `check_model()` on another
  # model pass `detrend = NULL` when the user gave no `detrend`
  default_detrend <- missing(detrend) || is.null(detrend)
  if (default_detrend) {
    detrend <- residual_type == "normal"
  }

  assumptions_data <- tryCatch(
    if (minfo$is_bayesian) {
      suppressWarnings(.check_assumptions_stan(model, ...))
    } else if (inherits(model, "rma.uni")) {
      suppressWarnings(.check_assumptions_rma(model, minfo, check, verbose))
    } else if (minfo$is_linear) {
      suppressWarnings(.check_assumptions_linear(
        model,
        minfo,
        check,
        residual_type,
        verbose,
        ...
      ))
    } else {
      suppressWarnings(.check_assumptions_glm(
        model,
        minfo,
        check,
        residual_type,
        verbose,
        ...
      ))
    },
    error = function(e) {
      e
    }
  )

  if (inherits(assumptions_data, c("error", "simpleError"))) {
    pattern <- "(\n|\\s{2,})"
    replacement <- " "
    cleaned_string <- gsub(pattern, replacement, assumptions_data$message)
    insight::format_error(
      paste("`check_model()` returned following error:", cleaned_string),
      paste0(
        "\nIf the error message does not help identifying your problem, another reason why `check_model()` failed might be that models of class `",
        class(model)[1],
        "` are not yet supported."
      )
    )
  }

  # did Q-Q plot work with simulated residuals?
  if (
    any(c("all", "qq") %in% check) &&
      is.null(assumptions_data$QQ) &&
      residual_type == "simulated"
  ) {
    assumptions_data$QQ <- .check_model_qq_fallback(
      model,
      minfo,
      default_residual_type,
      verbose
    )
    if (default_detrend && !is.null(assumptions_data$QQ)) {
      detrend <- TRUE
    }
  }

  # nothing to plot: either the homogeneity plot is not drawn for binary
  # outcomes (see `.check_assumptions_glm()`), or the model class provides
  # neither residuals nor predictions (e.g., `glmnet`)
  # This runs only when no check returned data. Checks that do not use model
  # residuals, such as posterior predictive checks, are not affected.
  if (!length(assumptions_data) && .check_model_nothing_to_plot(model, minfo, check)) {
    insight::format_error(paste0(
      "None of the requested checks could be computed for models of class `",
      class(model)[1],
      "`."
    ))
  }

  .add_check_model_attributes(
    assumptions_data,
    model = model,
    minfo = minfo,
    panel = panel,
    check = check,
    detrend = detrend,
    bandwidth = bandwidth,
    type = type,
    # methods that call `check_model()` on another model pass `type = NULL`
    # when the user gave no `type`
    type_missing = missing(type) || is.null(type),
    show_dots = show_dots,
    show_ci = show_ci,
    show_smooth = show_smooth,
    maximum_dots = maximum_dots,
    size_dot = size_dot,
    size_line = size_line,
    size_title = size_title,
    size_axis_title = size_axis_title,
    base_size = base_size,
    alpha = alpha,
    alpha_dot = alpha_dot,
    ppc_range = ppc_range,
    colors = colors,
    theme = theme,
    verbose = verbose,
    plot_type = list(...)$plot_type
  )
}


.check_model_qq_fallback <- function(model, model_info, default_residual_type, verbose) {
  alert <- paste0("Cannot simulate residuals for models of class `", class(model)[1], "`.")
  if (!default_residual_type) {
    insight::format_alert(paste(alert, "Please try `check_model(..., residual_type = \"normal\")` instead."))
    return(NULL)
  }

  qq <- .safe(suppressWarnings(.model_diagnostic_qq(model, model_info = model_info, verbose = verbose)))
  if (!is.null(qq)) {
    alert <- paste(alert, "Showing a Q-Q plot of the model residuals.")
  }
  insight::format_alert(alert)
  qq
}


# add plot settings as attributes, used by see::plot.see_check_model() ------

.add_check_model_attributes <- function(
  assumptions_data,
  model,
  minfo,
  panel,
  check,
  detrend,
  bandwidth,
  type,
  type_missing,
  show_dots,
  show_ci,
  show_smooth,
  maximum_dots,
  size_dot,
  size_line,
  size_title,
  size_axis_title,
  base_size,
  alpha,
  alpha_dot,
  ppc_range,
  colors,
  theme,
  verbose,
  plot_type = NULL
) {
  # try to find sensible default for "type" argument
  suggest_dots <- (isTRUE(minfo$is_bernoulli) ||
    isTRUE(minfo$is_count) ||
    isTRUE(minfo$is_ordinal) ||
    isTRUE(minfo$is_categorical) ||
    isTRUE(minfo$is_multinomial)) # nolint
  if (type_missing && suggest_dots) {
    type <- "discrete_interval"
  }
  if (is.null(type)) {
    type <- "density"
  }

  # set default for show_dots, based on "model size"
  n <- .safe(insight::n_obs(model))
  if (is.null(show_dots)) {
    show_dots <- is.null(n) || n <= 1e5
  }

  # tell user about limited dots
  if (!is.null(maximum_dots) && !is.null(n) && n > maximum_dots && verbose) {
    insight::format_alert(
      "The model contains a large number of observations. To ensure efficient rendering, the plot is limited to 2,000 data points. You can use the `maximum_dots` argument to adjust this limit."
    )
  }

  # if we have only categorical predictors, we don't show CI by default
  if (is.null(show_ci)) {
    parameter_types <- .safe(parameters::parameters_type(model))
    show_ci <- is.null(parameter_types) ||
      !all(parameter_types$Type %in% c("intercept", "factor"))
  }

  attr(assumptions_data, "panel") <- panel
  attr(assumptions_data, "dot_size") <- size_dot
  attr(assumptions_data, "line_size") <- size_line
  attr(assumptions_data, "base_size") <- base_size
  attr(assumptions_data, "axis_title_size") <- size_axis_title
  attr(assumptions_data, "title_size") <- size_title
  attr(assumptions_data, "check") <- check
  attr(assumptions_data, "alpha") <- alpha
  attr(assumptions_data, "dot_alpha") <- alpha_dot
  attr(assumptions_data, "show_dots") <- isTRUE(show_dots)
  attr(assumptions_data, "show_ci") <- isTRUE(show_ci)
  attr(assumptions_data, "show_smooth") <- isTRUE(show_smooth)
  attr(assumptions_data, "detrend") <- detrend
  attr(assumptions_data, "colors") <- colors
  attr(assumptions_data, "theme") <- theme
  attr(assumptions_data, "model_info") <- minfo
  attr(assumptions_data, "overdisp_type") <- plot_type
  attr(assumptions_data, "bandwidth") <- bandwidth
  attr(assumptions_data, "type") <- type
  attr(assumptions_data, "ppc_range") <- ppc_range
  attr(assumptions_data, "maximum_dots") <- maximum_dots
  attr(assumptions_data, "model_class") <- class(model)[1]
  assumptions_data
}


# same check and message as in see::plot.see_check_model()
.check_show_smooth <- function(show_smooth) {
  if (!isTRUE(show_smooth) && !isFALSE(show_smooth)) {
    insight::format_error("`show_smooth` must be either `TRUE` or `FALSE`.")
  }
}


# methods ----------------------------------

#' @export
print.check_model <- function(x, ...) {
  insight::check_if_installed("see", "for model diagnostic plots")
  NextMethod()
}

#' @export
plot.check_model <- function(x, ...) {
  insight::check_if_installed("see", "for model diagnostic plots")
  NextMethod()
}


# other classes ---------------------------

## TODO for now, convert to freq, see https://github.com/easystats/performance/issues/354
## need to fix this later

#' @export
check_model.stanreg <- function(
  model = NULL,
  panel = TRUE,
  check = "all",
  detrend = TRUE,
  bandwidth = "nrd",
  type = "density",
  residual_type = NULL,
  show_dots = NULL,
  show_ci = NULL,
  maximum_dots = 2000,
  size_dot = 2,
  size_line = 0.8,
  size_title = 12,
  size_axis_title = base_size,
  base_size = 10,
  alpha = 0.2,
  alpha_dot = 0.8,
  ppc_range = NULL,
  colors = c("#3aaf85", "#1b6ca8", "#cd201f"),
  theme = see::theme_lucid(),
  verbose = FALSE,
  x = NULL,
  response = NULL,
  show_smooth = TRUE,
  ...
) {
  ## TODO remove deprecation warning later
  if (!is.null(x) && is.null(model)) {
    insight::format_warning(
      "Argument `x` is deprecated; please use `model` instead."
    )
    model <- x
  }

  .check_show_smooth(show_smooth)

  # multivariate brms models need one response, see https://github.com/easystats/performance/issues/908
  resp <- .check_multivariate_resp(
    model,
    response,
    "check_model",
    dot_names = names(match.call(expand.dots = FALSE)$...)
  )

  freq_model <- tryCatch(
    if (is.null(resp)) {
      bayestestR::bayesian_as_frequentist(model)
    } else if ("response" %in% names(formals(bayestestR::bayesian_as_frequentist))) {
      # bayestestR renamed `resp` to `response`, see https://github.com/easystats/bayestestR/pull/790
      bayestestR::bayesian_as_frequentist(model, response = resp)
    } else {
      ## TODO: remove this once bayestest 0.20.1 or higher is on CRAN
      bayestestR::bayesian_as_frequentist(model, resp = resp)
    },
    error = function(e) {
      # let errors propagate when debugging, see `.safe()`
      if (isTRUE(getOption("easystats_errors", FALSE))) {
        stop(e)
      }
      e
    }
  )
  conversion_error <- NULL
  if (inherits(freq_model, "error")) {
    conversion_error <- conditionMessage(freq_model)
    freq_model <- NULL
  }

  # if the conversion fails, return the checks that work on the brms model
  if (is.null(freq_model) && inherits(model, "brmsfit")) {
    return(.check_model_bayesian_fallback(
      model,
      resp = resp,
      conversion_error = conversion_error,
      panel = panel,
      check = check,
      # `detrend` is NULL when a `model_fit` object wraps the model
      detrend = is.null(detrend) || isTRUE(detrend),
      bandwidth = bandwidth,
      type = type,
      type_missing = missing(type) || is.null(type),
      show_dots = show_dots,
      show_ci = show_ci,
      show_smooth = show_smooth,
      maximum_dots = maximum_dots,
      size_dot = size_dot,
      size_line = size_line,
      size_title = size_title,
      size_axis_title = size_axis_title,
      base_size = base_size,
      alpha = alpha,
      alpha_dot = alpha_dot,
      ppc_range = ppc_range,
      colors = colors,
      theme = theme,
      verbose = verbose,
      ...
    ))
  }

  check_model(
    model = freq_model,
    size_dot = size_dot,
    size_line = size_line,
    size_title = size_title,
    panel = panel,
    check = check,
    alpha = alpha,
    alpha_dot = alpha_dot,
    colors = colors,
    theme = theme,
    base_size = base_size,
    size_axis_title = size_axis_title,
    # NULL lets `check_model.default()` choose the default for the converted model
    detrend = if (!missing(detrend)) detrend,
    show_dots = show_dots,
    show_ci = show_ci,
    show_smooth = show_smooth,
    bandwidth = bandwidth,
    # NULL lets `check_model.default()` choose the default for the converted model
    type = if (!missing(type)) type,
    residual_type = residual_type,
    maximum_dots = maximum_dots,
    ppc_range = ppc_range,
    verbose = verbose,
    ...
  )
}


#' @export
check_model.brmsfit <- check_model.stanreg


#' @export
check_model.ulam <- function(
  model = NULL,
  panel = TRUE,
  check = "all",
  detrend = TRUE,
  bandwidth = "nrd",
  type = "density",
  residual_type = NULL,
  show_dots = NULL,
  show_ci = NULL,
  maximum_dots = 2000,
  size_dot = 2,
  size_line = 0.8,
  size_title = 12,
  size_axis_title = base_size,
  base_size = 10,
  alpha = 0.2,
  alpha_dot = 0.8,
  ppc_range = NULL,
  colors = c("#3aaf85", "#1b6ca8", "#cd201f"),
  theme = see::theme_lucid(),
  verbose = FALSE,
  show_smooth = TRUE,
  ...
) {
  .check_show_smooth(show_smooth)
  # the posterior predictive check is the only check for these models
  if (any(c("all", "pp_check") %in% check)) {
    .check_ulam_link(model)
  }
  # models from `rethinking::ulam()` have no frequentist counterpart, so only
  # the checks that work for Bayesian models are shown
  .check_model_bayesian_fallback(
    model,
    resp = NULL,
    conversion_error = NULL,
    panel = panel,
    check = check,
    detrend = isTRUE(detrend),
    bandwidth = bandwidth,
    type = type,
    type_missing = missing(type),
    show_dots = show_dots,
    show_ci = show_ci,
    show_smooth = show_smooth,
    maximum_dots = maximum_dots,
    size_dot = size_dot,
    size_line = size_line,
    size_title = size_title,
    size_axis_title = size_axis_title,
    base_size = base_size,
    alpha = alpha,
    alpha_dot = alpha_dot,
    ppc_range = ppc_range,
    colors = colors,
    theme = theme,
    verbose = verbose,
    alert = paste(
      "Models from `rethinking::ulam()` cannot be converted to frequentist",
      "models, so `check_model()` only shows checks that work for Bayesian models."
    ),
    ...
  )
}


# checks for Bayesian models that cannot be converted to frequentist models,
# using only checks that work on the Bayesian model itself

.check_model_bayesian_fallback <- function(
  model,
  resp,
  conversion_error,
  panel,
  check,
  detrend,
  bandwidth,
  type,
  type_missing,
  show_dots,
  show_ci,
  show_smooth,
  maximum_dots,
  size_dot,
  size_line,
  size_title,
  size_axis_title,
  base_size,
  alpha,
  alpha_dot,
  ppc_range,
  colors,
  theme,
  verbose,
  alert = NULL,
  ...
) {
  # check model formula
  if (verbose) {
    insight::formula_ok(model)
  }

  # for multivariate models, use the model information of response `resp`
  if (is.null(resp)) {
    minfo <- insight::model_info(model, verbose = FALSE)
  } else {
    minfo <- insight::model_info(model, response = resp, verbose = FALSE)
  }

  dat <- list()

  # multicollinearity --------------
  if (any(c("all", "vif") %in% check)) {
    dat$VIF <- .safe(suppressWarnings(.model_diagnostic_vif(model, verbose = verbose)))
  }

  # outliers, based on Pareto k from `loo()` --------------
  if (any(c("all", "outliers") %in% check)) {
    dat$OUTLIERS <- .safe(suppressWarnings(
      check_outliers(model, method = "pareto", verbose = FALSE)
    ))
  }

  # posterior predictive checks --------------
  if (any(c("all", "pp_check") %in% check)) {
    dat$PP_CHECK <- .safe(suppressWarnings(check_predictions(
      model,
      verbose = verbose,
      response = resp,
      ...
    )))
  }

  dat <- insight::compact_list(dat)
  class(dat) <- c("check_model", "see_check_model")

  # reason why the conversion failed
  if (is.null(conversion_error)) {
    reason <- NULL
  } else {
    reason <- paste(
      "Reason for the failed conversion:",
      gsub("(\n|\\s{2,})", " ", conversion_error)
    )
  }

  # no check could be computed
  if (!length(dat)) {
    if (is.null(alert)) {
      msg <- paste(
        "The conversion to a frequentist model failed, and none of the",
        "requested checks could be computed for the Bayesian model."
      )
    } else {
      msg <- "None of the requested checks could be computed for this model."
    }
    insight::format_error(msg, reason)
  }

  # tell user which panels of the requested checks need a frequentist model
  skipped <- .skipped_frequentist_checks(model, minfo, check)
  if (!is.null(dat$OUTLIERS)) {
    skipped <- setdiff(skipped, c("OUTLIERS", "INFLUENTIAL"))
  }
  msg <- alert
  if (is.null(msg)) {
    msg <- paste(
      "The conversion to a frequentist model failed, so `check_model()` only",
      "shows checks that work for Bayesian models."
    )
  }
  if (length(skipped)) {
    msg <- paste0(msg, " Skipped checks: ", toString(skipped), ".")
  }
  insight::format_alert(msg, reason)

  .add_check_model_attributes(
    dat,
    model = model,
    minfo = minfo,
    panel = panel,
    check = check,
    detrend = detrend,
    bandwidth = bandwidth,
    type = type,
    type_missing = type_missing,
    show_dots = show_dots,
    show_ci = show_ci,
    show_smooth = show_smooth,
    maximum_dots = maximum_dots,
    size_dot = size_dot,
    size_line = size_line,
    size_title = size_title,
    size_axis_title = size_axis_title,
    base_size = base_size,
    alpha = alpha,
    alpha_dot = alpha_dot,
    ppc_range = ppc_range,
    colors = colors,
    theme = theme,
    verbose = verbose,
    plot_type = list(...)$plot_type
  )
}


# names of the panels, other than VIF and PP_CHECK, that
# `.check_assumptions_linear()` and `.check_assumptions_glm()` would return
# for the requested checks

.skipped_frequentist_checks <- function(model, minfo, check) {
  panels <- list(
    QQ = "qq",
    REQQ = "reqq",
    NORM = "normality",
    NCV = c("ncv", "linearity"),
    HOMOGENEITY = "homogeneity",
    OUTLIERS = "outliers",
    INFLUENTIAL = "outliers",
    BINNED_RESID = "binned_residuals",
    OVERDISPERSION = "overdispersion"
  )
  if (isTRUE(minfo$is_linear)) {
    panels$BINNED_RESID <- panels$OVERDISPERSION <- NULL
  } else {
    panels$NORM <- panels$NCV <- NULL
    if (!isTRUE(minfo$is_binomial)) {
      panels$BINNED_RESID <- NULL
    }
    if (!isTRUE(minfo$is_count)) {
      panels$OVERDISPERSION <- NULL
    }
  }
  if (!insight::is_mixed_model(model)) {
    panels$REQQ <- NULL
  }
  requested <- vapply(panels, function(i) any(c("all", i) %in% check), logical(1))
  names(panels)[requested]
}


#' @export
check_model.model_fit <- function(
  model = NULL,
  panel = TRUE,
  check = "all",
  detrend = TRUE,
  bandwidth = "nrd",
  type = "density",
  residual_type = NULL,
  show_dots = NULL,
  show_ci = NULL,
  maximum_dots = 2000,
  size_dot = 2,
  size_line = 0.8,
  size_title = 12,
  size_axis_title = base_size,
  base_size = 10,
  alpha = 0.2,
  alpha_dot = 0.8,
  ppc_range = NULL,
  colors = c("#3aaf85", "#1b6ca8", "#cd201f"),
  theme = see::theme_lucid(),
  verbose = FALSE,
  x = NULL,
  show_smooth = TRUE,
  ...
) {
  ## TODO remove deprecation warning later
  if (!is.null(x) && is.null(model)) {
    insight::format_warning(
      "Argument `x` is deprecated; please use `model` instead."
    )
    model <- x
  }

  check_model(
    model$fit,
    size_dot = size_dot,
    size_line = size_line,
    size_title = size_title,
    panel = panel,
    check = check,
    alpha = alpha,
    size_axis_title = size_axis_title,
    alpha_dot = alpha_dot,
    colors = colors,
    theme = theme,
    base_size = base_size,
    # NULL lets the method for the fitted model choose the default
    detrend = if (!missing(detrend)) detrend,
    show_dots = show_dots,
    show_ci = show_ci,
    show_smooth = show_smooth,
    maximum_dots = maximum_dots,
    bandwidth = bandwidth,
    # NULL lets the method for the fitted model choose the default
    type = if (!missing(type)) type,
    residual_type = residual_type,
    ppc_range = ppc_range,
    verbose = verbose,
    ...
  )
}


#' @export
check_model.performance_simres <- function(
  model = NULL,
  panel = TRUE,
  check = "all",
  detrend = TRUE,
  bandwidth = "nrd",
  type = "density",
  residual_type = NULL,
  show_dots = NULL,
  show_ci = NULL,
  maximum_dots = 2000,
  size_dot = 2,
  size_line = 0.8,
  size_title = 12,
  size_axis_title = base_size,
  base_size = 10,
  alpha = 0.2,
  alpha_dot = 0.8,
  ppc_range = NULL,
  colors = c("#3aaf85", "#1b6ca8", "#cd201f"),
  theme = see::theme_lucid(),
  verbose = FALSE,
  x = NULL,
  show_smooth = TRUE,
  ...
) {
  ## TODO remove deprecation warning later
  if (!is.null(x) && is.null(model)) {
    insight::format_warning(
      "Argument `x` is deprecated; please use `model` instead."
    )
    model <- x
  }

  check_model(
    model$fittedModel,
    size_dot = size_dot,
    size_line = size_line,
    size_title = size_title,
    panel = panel,
    check = check,
    alpha = alpha,
    alpha_dot = alpha_dot,
    size_axis_title = size_axis_title,
    colors = colors,
    theme = theme,
    base_size = base_size,
    # NULL lets the method for the fitted model choose the default
    detrend = if (!missing(detrend)) detrend,
    show_dots = show_dots,
    show_ci = show_ci,
    show_smooth = show_smooth,
    maximum_dots = maximum_dots,
    bandwidth = bandwidth,
    # NULL lets the method for the fitted model choose the default
    type = if (!missing(type)) type,
    residual_type = "simulated",
    ppc_range = ppc_range,
    verbose = verbose,
    ...
  )
}

#' @export
check_model.DHARMa <- check_model.performance_simres


# compile plots for checks of linear models  ------------------------

.check_assumptions_linear <- function(
  model,
  model_info,
  check = "all",
  residual_type = "normal",
  verbose = TRUE,
  ...
) {
  dat <- list()

  # multicollinearity --------------
  if (any(c("all", "vif") %in% check)) {
    dat$VIF <- .model_diagnostic_vif(model, verbose = verbose)
  }

  # Q-Q plot (normality/uniformity of residuals) --------------
  if (any(c("all", "qq") %in% check)) {
    dat$QQ <- switch(
      residual_type,
      simulated = .safe(simulate_residuals(model, ...)),
      .model_diagnostic_qq(model, model_info = model_info, verbose = verbose)
    )
  }

  # Random Effects Q-Q plot (normality of BLUPs) --------------
  if (any(c("all", "reqq") %in% check)) {
    dat$REQQ <- .model_diagnostic_ranef_qq(
      model,
      level = 0.95,
      model_info = model_info,
      verbose = verbose
    )
  }

  # normal-curve plot (normality of residuals) --------------
  if (any(c("all", "normality") %in% check)) {
    dat$NORM <- .model_diagnostic_normality(model, verbose = verbose)
  }

  # non-constant variance (heteroskedasticity, liniearity) --------------
  if (any(c("all", "ncv", "linearity") %in% check)) {
    dat$NCV <- .model_diagnostic_ncv(model, verbose = verbose)
  }

  # homogeneity of variance --------------
  if (any(c("all", "homogeneity") %in% check)) {
    dat$HOMOGENEITY <- .model_diagnostic_homogeneity(model, verbose = verbose)
  }

  # outliers --------------
  if (any(c("all", "outliers") %in% check)) {
    if (inherits(model, "glmmTMB")) {
      dat$INFLUENTIAL <- .check_model_influential_glmmTMB(model, verbose)
    } else {
      dat$OUTLIERS <- .safe(check_outliers(model, method = "cook"))
      if (is.null(dat$OUTLIERS)) {
        threshold <- NULL
      } else {
        threshold <- attributes(dat$OUTLIERS)$threshold$cook
      }
      dat$INFLUENTIAL <- .safe(.model_diagnostic_outlier(model, threshold = threshold))
    }
  }

  # posterior predictive checks --------------
  if (any(c("all", "pp_check") %in% check)) {
    dat$PP_CHECK <- .safe(check_predictions(model, verbose = verbose, ...))
  }

  dat <- insight::compact_list(dat)
  class(dat) <- c("check_model", "see_check_model")
  dat
}


# compile plots for checks of meta-analysis models (metafor::rma.uni) ----------

.check_assumptions_rma <- function(model, model_info, check = "all", verbose = TRUE) {
  dat <- list()

  # the sampling variances are known, so homogeneity of variance, linearity
  # (NCV) and posterior predictive checks are not computed
  if (any(c("all", "vif") %in% check)) {
    dat$VIF <- .model_diagnostic_vif_rma(model)
  }

  # standardized residuals from `metafor::rstandard()`
  z <- .rma_std_residuals(model)

  if (any(c("all", "qq") %in% check)) {
    dat$QQ <- data.frame(x = sort(as.numeric(stats::fitted(model))), y = sort(z))
  }

  if (any(c("all", "normality") %in% check)) {
    dat$NORM <- .model_diagnostic_normality(model, residuals = z)
  }

  if (any(c("all", "outliers") %in% check)) {
    dat$INFLUENTIAL <- .model_diagnostic_outlier_rma(model, z)
  }

  dat <- insight::compact_list(dat)
  if (!length(dat)) {
    insight::format_error(
      "None of the requested checks is available for models of class `rma.uni`. Supported checks are `\"vif\"`, `\"qq\"`, `\"normality\"`, and `\"outliers\"`."
    )
  }
  class(dat) <- c("check_model", "see_check_model")
  dat
}


# compile plots for checks of generalized linear models  ------------------------

.check_assumptions_glm <- function(
  model,
  model_info,
  check = "all",
  residual_type = "simulated",
  verbose = TRUE,
  ...
) {
  dat <- list()

  # multicollinearity --------------
  if (any(c("all", "vif") %in% check)) {
    dat$VIF <- .model_diagnostic_vif(model, verbose = verbose)
  }

  # Q-Q plot (normality/uniformity of residuals) --------------
  if (any(c("all", "qq") %in% check)) {
    dat$QQ <- switch(
      residual_type,
      simulated = .safe(simulate_residuals(model, ...)),
      .model_diagnostic_qq(model, model_info = model_info, verbose = verbose)
    )
  }

  # homogeneity of variance --------------
  # for binomial models with a binary outcome, the mean of
  # sqrt(|standardized Pearson residuals|) depends on the fitted probability
  # even when the model is correct, so the plot would suggest
  # heteroscedasticity; the binned residuals plot is used for these models
  if (isTRUE(model_info$is_bernoulli)) {
    if ("homogeneity" %in% check) {
      insight::format_alert(paste(
        "The homogeneity of variance plot is not shown for binomial models with",
        "a binary outcome, because its reference line is not expected to be",
        "flat. Use the binned residuals plot (`check = \"binned_residuals\"`)",
        "instead."
      ))
    }
  } else if (any(c("all", "homogeneity") %in% check)) {
    dat$HOMOGENEITY <- .check_model_homogeneity_glm(
      model,
      residual_type,
      dat$QQ,
      verbose,
      ...
    )
  }

  # Random Effects Q-Q plot (normality of BLUPs) --------------
  if (any(c("all", "reqq") %in% check)) {
    dat$REQQ <- .model_diagnostic_ranef_qq(
      model,
      level = 0.95,
      model_info = model_info,
      verbose = verbose
    )
  }

  # outliers --------------
  if (any(c("all", "outliers") %in% check)) {
    if (inherits(model, "glmmTMB")) {
      dat$INFLUENTIAL <- .check_model_influential_glmmTMB(model, verbose)
    } else {
      dat$OUTLIERS <- .safe(check_outliers(model, method = "cook"))
      if (is.null(dat$OUTLIERS)) {
        threshold <- NULL
      } else {
        threshold <- attributes(dat$OUTLIERS)$threshold$cook
      }
      dat$INFLUENTIAL <- .safe(.model_diagnostic_outlier(model, threshold = threshold))
    }
  }

  # posterior predictive checks --------------
  if (any(c("all", "pp_check") %in% check)) {
    dat$PP_CHECK <- .safe(check_predictions(model, verbose = verbose, ...))
  }

  # binned residuals for bernoulli/binomial --------------
  if (isTRUE(model_info$is_binomial) && any(c("all", "binned_residuals") %in% check)) {
    dat$BINNED_RESID <- .safe(binned_residuals(model, verbose = verbose, ...))
  }

  # misspecified dispersion and zero-inflation --------------
  if (isTRUE(model_info$is_count) && any(c("all", "overdispersion") %in% check)) {
    dat$OVERDISPERSION <- .model_diagnostic_overdispersion(
      model,
      residual_type = residual_type,
      ...
    )
  }

  dat <- insight::compact_list(dat)
  class(dat) <- c("check_model", "see_check_model")
  dat
}


# data for the influential observations panel of glmmTMB models ----------

# Cook's distance from `check_outliers()` needs one refit per row for glmmTMB,
# so the panel uses hat values and a one-step Cook's distance, with the
# threshold that `check_outliers()` uses
.check_model_influential_glmmTMB <- function(model, verbose = TRUE) {
  unsupported <- .safe(
    .glmmTMB_influence_unsupported(model),
    "a structure that cannot be read"
  )
  if (!is.null(unsupported)) {
    if (verbose) {
      insight::format_alert(paste0(
        "The check for influential observations is skipped for this `glmmTMB` ",
        "model, because hat values are not available for models with ",
        unsupported,
        "."
      ))
    }
    return(NULL)
  }
  # without the threshold of `check_outliers()`, for example when n - p < 1,
  # the contour lines would not match it
  threshold <- .safe(.check_outliers_cook_threshold(model))
  out <- NULL
  if (!is.null(threshold)) {
    out <- .safe(.model_diagnostic_outlier(model, threshold = threshold))
  }
  if (is.null(out) && verbose) {
    insight::format_alert(paste(
      "The check for influential observations is skipped for this `glmmTMB`",
      "model, because its hat values and Cook's distances could not be computed."
    ))
  }
  out
}


# compile plots for checks of Bayesian models  ------------------------

.check_assumptions_stan <- function(model, ...) {
  if (inherits(model, "brmsfit")) {
    # check if brms can be loaded

    if (!requireNamespace("brms", quietly = TRUE)) {
      insight::format_error("Package `brms` needs to be loaded first!")
    }

    # check if prior sample are available

    d2 <- brms::prior_samples(model)

    if (is.null(d2)) {
      insight::format_error(
        "No prior-samples found. Please use option `sample_prior = TRUE` when fitting the model."
      )
    }

    d1 <- brms::posterior_samples(model)

    # get samples from posterior and prior

    d1 <- d1[, grepl(
      pattern = "(b_|bs_|bsp_|bcs_)(?!(Intercept|zi_Intercept))(.*)",
      colnames(d1),
      perl = TRUE
    )]
    d2 <- d2[, grepl(
      pattern = "(b_|bs_|bsp_|bcs_)(?!(Intercept|zi_Intercept))(.*)",
      colnames(d2),
      perl = TRUE
    )]
  } else if (inherits(model, c("stanreg", "stanfit"))) {
    # check if rstanarm can be loaded
    if (!requireNamespace("rstanarm", quietly = TRUE)) {
      insight::format_error("Package `rstanarm` needs to be loaded first!")
    }

    # get samples from posterior and prior

    prior <- suppressWarnings(
      stats::update(
        model,
        prior_PD = TRUE,
        refresh = -1,
        iter = 2000,
        chains = 2
      )
    )

    d1 <- as.data.frame(model)
    d2 <- as.data.frame(prior)

    # remove intercept from output for ridgeline plot.
    # this would increase the range of the scale too much

    if (insight::object_has_names(d1, "(Intercept)")) {
      d1 <- datawizard::data_remove(d1, "(Intercept)")
    }

    if (insight::object_has_names(d2, "(Intercept)")) {
      d2 <- datawizard::data_remove(d2, "(Intercept)")
    }

    if (insight::object_has_names(d1, "sigma")) {
      d1 <- datawizard::data_remove(d1, "sigma")
    }

    if (insight::object_has_names(d2, "sigma")) {
      d2 <- datawizard::data_remove(d2, "sigma")
    }

    d1 <- d1[, grepl(
      pattern = "^(?!(b\\[\\(Intercept\\)|Sigma\\[))(.*)",
      colnames(d1),
      perl = TRUE
    )]
    d2 <- d2[, grepl(
      pattern = "^(?!(b\\[\\(Intercept\\)|Sigma\\[))(.*)",
      colnames(d2),
      perl = TRUE
    )]
  }

  # grouping variable

  d1$group <- "Posterior"
  d2$group <- "Prior"

  gather.cols <- colnames(d1)[1:(ncol(d1) - 1)]

  dat <- stats::reshape(
    rbind(d1, d2),
    idvar = "id",
    times = gather.cols,
    timevar = "y",
    v.names = "x",
    varying = gather.cols,
    direction = "long"
  )

  class(dat) <- c("check_model", "see_check_model", "data.frame")
  dat
}

.check_model_nothing_to_plot <- function(model, minfo, check) {
  (isTRUE(minfo$is_bernoulli) && "homogeneity" %in% check) ||
    is.null(.safe(suppressWarnings(insight::get_residuals(model))))
}
