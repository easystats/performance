# Changelog

## performance 0.20.0

CRAN release: 2026-11-20

### Changes

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  for mixed models now fits the null model only once when both R2 and
  ICC are requested, instead of once for each index. This applies to
  non-Gaussian models, for which both indices need the null model. A new
  `null_model` argument takes a null model that was already fitted, and
  passes it to
  [`r2()`](https://easystats.github.io/performance/reference/r2.md) and
  [`icc()`](https://easystats.github.io/performance/reference/icc.md).

### Bug fixes

- Fixed the overdispersion plot for binomial models with grouped
  successes and trials, including proportion responses with trial
  weights.

- Fix failing tests due to latest *dbscan* update.

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  no longer says that it cannot simulate residuals when `check` does not
  include the Q-Q plot, for example
  `check_model(model, check = "homogeneity")` for a binomial model.

- Collinearity severity groups and plot data now use `GVIF^(1/df)`,
  including transformed confidence limits, so multi-coefficient terms
  are not classified using raw GVIFs and one-coefficient VIF cutoffs.
  Tables retain raw GVIFs.

- Fixed issue in
  [`fitted()`](https://rdrr.io/r/stats/fitted.values.html) and
  [`residuals()`](https://rdrr.io/r/stats/residuals.html) for
  *BayesFactor* models, which returned wrong values for models with
  continuous predictors. The predictions were shifted, because
  continuous predictors were not centered the way *BayesFactor* centers
  them. This also gave wrong results in
  [`check_heteroscedasticity()`](https://easystats.github.io/performance/reference/check_heteroscedasticity.md),
  [`check_normality()`](https://easystats.github.io/performance/reference/check_normality.md),
  [`check_autocorrelation()`](https://easystats.github.io/performance/reference/check_autocorrelation.md),
  [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md),
  [`binned_residuals()`](https://easystats.github.io/performance/reference/binned_residuals.md),
  [`performance_rmse()`](https://easystats.github.io/performance/reference/performance_rmse.md),
  [`performance_mae()`](https://easystats.github.io/performance/reference/performance_mae.md)
  and
  [`performance_mse()`](https://easystats.github.io/performance/reference/performance_mse.md),
  and wrong R2 from
  [`r2_bayes()`](https://easystats.github.io/performance/reference/r2_bayes.md)
  for models with an interaction between a continuous predictor and a
  factor, or with random slopes.

- [`check_heteroscedasticity()`](https://easystats.github.io/performance/reference/check_heteroscedasticity.md)
  now gives the same result whatever the units of the response for mixed
  models (*lme4*, *glmmTMB*) and for
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html) and
  [`nlme::gls()`](https://rdrr.io/pkg/nlme/man/gls.html). The squared
  residuals are now scaled by their mean, as in the original
  Breusch-Pagan test, instead of by a residual variance derived from
  [`insight::get_deviance()`](https://easystats.github.io/insight/reference/get_deviance.html),
  which for these models is a likelihood-based deviance. Results for
  [`lm()`](https://rdrr.io/r/stats/lm.html) are unchanged
  ([\#997](https://github.com/easystats/performance/issues/997)).

- Fixed issue in the overdispersion plot of
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md),
  which showed wrong residuals for count models fitted with
  `na.action = na.exclude` to data with missing values.

- Fixed issue in
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  for models from
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html),
  [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html),
  [`survival::survreg()`](https://rdrr.io/pkg/survival/man/survreg.html)
  and
  [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html),
  where VIFs were computed from the coefficients of other terms, and
  `coxph()` models lost their first term. Smooth terms are now named by
  their *mgcv* label.

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  now applies its defaults for `type` and `detrend` to more objects.
  These are *rstanarm* and *brms* models that can be converted to a
  frequentist model, and `model_fit` objects from package *parsnip*.
  They are also objects from
  [`simulate_residuals()`](https://easystats.github.io/performance/reference/simulate_residuals.md)
  or package *DHARMa*. Models with a binary, count, ordinal,
  categorical, or multinomial response thus get the
  `"discrete_interval"` posterior predictive check. Q-Q plots of
  simulated residuals are no longer detrended by default. Before, these
  objects always got `type = "density"` and `detrend = TRUE` by default.
  These objects also ignored `size_title`, which is now passed on.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now computes the adjusted VIF (`SE_factor`) of each term from its
  number of coefficients, as
  [`car::vif()`](https://rdrr.io/pkg/car/man/vif.html) does. Before,
  polynomial and spline terms and interaction terms got the square root
  of the VIF, as did factors converted inside the formula when the model
  also had a polynomial or spline term. The first factor in a model
  without intercept used one coefficient less than it has.

- [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  no longer returns wrong LOOIC weights for models fit to different
  numbers of observations. Before, it recycled the pointwise LOO values
  of the smaller model to the length of the larger one. Now all LOOIC
  weights are `NA`, with a warning.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now uses only the location slopes of
  [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) models
  with scale effects. Before, the VIF of a location slope also used the
  scale effect with the same name. For `clm()` models with scale or
  nominal effects, a message names the effects that the VIFs leave out.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now works for [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html)
  models with the
  [`sratio()`](https://paulbuerkner.com/brms/reference/brmsfamily.html),
  [`cratio()`](https://paulbuerkner.com/brms/reference/brmsfamily.html),
  [`acat()`](https://paulbuerkner.com/brms/reference/brmsfamily.html),
  and `poissonff()` families. Before, it failed with “‘list’ object
  cannot be coerced to type ‘integer’” or gave VIFs for the wrong terms.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now works for multinomial models from *nnet*, *brglm2*, and *mclogit*
  with backticked variable names, such as `` `my x` ``. Before, it
  returned `NULL` with “Could not extract model terms”.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now returns correct VIFs for the zero-inflation component of *glmmTMB*
  models whose zero-inflation formula differs from the conditional
  formula. Before, the zero-inflation terms used the term blocks of the
  conditional formula, so rows were missing or had the VIF of another
  term. For *glmmTMB* and *pscl* models, the zero-inflation component
  now keeps or drops its intercept by its own formula, not by the
  conditional formula. If the zero-inflation component gets no VIFs with
  `component = "all"` and `verbose = TRUE`, a message now says so.

- If
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  has a message to give for a *pscl* model, for example for a count
  formula with one term, it no longer fails with “promise already under
  evaluation”.

## performance 0.19.0

CRAN release: 2026-10-18

### Changes

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  gets a `show_smooth` argument. With `show_smooth = FALSE`, the
  Linearity and Homogeneity of Variance panels draw neither the LOESS
  smoother nor the cell means, and the Influential Observations panel
  draws no LOESS smoother. This needs *see* newer than 0.14.2. Older
  versions ignore the setting.

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  and
  [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  now work for multivariate models from package *brms*. Use the
  `response` argument to name the response to check. Without `response`,
  both functions give an error that lists the names of the responses
  ([\#908](https://github.com/easystats/performance/issues/908)).

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  now shows the plot of influential observations for models from package
  *glmmTMB* with a gaussian, poisson, binomial, Gamma, or `nbinom2`
  family, and without zero-inflation or a dispersion formula. The plot
  uses hat values and a one-step approximation of Cook’s distance, so
  the model is not refit. For other *glmmTMB* models, the plot is
  skipped, and with `verbose = TRUE` a message names the reason. For the
  same models, `plot(check_outliers())` shows this plot with the Cook’s
  distances from the refits
  ([\#95](https://github.com/easystats/performance/issues/95)).

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  now computes the default threshold for Cook’s distance as
  `qf(0.5, p, n - p)`, as the documentation states. Here `p` is the
  number of fixed effects of the conditional model, and `n` is the
  number of observations in the fit. Before, `p` was the number of
  numeric variables in the data. If `n - p` is less than 1,
  `method = "cook"` gives an error.

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  gets a `group` argument for models from packages *glmmTMB* and *lme4*.
  It gives Cook’s distance for each level of a grouping variable. The
  model is refit without each level in turn. With `G` the number of
  levels, levels above `4 / G` are flagged
  ([\#95](https://github.com/easystats/performance/issues/95)).

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  now supports models from package *glmmTMB*. Cook’s distance is
  computed by refitting the model without each observation, and all
  data-based methods (like `"zscore_robust"` or `"mahalanobis"`) work as
  well ([\#95](https://github.com/easystats/performance/issues/95)).

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  now supports models fitted to multiple imputed data sets with package
  *lavaan.mi*. The fit indices are pooled across imputations by
  [`lavaan::fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html),
  and pooling arguments such as `pool.method` can be passed through
  `...` ([\#888](https://github.com/easystats/performance/issues/888)).

- [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  now warns for models with a `quasipoisson` or `quasibinomial` family.
  These models already estimate a dispersion parameter, so their
  standard errors account for overdispersion. When over- or
  underdispersion is detected, the printed conclusion also says so
  ([\#734](https://github.com/easystats/performance/issues/734)).

### Bug fixes

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now gives the correct adjusted VIF (`SE_factor`) for factor terms in
  models with a factor response, such as logistic and ordinal models,
  and in mixed models with grouping factors. Before, these models got
  the square root of the VIF for every term, also for factors with more
  than two levels.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now gives the correct VIFs for ordinal models from
  [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
  [`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html),
  [`ordinal::clm2()`](https://rdrr.io/pkg/ordinal/man/clmOld.html),
  [`ordinal::clmm2()`](https://rdrr.io/pkg/ordinal/man/clmmOld.html),
  and
  [`rstanarm::stan_polr()`](https://mc-stan.org/rstanarm/reference/stan_polr.html).
  These models have one threshold for each outcome level except one, and
  no single intercept. Before,
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  dropped only the first column of the variance-covariance matrix as the
  intercept. The VIFs then included the thresholds. For
  [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html),
  [`survey::svyolr()`](https://rdrr.io/pkg/survey/man/svyolr.html), and
  [`rstanarm::stan_polr()`](https://mc-stan.org/rstanarm/reference/stan_polr.html),
  they also left out the first slope. Thus the VIFs were wrong.

- Some models drop an aliased predictor, which is a linear combination
  of other predictors. For such
  [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) and
  [`MASS::polr()`](https://rdrr.io/pkg/MASS/man/polr.html) models,
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now warns that the model matrix is rank deficient. It also labels each
  VIF with its own term.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  uses a new method for the confidence intervals of VIF and tolerance.
  The method inverts the noncentral F distribution of the auxiliary
  regression of each term, as `MBESS::ci.R2()` does for fixed predictors
  (Kelley 2007). The old interval had an infinite upper limit for VIFs
  close to 1, and no upper limit for a VIF of exactly 1
  ([\#597](https://github.com/easystats/performance/issues/597)).

- [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  now uses the residual degrees of freedom of the model
  ([`df.residual()`](https://rdrr.io/r/stats/df.residual.html)) for
  `glm` and *fixest* models, but not for `svyglm()` models (package
  *survey*). Before, it subtracted the number of coefficients from the
  number of observations. That was wrong for models with aliased
  coefficients and for *fixest* models with fixed effects. Now, the
  dispersion ratio of `quasipoisson` and `quasibinomial` `glm` models
  with aliased coefficients matches `summary(model)$dispersion` up to
  the fitting tolerance. It already did so for other
  [`stats::glm()`](https://rdrr.io/r/stats/glm.html) models. Other
  classes that inherit from `glm` now also use their own
  [`df.residual()`](https://rdrr.io/r/stats/df.residual.html). For
  example, [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) models
  (package *mgcv*) use the effective degrees of freedom.

- [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  now gives correct results for models from package *glmx* with a
  negative binomial family, or with a binomial family and more than one
  trial. *glmx* has no method for Pearson residuals, so its stored
  deviance contributions were used before. Bernoulli models and other
  *glmx* families give an error.

- If a model has no Pearson residuals,
  [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  now gives an error. Before, it used the formula for Poisson models,
  which is wrong for other families.

- The overdispersion plot of
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  now uses the estimated dispersion for `quasipoisson` `glm` models.
  Before, it showed the variance of a Poisson model.

- Fixed issue in
  [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  for *brms* models with `dec()` response (Wiener and RT-choice
  families); the RT part of the model is now checked.

- [`test_performance()`](https://easystats.github.io/performance/reference/test_performance.md)
  now works for models from package *lavaan*. Before, it failed with an
  infinite recursion. It returns the Bayes factor and the
  likelihood-ratio test from
  [`lavaan::lavTestLRT()`](https://rdrr.io/pkg/lavaan/man/lavTestLRT.html),
  and compares the models in order of their degrees of freedom.
  [`test_vuong()`](https://easystats.github.io/performance/reference/test_performance.md)
  and
  [`test_wald()`](https://easystats.github.io/performance/reference/test_performance.md)
  now give a clear error for *lavaan* models instead of the same
  recursion
  ([\#427](https://github.com/easystats/performance/issues/427)).

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  uses a new method for the confidence intervals of VIF and tolerance.
  The method inverts the noncentral F distribution of the auxiliary
  regression of each term, as `MBESS::ci.R2()` does for fixed predictors
  (Kelley 2007). The old interval had an infinite upper limit for VIFs
  close to 1, and no upper limit for a VIF of exactly 1
  ([\#597](https://github.com/easystats/performance/issues/597)).

- [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  now uses the residual degrees of freedom of the model
  ([`df.residual()`](https://rdrr.io/r/stats/df.residual.html)) for
  `glm` and *fixest* models, but not for `svyglm()` models (package
  *survey*). Before, it subtracted the number of coefficients from the
  number of observations. That was wrong for models with aliased
  coefficients and for *fixest* models with fixed effects. Now, the
  dispersion ratio of `quasipoisson` and `quasibinomial` `glm` models
  with aliased coefficients matches `summary(model)$dispersion` up to
  the fitting tolerance. It already did so for other
  [`stats::glm()`](https://rdrr.io/r/stats/glm.html) models. Other
  classes that inherit from `glm` now also use their own
  [`df.residual()`](https://rdrr.io/r/stats/df.residual.html). For
  example, [`gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) models
  (package *mgcv*) use the effective degrees of freedom.

- [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  now gives correct results for models from package *glmx* with a
  negative binomial family, or with a binomial family and more than one
  trial. *glmx* has no method for Pearson residuals, so its stored
  deviance contributions were used before. Bernoulli models and other
  *glmx* families give an error.

- If a model has no Pearson residuals,
  [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  now gives an error. Before, it used the formula for Poisson models,
  which is wrong for other families.

- The overdispersion plot of
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  now uses the estimated dispersion for `quasipoisson` `glm` models.
  Before, it showed the variance of a Poisson model.

- Fixed issue in
  [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  for *brms* models with `dec()` response (Wiener and RT-choice
  families); the RT part of the model is now checked.

- [`test_performance()`](https://easystats.github.io/performance/reference/test_performance.md)
  now works for models from package *lavaan*. Before, it failed with an
  infinite recursion. It returns the Bayes factor and the
  likelihood-ratio test from
  [`lavaan::lavTestLRT()`](https://rdrr.io/pkg/lavaan/man/lavTestLRT.html),
  and compares the models in order of their degrees of freedom.
  [`test_vuong()`](https://easystats.github.io/performance/reference/test_performance.md)
  and
  [`test_wald()`](https://easystats.github.io/performance/reference/test_performance.md)
  now give a clear error for *lavaan* models instead of the same
  recursion
  ([\#427](https://github.com/easystats/performance/issues/427)).

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now gives correct VIFs for multinomial models from package *brglm2*
  (`brmultinom()`, and `bracl()` for adjacent-category models). It also
  gives correct VIFs for
  [`VGAM::vglm()`](https://rdrr.io/pkg/VGAM/man/vglm.html) models with
  the multinomial or cumulative family. Before, `brmultinom()` models
  and parallel `bracl()` models got VIFs for the wrong coefficients.
  Other `bracl()` models got no result, and `vglm()` models gave an
  error. Some models keep all coefficients for exactly collinear
  predictors, for example
  [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html). For
  a singular correlation matrix of the coefficients,
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now gives a warning and returns `NULL`. Before, it returned
  meaningless VIFs.

- If you combine `"cook"` with a method that flags no observation, such
  as `"zscore_robust"`,
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  no longer fails. Cook’s distance now also works for binomial models
  with only factor predictors. For *glmmTMB* models, the refits for
  Cook’s distance now use the data given to the model. Thus, models with
  missing values, a `subset`, or weights and offsets outside the data
  get correct values. If a refit fails with the full model’s estimates
  as start values,
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  tries it again without them.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now gives correct VIFs for multinomial models from packages *nnet*
  ([`multinom()`](https://rdrr.io/pkg/mgcv/man/multinom.html)) and
  *mclogit* (`mblogit()`). Before, only the first intercept was removed
  and coefficients were matched to terms by position, so the VIFs
  belonged to the wrong coefficients. Now each term gets one VIF,
  computed from its slopes across all outcome levels, so it does not
  depend on the reference level
  ([\#907](https://github.com/easystats/performance/issues/907)).

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  now uses the value of `show_ci` that the user sets. Before, it ignored
  that value. It always hid the confidence bands for models with only
  categorical predictors and always showed them for other models
  ([\#642](https://github.com/easystats/performance/issues/642),
  [\#490](https://github.com/easystats/performance/issues/490)).

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now returns interaction terms for *brms* models. Before, a model such
  as `y ~ a * b` gave no `a:b` row, and the VIFs of the other terms
  belonged to the wrong coefficients. Models with more than one
  intercept, such as ordinal models, also gave VIFs for the wrong
  coefficients.

- [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  no longer fails when only some of the models have LOOIC, for example a
  *brms* model and a `glm`
  ([\#738](https://github.com/easystats/performance/issues/738)). It now
  computes stacking weights for the models that have LOOIC and gives
  `NA` for the others. A missing weight now prints as an empty cell, not
  as `(>.999)`.

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  no longer fails for *brms* models that cannot be converted to a
  frequentist model. It now returns only the posterior predictive check
  and multicollinearity panels, and a message lists the panels that were
  skipped
  ([\#461](https://github.com/easystats/performance/issues/461)).

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now labels terms correctly for *brms* models that use the
  `0 + Intercept` formula syntax. Before, each VIF was shown under the
  name of the previous term and the last term was missing
  ([\#417](https://github.com/easystats/performance/issues/417)).

- [`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md)
  and
  [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  now include the random-slope variance for *lme4* models with
  uncorrelated random slopes, such as `(x || group)`. The fix is in
  [`insight::get_variance()`](https://easystats.github.io/insight/reference/get_variance.html).
  For these models, a shift of a predictor changes the values, and the
  documentation of both functions now says so
  ([\#428](https://github.com/easystats/performance/issues/428)).

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  for *lavaan* models now passes further arguments in `...` to
  [`lavaan::fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html)
  by name. Before, any extra argument other than `estimator` caused an
  error, even an argument that
  [`fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html)
  accepts, such as `fm_args` (`fm.args` in *lavaan* before 0.7).

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  for *lavaan* models no longer errors when
  [`lavaan::fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html)
  does not return an index, for example the loglikelihood, AIC, and BIC
  of models with ordinal indicators. These indices are now `NA`.

- [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  now computes the Pearson chi-squared statistic from the model’s own
  Pearson residuals whenever it does not use simulated residuals.
  Results change, and are now correct, for binomial models with more
  than one trial per observation (a
  [`cbind()`](https://rdrr.io/r/base/cbind.html) response, or
  proportions with `weights`) and for models with prior weights. Before,
  the statistic used unweighted Poisson-style residuals and could be far
  off.

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  now correctly returns the random-effects normality panel for mixed
  models that specify random slopes using split terms such as
  `(1 | group) + (0 + slope | group)` (including `||` expansions,
  [\#845](https://github.com/easystats/performance/issues/845)).

- [`check_singularity()`](https://easystats.github.io/performance/reference/check_singularity.md)
  for models from package *nlme* no longer errors for nested random
  effects with more than one grouping level and now applies the
  tolerance check to the absolute values of the variance-covariance
  diagonal.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  no longer drops interaction terms when fallback term assignment is
  used (for example, in some `brmsfit` models,
  [\#936](https://github.com/easystats/performance/issues/936)).

- Preserve method–threshold alignment in
  [`print()`](https://rdrr.io/r/base/print.html) method for
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  for multi-method input.

- [`r2_tjur()`](https://easystats.github.io/performance/reference/r2_tjur.md),
  [`r2_somers()`](https://easystats.github.io/performance/reference/r2_somers.md),
  [`r2_efron()`](https://easystats.github.io/performance/reference/r2_efron.md)
  and
  [`r2_mckelvey()`](https://easystats.github.io/performance/reference/r2_mckelvey.md)
  now warn and return `NULL` for binomial models that are not Bernoulli
  models, like
  [`r2()`](https://easystats.github.io/performance/reference/r2.md).
  Examples are a proportion response with weights and a
  [`cbind()`](https://rdrr.io/r/base/cbind.html) response. Before, these
  functions returned inaccurate values or failed with an unclear error
  ([\#165](https://github.com/easystats/performance/issues/165)).

- The influential observations plot of
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  and
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  for linear mixed models from package *lme4* now shows standardized
  residuals instead of raw residuals. Before this fix, points fell
  outside the Cook’s distance lines but were not flagged as outliers
  ([\#857](https://github.com/easystats/performance/issues/857)).

- The Cook’s distance lines in the influential observations plot of
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  and
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  now use the threshold of
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md),
  including a user-supplied `threshold`. Before this fix, linear models
  always used a threshold from the model’s F statistic, so the lines did
  not match the flagged outliers
  ([\#916](https://github.com/easystats/performance/issues/916)).

## performance 0.18.2

CRAN release: 2026-09-10

### Bug fixes

- [`check_singularity()`](https://easystats.github.io/performance/reference/check_singularity.md)
  for models from package *nlme* now applies the tolerance to the
  absolute values of the variance-covariance diagonal.

- [`check_heteroscedasticity()`](https://easystats.github.io/performance/reference/check_heteroscedasticity.md)
  now includes the hint about overdispersion and zero-inflation in the
  message for count models.

- Updated tests to fix CRAN check failures.

## performance 0.18.1

CRAN release: 2026-09-01

### Bug fixes

- Fixed overly strict test tolerance that caused tests to fail on CRAN.

- [`binned_residuals()`](https://easystats.github.io/performance/reference/binned_residuals.md)
  still defaults to using response residuals, however, only for
  Bernoulli models. For other binomial models, the default is deviance
  residuals.

## performance 0.18.0

CRAN release: 2026-08-28

### Breaking Changes

- [`binned_residuals()`](https://easystats.github.io/performance/reference/binned_residuals.md)
  now defaults to using response residuals, in line with the suggestion
  from Gelman and Hill (2007).

### Changes

- New functions
  [`performance_mor()`](https://easystats.github.io/performance/reference/performance_mor.md),
  [`performance_poor()`](https://easystats.github.io/performance/reference/performance_poor.md)
  and
  [`performance_ior()`](https://easystats.github.io/performance/reference/performance_ior.md)
  to calculate median odds ratios, proportions of opposed odds ratios,
  and interval odds ratios for logistic multilevel regression.

- [`check_group_variation()`](https://easystats.github.io/performance/reference/check_group_variation.md)
  now returns a numeric effect size of the grouping variable’s
  predictive association strength.

- Updated test-files to fix deprecated names.

- [`r2()`](https://easystats.github.io/performance/reference/r2.md) now
  also covers remaining families from package *glmmTMB* and defaults to
  returning McFadden’s R2. Documentation of
  [`r2()`](https://easystats.github.io/performance/reference/r2.md) was
  updated accordingly.

### Bug fixes

- `compare_performance(rank = TRUE)` now ranks `Log_loss` in the right
  direction. It was normalized along with the other indices but never
  flipped, so the model with the largest log-loss got the highest
  performance score and the best-fitting model was listed last
  ([\#917](https://github.com/easystats/performance/issues/917)).

- [`r2_mcfadden()`](https://easystats.github.io/performance/reference/r2_mcfadden.md)
  now uses the number of estimated parameters in the penalty of the
  adjusted R2. Previously the component list returned by
  [`insight::find_parameters()`](https://easystats.github.io/insight/reference/find_parameters.html)
  was counted instead of the parameters inside it, so the penalty was
  almost always 1 and the adjusted value barely differed from the
  unadjusted one
  ([\#933](https://github.com/easystats/performance/issues/933)).

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now properly warns when the `vcov` matrix is rank deficient
  ([\#922](https://github.com/easystats/performance/issues/922)).

- [`r2()`](https://easystats.github.io/performance/reference/r2.md) (and
  hence
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md))
  no longer errors for `glmmTMB` negative-binomial models
  (`nbinom1`/`nbinom2`) without random effects, and now returns
  McFadden’s R2 for them.

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  now uses Pearson residuals for the homogeneity-of-variance plot of
  `glmmTMB` and `MixMod` models. Previously these residuals were divided
  by a single scalar, which is only correct when the variance function
  does not depend on the mean; for non-mixed binomial and Poisson models
  that scalar was 1, so the plot could suggest heteroscedasticity for
  correctly specified models
  ([\#926](https://github.com/easystats/performance/issues/926)).

- Fixed issue in
  [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  for objects from package *lavaan*.

## performance 0.17.1

CRAN release: 2026-06-30

### Changes

- [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  gets a `residual_type` argument, to decide whether overdispersion
  tests are based on simulated or “standard” residuals.

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  gains a `ppc_range` argument for posterior predictive checks plot. Use
  this to zoom in on a specific region of interest, especially if the
  response variable has a large range.

- [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  gains a `x_limits` argument for plots. Use this to zoom in on a
  specific region of interest, especially if the response variable has a
  large range.

- New function
  [`check_priors()`](https://easystats.github.io/performance/reference/check_priors.md)
  to conduct prior predictive checks for Bayesian models.

### Bug fixes

- The overdispersion plot in
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  now uses simulated residuals (based on the *DHARMa* package) for
  `glmmTMB` models and mixed models. This fixes wonky-looking
  overdispersion plots for these model types
  ([\#654](https://github.com/easystats/performance/issues/654)).

- Fixed the expected variance calculation in `.expected_variance()` so
  that `glmmTMB` `nbinom1` and `nbinom2` families use the correct
  formulas from the glmmTMB documentation: `nbinom1`: V = μ(1 + φ);
  `nbinom2`: V = μ(1 + μ/φ). Previously, glmmTMB `nbinom1` models
  incorrectly used the `nbinom2` formula because it matched a more
  general `is_negbin` branch first
  ([\#654](https://github.com/easystats/performance/issues/654)).

## performance 0.17.0

CRAN release: 2026-05-21

### Changes

- [`test_likelihoodratio()`](https://easystats.github.io/performance/reference/test_performance.md)
  now has a new ‘Criterion’ column containing the -2 \* log-likelihood
  (-2LL) value for each model.

- Added more details to the troubleshooting section to the documentation
  of
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md).

- [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  for Bayesian models now uses
  [`modelbased::estimate_prediction()`](https://easystats.github.io/modelbased/reference/estimate_expectation.html)
  and returns posterior predictive data in the same format as for other
  supported models.

- Updated tests to work with the next release of the *DHARMa* package
  (version 0.5.0).

### Bug fixes

- Fixed issue in
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  for models from the *fixest* package.

- Fixed issue in
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  that was causing inflated VIF values when applied to clm and clmm
  models from the ordinal package.

- Fixed issue in `test_likelihoodratio.ListLavaan()` that was extracting
  the absolute model fit (Chisq) from the lavTestLRT output instead of
  the actual LRT test statistic (Chisq diff).

## performance 0.16.0

CRAN release: 2026-02-04

### Breaking Changes

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  for psych FA objects now correctly names the metric as `RMSR` (Root
  Mean Square Residual) instead of `RMSA`. The `RMSR_corrected` column
  (previously `RMSA_corrected`) is also renamed accordingly.

- The first argument in
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md),
  [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  and
  [`check_convergence()`](https://easystats.github.io/performance/reference/check_convergence.md)
  was renamed to `model`.

### Changes

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  now limits the number of data points for models with many
  observations, to reduce the time for rendering the plot via the
  `maximum_dots` argument.

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  can now show or hide confidence intervals using the `show_ci`
  argument. For models with only categorical predictors, confidence
  intervals are not shown by default.

### Bug fixes

- Fixed issue in
  [`check_dag()`](https://easystats.github.io/performance/reference/check_dag.md)
  with multiple colliders.

- Fixed CRAN check issues.

## performance 0.15.3

CRAN release: 2025-12-01

### Changes

- [`check_autocorrelation()`](https://easystats.github.io/performance/reference/check_autocorrelation.md)
  gets methods for `DHARMa` objects and objects from
  [`simulate_residuals()`](https://easystats.github.io/performance/reference/simulate_residuals.md).

- Improved documentation for printing-methods.

## performance 0.15.2

CRAN release: 2025-10-06

### Bug fixes

- Fixed failing CRAN checks, related to the latest *rstanarm* update.

## performance 0.15.1

CRAN release: 2025-08-30

### Changes

- [`display()`](https://easystats.github.io/insight/reference/display.html)
  now supports the `tinytable` format, when `format = "tt"`.

- Better handling of non-converged lavaan-models in
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md).

## performance 0.15.0

CRAN release: 2025-07-10

### New functions

- [`item_omega()`](https://easystats.github.io/performance/reference/item_omega.md),
  to calculate the McDonald’s Omega reliability coefficient.

- [`item_totalcor()`](https://easystats.github.io/performance/reference/item_discrimination.md)
  calculates the total correlation of an item with the sum of all other
  items in a scale. If `corrected = TRUE`, the total correlation is
  corrected for the number of items in the scale (which is equivalent to
  [`item_discrimination()`](https://easystats.github.io/performance/reference/item_discrimination.md)).

- Column names of
  [`item_reliability()`](https://easystats.github.io/performance/reference/item_reliability.md)
  were changed to be in line with the *easystats* naming convention and
  to be consistent with the output of other related functions.

### Changes

- [`check_itemscale()`](https://easystats.github.io/performance/reference/check_itemscale.md)
  now work with factor analysis results, from
  [`parameters::factor_analysis()`](https://easystats.github.io/parameters/reference/principal_components.html).

- [`item_reliability()`](https://easystats.github.io/performance/reference/item_reliability.md)
  now includes the item-total correlation, and information about
  Cronbach’s alpha and mean inter-item correlation in the printed
  output.

- [`cronbachs_alpha()`](https://easystats.github.io/performance/reference/cronbachs_alpha.md)
  now work with factor analysis results, from
  [`parameters::factor_analysis()`](https://easystats.github.io/parameters/reference/principal_components.html).

- Formatting of p-values in
  [`test_likelihoodratio()`](https://easystats.github.io/performance/reference/test_performance.md)
  is now consistent with formatted p-values from other functions.

- Added following methods for
  [`psych::fa()`](https://rdrr.io/pkg/psych/man/fa.html),
  [`psych::principal()`](https://rdrr.io/pkg/psych/man/principal.html),
  [`item_omega()`](https://easystats.github.io/performance/reference/item_omega.md),
  [`psych::omega()`](https://rdrr.io/pkg/psych/man/omega.html), and
  [`parameters::factor_analysis()`](https://easystats.github.io/parameters/reference/principal_components.html):
  [`check_normality()`](https://easystats.github.io/performance/reference/check_normality.md),
  [`check_residuals()`](https://easystats.github.io/performance/reference/check_residuals.md),
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md),
  and
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md).

- [`item_alpha()`](https://easystats.github.io/performance/reference/cronbachs_alpha.md)
  was added as an alias for
  [`cronbachs_alpha()`](https://easystats.github.io/performance/reference/cronbachs_alpha.md).

- Further functions get a
  [`display()`](https://easystats.github.io/insight/reference/display.html),
  [`print_md()`](https://easystats.github.io/insight/reference/display.html)
  and
  [`print_html()`](https://easystats.github.io/insight/reference/display.html)
  method.

### Bug fixes

- Fixed issue in
  [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  for binomial models with a response defined as proportion or matrix of
  successes and trials.

- [`print_md()`](https://easystats.github.io/insight/reference/display.html)
  for objects returned by
  [`check_itemscale()`](https://easystats.github.io/performance/reference/check_itemscale.md)
  now include the footer with information about Cronbach’s alpha and
  mean inter-item correlation.

## performance 0.14.0

CRAN release: 2025-05-22

### Breaking Changes

- The `"Increased SE"` column in the output of
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  was renamed into `"adj. VIF"` (=adjusted VIF). Furthermore, the
  computation of the adjusted VIF now correctly accounts for the numbers
  of levels (i.e. degrees of freedom) for factors.

### New functions

- New function
  [`check_group_variation()`](https://easystats.github.io/performance/reference/check_group_variation.md)
  to check within-/between-group variability (this function will replace
  [`check_heterogeneity_bias()`](https://easystats.github.io/performance/reference/check_heterogeneity_bias.md)
  in future releases.)

- New functions
  [`performance_reliability()`](https://easystats.github.io/performance/reference/performance_reliability.md)
  and
  [`performance_dvour()`](https://easystats.github.io/performance/reference/performance_reliability.md).
  These functions provide information about the reliability of
  group-level estimates (i.e., random effects) in mixed models.

### Changes

- Singularity checks with
  [`check_singularity()`](https://easystats.github.io/performance/reference/check_singularity.md)
  are now more efficient and also include the random effects for the
  dispersion component (from package *glmmTMB*). Furthermore, a `check`
  argument allows to check for general singularity (for the full model),
  or can return singularity checks for each random effects term
  separately.

### Bug fixes

- Fixed issue with wrong computation of pseudo-R2 for some models where
  the base-model (null model) was updated using the original data, which
  could include missing values. Now the model frame is used, ensuring
  the correct number of observations in the returned base-model, thus
  calculating the correct log-likelihood and returning the correct
  pseudo-R2.

- Fixed examples in
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md).

## performance 0.13.0

CRAN release: 2025-01-15

### Breaking changes

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  with `method = "optics"` now returns a further refined cluster
  selection, by passing the `optics_xi` argument to
  [`dbscan::extractXi()`](https://michael.hahsler.net/dbscan/reference/optics.html).

- Deprecated arguments and alias-function-names have been removed.

- Argument names in
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  that refer to plot-aesthetics (like `dot_size`) are now harmonized
  across *easystats* packages, meaning that these have been renamed.
  They now follow the pattern `aesthetic_type`, e.g. `size_dot` (instead
  of `dot_size`).

### Changes

- Increased accuracy for
  [`check_convergence()`](https://easystats.github.io/performance/reference/check_convergence.md)
  for *glmmTMB* models.

- [`r2()`](https://easystats.github.io/performance/reference/r2.md) and
  [`r2_mcfadden()`](https://easystats.github.io/performance/reference/r2_mcfadden.md)
  now support beta-binomial (non-mixed) models from package *glmmTMB*.

- An [`as.numeric()`](https://rdrr.io/r/base/numeric.html) resp.
  [`as.double()`](https://rdrr.io/r/base/double.html) method for objects
  of class `performance_roc` was added.

- Improved documentation for
  [`performance_roc()`](https://easystats.github.io/performance/reference/performance_roc.md).

### Bug fixes

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  did not warn that no numeric variables were found when only the
  response variable was numeric, but all relevant predictors were not.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  did not work for glmmTMB models when zero-inflation component was set
  to `~0`.

## performance 0.12.4

CRAN release: 2024-10-18

### Changes

- [`check_dag()`](https://easystats.github.io/performance/reference/check_dag.md)
  now also checks for colliders, and suggests removing it in the printed
  output.

- Minor revisions to the printed output of
  [`check_dag()`](https://easystats.github.io/performance/reference/check_dag.md).

### Bug fixes

- Fixed failing tests that broke due to changes in latest *glmmTMB*
  update.

## performance 0.12.3

CRAN release: 2024-09-02

### New functions

- [`check_dag()`](https://easystats.github.io/performance/reference/check_dag.md),
  to check DAGs for correct adjustment sets.

### Changes

- [`check_heterogeneity_bias()`](https://easystats.github.io/performance/reference/check_heterogeneity_bias.md)
  gets a `nested` argument. Furthermore, `by` can specify more than one
  variable, meaning that nested or cross-classified model designs can
  also be tested for heterogeneity bias.

## performance 0.12.2

CRAN release: 2024-07-18

Patch release, to ensure that *performance* runs with older version of
*datawizard* on Mac OSX with R (old-release).

## performance 0.12.1

CRAN release: 2024-07-15

### General

- [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  and
  [`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md)
  get a `null_model` argument. This can be useful when computing R2 or
  ICC for mixed models, where the internal computation of the null model
  fails, or when you already have fit the null model and want to save
  time.

- [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  and
  [`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md)
  get a `approximation` argument indicating the approximation method for
  the distribution-specific (residual) variance. See Nakagawa et
  al. 2017 for details.

- [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  and
  [`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md)
  get a `model_component` argument indicating the component for
  zero-inflation or hurdle models.

- [`performance_rmse()`](https://easystats.github.io/performance/reference/performance_rmse.md)
  (resp.
  [`rmse()`](https://easystats.github.io/performance/reference/performance_rmse.md))
  can now compute analytical and bootstrapped confidence intervals. The
  function gains following new arguments: `ci`, `ci_method` and
  `iterations`.

- New function
  [`r2_ferrari()`](https://easystats.github.io/performance/reference/r2_ferrari.md)
  to compute Ferrari & Cribari-Neto’s R2 for generalized linear models,
  in particular beta-regression.

- Improved documentation of some functions.

### Bug fixes

- Fixed issue in
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  when model contained a transformed response variable that was named
  like a valid R function name (e.g., `lm(log(lapply) ~ x)`, when data
  contained a variable named `lapply`).

- Fixed issue in
  [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  for linear models when response was transformed as ratio
  (e.g. `lm(succes/trials ~ x)`).

- Fixed issue in
  [`r2_bayes()`](https://easystats.github.io/performance/reference/r2_bayes.md)
  for mixed models from *rstanarm*.

## performance 0.12.0

CRAN release: 2024-06-08

### Breaking

- Aliases `posterior_predictive_check()` and
  `check_posterior_predictions()` for
  [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  are deprecated.

- Arguments named `group` or `group_by` will be deprecated in a future
  release. Please use `by` instead. This affects
  [`check_heterogeneity_bias()`](https://easystats.github.io/performance/reference/check_heterogeneity_bias.md)
  in *performance*.

### General

- Improved documentation and new vignettes added.

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  gets a `base_size` argument, to set the base font size for plots.

- [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  for `stanreg` and `brmsfit` models now returns plots in the usual
  style as for other models and no longer returns plots from
  [`bayesplot::pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html).

- Updated the trained model that is used to prediction distributions in
  [`check_distribution()`](https://easystats.github.io/performance/reference/check_distribution.md).

### Bug fixes

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  now falls back on normal Q-Q plots when a model is not supported by
  the DHARMa package and simulated residuals cannot be calculated.

## performance 0.11.0

CRAN release: 2024-03-22

### New supported models

- Rudimentary support for models of class `serp` from package *serp*.

### New functions

- [`simulate_residuals()`](https://easystats.github.io/performance/reference/simulate_residuals.md)
  and
  [`check_residuals()`](https://easystats.github.io/performance/reference/check_residuals.md),
  to simulate and check residuals from generalized linear (mixed)
  models. Simulating residuals is based on the DHARMa package, and
  objects returned by
  [`simulate_residuals()`](https://easystats.github.io/performance/reference/simulate_residuals.md)
  inherit from the `DHARMa` class, and thus can be used with any
  functions from the *DHARMa* package. However, there are also
  implementations in the *performance* package, such as
  [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md),
  [`check_zeroinflation()`](https://easystats.github.io/performance/reference/check_zeroinflation.md),
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  or
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md).

- Plots for
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  have been improved. The Q-Q plots are now based on simulated residuals
  from the DHARMa package for non-Gaussian models, thus providing more
  accurate and informative plots. The half-normal QQ plot for
  generalized linear models can still be obtained by setting the new
  argument `residual_type = "normal"`.

- Following functions now support simulated residuals (from
  [`simulate_residuals()`](https://easystats.github.io/performance/reference/simulate_residuals.md))
  resp. objects returned from
  [`DHARMa::simulateResiduals()`](https://florianhartig.github.io/DHARMa/reference/simulateResiduals.html):

  - [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  - [`check_zeroinflation()`](https://easystats.github.io/performance/reference/check_zeroinflation.md)
  - [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  - [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)

### General

- Improved error messages for
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  when QQ-plots cannot be created.

- [`check_distribution()`](https://easystats.github.io/performance/reference/check_distribution.md)
  is more stable for possibly sparse data.

### Bug fixes

- Fixed issue in
  [`check_normality()`](https://easystats.github.io/performance/reference/check_normality.md)
  for t-tests.

- Fixed issue in
  [`check_itemscale()`](https://easystats.github.io/performance/reference/check_itemscale.md)
  for data frame inputs, when `factor_index` was not a named vector.

## performance 0.10.9

CRAN release: 2024-02-17

### Changes

- [`r2()`](https://easystats.github.io/performance/reference/r2.md) for
  models of class `glmmTMB` without random effects now returns the
  correct r-squared value for non-mixed models.

- [`check_itemscale()`](https://easystats.github.io/performance/reference/check_itemscale.md)
  now also accepts data frames as input. In this case, `factor_index`
  must be specified, which must be a numeric vector of same length as
  number of columns in `x`, where each element is the index of the
  factor to which the respective column in `x`.

- [`check_itemscale()`](https://easystats.github.io/performance/reference/check_itemscale.md)
  gets a
  [`print_html()`](https://easystats.github.io/insight/reference/display.html)
  method.

- Clarification in the documentation of the `estimator` argument for
  [`performance_aic()`](https://easystats.github.io/performance/reference/performance_aicc.md).

- Improved plots for overdispersion-checks for negative-binomial models
  from package *glmmTMB* (affects
  [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  and
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)).

- Improved detection rates for singularity in
  [`check_singularity()`](https://easystats.github.io/performance/reference/check_singularity.md)
  for models from package *glmmTMB*.

- For model of class `glmmTMB`, deviance residuals are now used in the
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  plot.

- Improved (better to understand) error messages for
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md),
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  and
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  for models with non-numeric response variables.

- [`r2_kullback()`](https://easystats.github.io/performance/reference/r2_kullback.md)
  now gives an informative error for non-supported models.

### Bug fixes

- Fixed issue in
  [`binned_residuals()`](https://easystats.github.io/performance/reference/binned_residuals.md)
  for models with binary outcome, where in rare occasions empty bins
  could occur.

- [`performance_score()`](https://easystats.github.io/performance/reference/performance_score.md)
  should no longer fail for models where scoring rules can’t be
  calculated. Instead, an informative message is returned.

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  now properly accept the `percentage_central` argument when using the
  `"mcd"` method.

- Fixed edge cases in
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  and
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  for models with response variables of classes `Date`, `POSIXct`,
  `POSIXlt` or `difftime`.

- Fixed issue with
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  for models of package *quantreg*.

## performance 0.10.8

CRAN release: 2023-10-30

### Changes

- Changed behaviour of
  [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  for models from binomial family, to get comparable plots for different
  ways of outcome specification. Now, if the outcome is a proportion, or
  defined as matrix of trials and successes, the produced plots are the
  same (because the models should be the same, too).

### Bug fixes

- Fixed CRAN check errors.

- Fixed issue with
  [`binned_residuals()`](https://easystats.github.io/performance/reference/binned_residuals.md)
  for models with binomial family, where the outcome was a proportion.

## performance 0.10.7

CRAN release: 2023-10-27

### Breaking changes

- [`binned_residuals()`](https://easystats.github.io/performance/reference/binned_residuals.md)
  gains a few new arguments to control the residuals used for the test,
  as well as different options to calculate confidence intervals
  (namely, `ci_type`, `residuals`, `ci` and `iterations`). The default
  values to compute binned residuals have changed. Default residuals are
  now “deviance” residuals (and no longer “response” residuals). Default
  confidence intervals are now “exact” intervals (and no longer based on
  Gaussian approximation). Use `ci_type = "gaussian"` and
  `residuals = "response"` to get the old defaults.

### Changes to functions

- [`binned_residuals()`](https://easystats.github.io/performance/reference/binned_residuals.md) -
  like
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md) -
  gains a `show_dots` argument to show or hide data points that lie
  inside error bounds. This is particular useful for models with many
  observations, where generating the plot would be very slow.

## performance 0.10.6

### General

- Support for `nestedLogit` models.

### Changes to functions

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  for method `"ics"` now detects number of available cores for parallel
  computing via the `"mc.cores"` option. This is more robust than the
  previous method, which used
  [`parallel::detectCores()`](https://rdrr.io/r/parallel/detectCores.html).
  Now you should set the number of cores via `options(mc.cores = 4)`.

### Bug fixes

- Fixed issues is
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  for models that used data sets with variables of class
  `"haven_labelled"`.

## performance 0.10.5

CRAN release: 2023-09-12

### Changes to functions

- More informative message for `test_*()` functions that “nesting” only
  refers to fixed effects parameters and currently ignores random
  effects when detecting nested models.

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  for `"ICS"` method is now more stable and less likely to fail.

- [`check_convergence()`](https://easystats.github.io/performance/reference/check_convergence.md)
  now works for *parsnip* `_glm` models.

### Bug fixes

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  did not work for hurdle- or zero-inflated models of package *pscl*
  when model had no explicitly defined formula for the zero-inflation
  model.

## performance 0.10.4

CRAN release: 2023-06-02

### Changes to functions

- [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  and
  [`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md)
  gain a `ci_method` argument, to either calculate confidence intervals
  using [`boot::boot()`](https://rdrr.io/pkg/boot/man/boot.html)
  (instead of `lmer::bootMer()`) when `ci_method = "boot"` or analytical
  confidence intervals (`ci_method = "analytical"`). Use
  `ci_method = "boot"` when the default method fails to compute
  confidence intervals and use `ci_method = "analytical"` if
  bootstrapped intervals cannot be calculated at all. Note that the
  default computation method is preferred.

- [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  accepts a `bandwidth` argument (smoothing bandwidth), which is passed
  down to the [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
  methods density-estimation.

- [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  gains a `type` argument, which is passed down to the
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method to
  change plot-type (density or discrete dots/intervals). By default,
  `type` is set to `"default"` for models without discrete outcomes, and
  else `type = "discrete_interval"`.

- [`performance_accuracy()`](https://easystats.github.io/performance/reference/performance_accuracy.md)
  now includes confidence intervals, and reports those by default (the
  standard error is no longer reported, but still included).

### Bug fixes

- Fixed issue in
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  for *fixest* models that used `i()` to create interactions in
  formulas.

## performance 0.10.3

CRAN release: 2023-04-07

### New functions

- [`item_discrimination()`](https://easystats.github.io/performance/reference/item_discrimination.md),
  to calculate the discrimination of a scale’s items.

### Support for new models

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md),
  [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md),
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  and [`r2()`](https://easystats.github.io/performance/reference/r2.md)
  now work with objects of class `fixest_multi`
  ([@etiennebacher](https://github.com/etiennebacher),
  [\#554](https://github.com/easystats/performance/issues/554)).

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  can now return the “Weak instruments” statistic and p-value for models
  of class `ivreg` with `metrics = "weak_instruments"`
  ([@etiennebacher](https://github.com/etiennebacher),
  [\#560](https://github.com/easystats/performance/issues/560)).

- Support for `mclogit` models.

### Changes to functions

- `test_*()` functions now automatically fit a null-model when only one
  model objects was provided for testing multiple models.

- Warnings in
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  for unsupported objects of class `BFBayesFactor` can now be suppressed
  with `verbose = FALSE`.

- [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  no longer fails with issues when `re_formula = NULL` for mixed models,
  but instead gives a warning and tries to compute posterior predictive
  checks with `re_formuka = NA`.

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  now also works for meta-analysis models from packages *metafor* and
  *meta*.

- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) for
  [`performance::check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  no longer produces a normal QQ plot for GLMs. Instead, it now shows a
  half-normal QQ plot of the absolute value of the standardized deviance
  residuals.

### Bug fixes

- Fixed issue in [`print()`](https://rdrr.io/r/base/print.html) method
  for
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md),
  which could mix up the correct order of parameters.

## performance 0.10.2

CRAN release: 2023-01-12

### General

- Revised usage of
  [`insight::get_data()`](https://easystats.github.io/insight/reference/get_data.html)
  to meet forthcoming changes in the *insight* package.

### Changes to functions

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now accepts `NULL` for the `ci` argument.

### Bug fixes

- Fixed issue in
  [`item_difficulty()`](https://easystats.github.io/performance/reference/item_difficulty.md)
  with detecting the maximum values of an item set. Furthermore,
  [`item_difficulty()`](https://easystats.github.io/performance/reference/item_difficulty.md)
  gets a `maximum_value` argument in case no item contains the maximum
  value due to missings.

## performance 0.10.1

CRAN release: 2022-11-25

### General

- Minor improvements to the documentation.

### Changes to functions

- [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  and
  [`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md)
  get `ci` and `iterations` arguments, to compute confidence intervals
  for the ICC resp. R2, based on bootstrapped sampling.

- [`r2()`](https://easystats.github.io/performance/reference/r2.md) gets
  `ci`, to compute (analytical) confidence intervals for the R2.

- The model underlying
  [`check_distribution()`](https://easystats.github.io/performance/reference/check_distribution.md)
  was now also trained to detect cauchy, half-cauchy and inverse-gamma
  distributions.

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  now allows to include the ICC for Bayesian models.

### Bug fixes

- `verbose` didn’t work for
  [`r2_bayes()`](https://easystats.github.io/performance/reference/r2_bayes.md)
  with `BFBayesFactor` objects.

- Fixed issues in
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  for models with convergence issues that lead to `NA` values in
  residuals.

- Fixed bug in `check_outliers` whereby passing multiple elements to the
  threshold list generated an error
  ([\#496](https://github.com/easystats/performance/issues/496)).

- [`test_wald()`](https://easystats.github.io/performance/reference/test_performance.md)
  now warns the user about inappropriate F test and calls
  [`test_likelihoodratio()`](https://easystats.github.io/performance/reference/test_performance.md)
  for binomial models.

- Fixed edge case for usage of `parellel::detectCores()` in
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md).

## performance 0.10.0

CRAN release: 2022-10-03

### Breaking Change

- The minimum needed R version has been bumped to `3.6`.

- The alias `performance_lrt()` was removed. Use
  [`test_lrt()`](https://easystats.github.io/performance/reference/test_performance.md)
  resp.
  [`test_likelihoodratio()`](https://easystats.github.io/performance/reference/test_performance.md).

### New functions

- Following functions were moved from package *parameters* to
  *performance*:
  [`check_sphericity_bartlett()`](https://easystats.github.io/performance/reference/check_factorstructure.md),
  [`check_kmo()`](https://easystats.github.io/performance/reference/check_factorstructure.md),
  [`check_factorstructure()`](https://easystats.github.io/performance/reference/check_factorstructure.md)
  and
  [`check_clusterstructure()`](https://easystats.github.io/performance/reference/check_clusterstructure.md).

### Changes to functions

- [`check_normality()`](https://easystats.github.io/performance/reference/check_normality.md),
  [`check_homogeneity()`](https://easystats.github.io/performance/reference/check_homogeneity.md)
  and
  [`check_symmetry()`](https://easystats.github.io/performance/reference/check_symmetry.md)
  now works for `htest` objects.

- Print method for
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  changed significantly: now states the methods, thresholds, and
  variables used, reports outliers per variable (for univariate methods)
  as well as any observation flagged for several variables/methods.
  Includes a new optional ID argument to add along the row number in the
  output ([@rempsyc](https://github.com/rempsyc)
  [\#443](https://github.com/easystats/performance/issues/443)).

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  now uses more conventional outlier thresholds. The `IQR` and
  confidence interval methods now gain improved distance scores that are
  continuous instead of discrete.

### Bug Fixes

- Fixed wrong *z*-score values when using a vector instead of a data
  frame in
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  ([\#476](https://github.com/easystats/performance/issues/476)).

- Fixed
  [`cronbachs_alpha()`](https://easystats.github.io/performance/reference/cronbachs_alpha.md)
  for objects from `parameters::principal_component()`.

## performance 0.9.2

CRAN release: 2022-08-10

### General

- [`print()`](https://rdrr.io/r/base/print.html) methods for
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  and
  [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  get a `layout` argument, which can be `"horizontal"` (default) or
  `"vertical"`, to switch the layout of the printed table.

- Improved speed performance for
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  and some other `performance_*()` functions.

- Improved support for models of class `geeglm`.

### Changes to functions

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  gains a `show_dots` argument, to show or hide data points. This is
  particular useful for models with many observations, where generating
  the plot would be very slow.

### Bug Fixes

- Fixes wrong column names in
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  output for `kmeans` objects
  ([\#453](https://github.com/easystats/performance/issues/453))

## performance 0.9.1

CRAN release: 2022-06-20

### Breaking

- The formerly “conditional” ICC in
  [`icc()`](https://easystats.github.io/performance/reference/icc.md) is
  now named “unadjusted” ICC.

### New functions

- [`performance_cv()`](https://easystats.github.io/performance/reference/performance_cv.md)
  for cross-validated model performance.

### Support for new models

- Added support for models from package *estimator*.

### Changes to functions

- [`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md)
  gets a [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
  method.

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  now also works for models of classes `gls` and `lme`. As a
  consequence,
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  will no longer fail for these models.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now includes the confidence intervals for the VIFs and tolerance
  values.

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  now also includes within-subject R2 measures, where applicable.

- Improved handling of random effects in
  [`check_normality()`](https://easystats.github.io/performance/reference/check_normality.md)
  (i.e. when argument `effects = "random"`).

### Bug fixes

- [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  did not work for GLMs with matrix-response.

- [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  did not work for logistic regression models (i.e. models with binary
  response) from package *glmmTMB*

- [`item_split_half()`](https://easystats.github.io/performance/reference/item_split_half.md)
  did not work when the input data frame or matrix only contained two
  columns.

- Fixed wrong computation of `BIC` in
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  when models had transformed response values.

- Fixed issues in
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  for GLMs with matrix-response.

## performance 0.9.0

CRAN release: 2022-03-30

### New functions

- [`check_concurvity()`](https://easystats.github.io/performance/reference/check_collinearity.md),
  which returns GAM concurvity measures (comparable to collinearity
  checks).

### Changes to functions

#### Check functions

- [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md),
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  and
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  now support (mixed) regression models from `BayesFactor`.

- [`check_zeroinflation()`](https://easystats.github.io/performance/reference/check_zeroinflation.md)
  now also works for
  [`lme4::glmer.nb()`](https://rdrr.io/pkg/lme4/man/glmer.nb.html)
  models.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  better supports GAM models.

#### Test functions

- [`test_performance()`](https://easystats.github.io/performance/reference/test_performance.md)
  now calls
  [`test_lrt()`](https://easystats.github.io/performance/reference/test_performance.md)
  or
  [`test_wald()`](https://easystats.github.io/performance/reference/test_performance.md)
  instead of
  [`test_vuong()`](https://easystats.github.io/performance/reference/test_performance.md)
  when package *CompQuadForm* is missing.

- [`test_performance()`](https://easystats.github.io/performance/reference/test_performance.md)
  and
  [`test_lrt()`](https://easystats.github.io/performance/reference/test_performance.md)
  now compute the corrected log-likelihood when models with transformed
  response variables (such as log- or sqrt-transformations) are passed
  to the functions.

#### Model performance functions

- [`performance_aic()`](https://easystats.github.io/performance/reference/performance_aicc.md)
  now corrects the AIC value for models with transformed response
  variables. This also means that comparing models using
  [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  allows comparisons of AIC values for models with and without
  transformed response variables.

- Also,
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  now corrects both AIC and BIC values for models with transformed
  response variables.

#### Plotting and printing

- The [`print()`](https://rdrr.io/r/base/print.html) method for
  [`binned_residuals()`](https://easystats.github.io/performance/reference/binned_residuals.md)
  now prints a short summary of the results (and no longer generates a
  plot). A [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
  method was added to generate plots.

- The [`plot()`](https://rdrr.io/r/graphics/plot.default.html) output
  for
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  was revised:

  - For binomial models, the constant variance plot was omitted, and a
    binned residuals plot included.

  - The density-plot that showed normality of residuals was replaced by
    the posterior predictive check plot.

### Bug fixes

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  for models from *lme4* did not report AICc when requested.

- [`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md)
  messed up order of group levels when `by_group` was `TRUE`.

## performance 0.8.0

CRAN release: 2021-10-01

### Breaking Changes

- The `ci`-level in
  [`r2()`](https://easystats.github.io/performance/reference/r2.md) for
  Bayesian models now defaults to `0.95`, to be in line with the latest
  changes in the *bayestestR* package.

- S3-method dispatch for
  [`pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html)
  was revised, to avoid problems with the *bayesplot* package, where the
  generic is located.

### General

- Minor revisions to wording for messages from some of the
  check-functions.

- `posterior_predictive_check()` and
  [`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md)
  were added as aliases for
  [`pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html).

### New functions

- [`check_multimodal()`](https://easystats.github.io/performance/reference/check_multimodal.md)
  and
  [`check_heterogeneity_bias()`](https://easystats.github.io/performance/reference/check_heterogeneity_bias.md).
  These functions will be removed from the *parameters* packages in the
  future.

### Changes to functions

- [`r2()`](https://easystats.github.io/performance/reference/r2.md) for
  linear models can now compute confidence intervals, via the `ci`
  argument.

### Bug fixes

- Fixed issues in
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  for Bayesian models.

- Fixed issue in
  [`pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html)
  for models with transformed response variables, so now predictions and
  observed response values are on the same (transformed) scale.

## performance 0.7.3

CRAN release: 2021-07-21

### Changes to functions

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  has new `ci` (or `hdi`, `eti`) method to filter based on
  Confidence/Credible intervals.

- [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  now also accepts a list of model objects.

- [`performance_roc()`](https://easystats.github.io/performance/reference/performance_roc.md)
  now also works for binomial models from other classes than *glm*.

- Several functions, like
  [`icc()`](https://easystats.github.io/performance/reference/icc.md) or
  [`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md),
  now have an
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) method.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  now correctly handles objects from forthcoming *afex* update.

## performance 0.7.2

CRAN release: 2021-05-17

### New functions

- [`performance_mae()`](https://easystats.github.io/performance/reference/performance_mae.md)
  to calculate the mean absolute error.

### Bug fixes

- Fixed issue with `"data length differs from size of matrix"` warnings
  in examples in forthcoming R 4.2.

- Fixed issue in
  [`check_normality()`](https://easystats.github.io/performance/reference/check_normality.md)
  for models with sample size larger than

5.000 observations.

- Fixed issue in
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  for *glmmTMB* models.

- Fixed issue in
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  for *glmmTMB* models with zero-inflation, where the zero-inflated
  model was an intercept-only model.

## performance 0.7.1

CRAN release: 2021-04-09

### New supported models

- Add support for `model_fit` (*tidymodels*).

- `model_performance` supports *kmeans* models.

### General

- Give more informative warning when
  [`r2_bayes()`](https://easystats.github.io/performance/reference/r2_bayes.md)
  for *BFBayesFactor* objects can’t be calculated.

- Several `check_*()` functions now return informative messages for
  invalid model types as input.

- [`r2()`](https://easystats.github.io/performance/reference/r2.md)
  supports `mhurdle` (*mhurdle*) models.

- Added [`print()`](https://rdrr.io/r/base/print.html) methods for more
  classes of
  [`r2()`](https://easystats.github.io/performance/reference/r2.md).

- The
  [`performance_roc()`](https://easystats.github.io/performance/reference/performance_roc.md)
  and
  [`performance_accuracy()`](https://easystats.github.io/performance/reference/performance_accuracy.md)
  functions unfortunately had spelling mistakes in the output columns:
  *Sensitivity* was called *Sensivity* and *Specificity* was called
  *Specifity*. We think these are understandable mistakes :-)

### Changes to functions

#### `check_model()`

- [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  gains more arguments, to customize plot appearance.

- Added option to detrend QQ/PP plots in
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md).

#### `model_performance()`

- The `metrics` argument from
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  and
  [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  gains a `"AICc"` option, to also compute the 2nd order AIC.

- `"R2_adj"` is now an explicit option in the `metrics` argument from
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  and
  [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md).

#### Other functions

- The default-method for
  [`r2()`](https://easystats.github.io/performance/reference/r2.md) now
  tries to compute an r-squared for all models that have no specific
  [`r2()`](https://easystats.github.io/performance/reference/r2.md)-method
  yet, by using following formula:
  `1-sum((y-y_hat)^2)/sum((y-y_bar)^2))`

- The column name `Parameter` in
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  is now more appropriately named `Term`.

### Bug fixes

- [`test_likelihoodratio()`](https://easystats.github.io/performance/reference/test_performance.md)
  now correctly sorts models with identical fixed effects part, but
  different other model parts (like zero-inflation).

- Fixed incorrect computation of models from inverse-Gaussian families,
  or Gaussian families fitted with
  [`glm()`](https://rdrr.io/r/stats/glm.html).

- Fixed issue in
  [`performance_roc()`](https://easystats.github.io/performance/reference/performance_roc.md)
  for models where outcome was not 0/1 coded.

- Fixed issue in
  [`performance_accuracy()`](https://easystats.github.io/performance/reference/performance_accuracy.md)
  for logistic regression models when `method = "boot"`.

- [`cronbachs_alpha()`](https://easystats.github.io/performance/reference/cronbachs_alpha.md)
  did not work for `matrix`-objects, as stated in the docs. It now does.

## performance 0.7.0

CRAN release: 2021-02-03

### General

- Roll-back R dependency to R \>= 3.4.

### Breaking Changes

- [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  doesn’t return the models’ Bayes Factors, now returned by
  [`test_performance()`](https://easystats.github.io/performance/reference/test_performance.md)
  and
  [`test_bf()`](https://easystats.github.io/performance/reference/test_performance.md).

### New functions to test or compare models

- [`test_vuong()`](https://easystats.github.io/performance/reference/test_performance.md),
  to compare models using Vuong’s (1989) Test.

- [`test_bf()`](https://easystats.github.io/performance/reference/test_performance.md),
  to compare models using Bayes factors.

- [`test_likelihoodratio()`](https://easystats.github.io/performance/reference/test_performance.md)
  as an alias for `performance_lrt()`.

- [`test_wald()`](https://easystats.github.io/performance/reference/test_performance.md),
  as a rough approximation for the LRT.

- [`test_performance()`](https://easystats.github.io/performance/reference/test_performance.md),
  to run the most relevant and appropriate tests based on the input.

### Changes to functions

#### `performance_lrt()`

- `performance_lrt()` get an alias
  [`test_likelihoodratio()`](https://easystats.github.io/performance/reference/test_performance.md).

- Does not return AIC/BIC now (as they are not related to LRT *per se*
  and can be easily obtained with other functions).

- Now contains a column with the difference in degrees of freedom
  between models.

- Fixed column names for consistency.

#### `model_performance()`

- Added more diagnostics to models of class `ivreg`.

#### Other functions

- Revised computation of
  [`performance_mse()`](https://easystats.github.io/performance/reference/performance_mse.md),
  to ensure that it’s always based on response residuals.

- [`performance_aic()`](https://easystats.github.io/performance/reference/performance_aicc.md)
  is now more robust.

### Bug fixes

- Fixed issue in
  [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  and
  [`variance_decomposition()`](https://easystats.github.io/performance/reference/icc.md)
  for multivariate response models, where not all model parts contained
  random effects.

- Fixed issue in
  [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  with duplicated rows.

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  no longer breaks for models with rank deficient model matrix, but
  gives a warning instead.

- Fixed issue in
  [`check_homogeneity()`](https://easystats.github.io/performance/reference/check_homogeneity.md)
  for `method = "auto"`, which wrongly tested the response variable, not
  the residuals.

- Fixed issue in
  [`check_homogeneity()`](https://easystats.github.io/performance/reference/check_homogeneity.md)
  for edge cases where predictor had non-syntactic names.

## performance 0.6.1

CRAN release: 2020-12-09

### General

- [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  gains a `verbose` argument, to toggle warnings and messages.

### Bug fixes

- Fixed examples, now using suggested packages only conditionally.

## performance 0.6.0

CRAN release: 2020-12-01

### General

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  now supports `margins`, `gamlss`, `stanmvreg` and `semLme`.

### New functions

- [`r2_somers()`](https://easystats.github.io/performance/reference/r2_somers.md),
  to compute Somers’ Dxy rank-correlation as R2-measure for logistic
  regression models.

- [`display()`](https://easystats.github.io/insight/reference/display.html),
  to print output from package-functions into different formats.
  [`print_md()`](https://easystats.github.io/insight/reference/display.html)
  is an alias for `display(format = "markdown")`.

### Changes to functions

#### `model_performance()`

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  is now more robust and doesn’t fail if an index could not be computed.
  Instead, it returns all indices that were possible to calculate.

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  gains a default-method that catches all model objects not previously
  supported. If model object is also not supported by the
  default-method, a warning is given.

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  for metafor-models now includes the degrees of freedom for Cochran’s
  Q.

#### Other functions

- [`performance_mse()`](https://easystats.github.io/performance/reference/performance_mse.md)
  and
  [`performance_rmse()`](https://easystats.github.io/performance/reference/performance_rmse.md)
  now always try to return the (R)MSE on the response scale.

- [`performance_accuracy()`](https://easystats.github.io/performance/reference/performance_accuracy.md)
  now accepts all types of linear or logistic regression models, even if
  these are not of class `lm` or `glm`.

- [`performance_roc()`](https://easystats.github.io/performance/reference/performance_roc.md)
  now accepts all types of logistic regression models, even if these are
  not of class `glm`.

- [`r2()`](https://easystats.github.io/performance/reference/r2.md) for
  mixed models and
  [`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md)
  gain a `tolerance`-argument, to set the tolerance level for
  singularity checks when computing random effect variances for the
  conditional r-squared.

### Bug fixes

- Fixed issue in
  [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  introduced in the last update that make `lme`-models fail.

- Fixed issue in
  [`performance_roc()`](https://easystats.github.io/performance/reference/performance_roc.md)
  for models with factors as response.

## performance 0.5.1

CRAN release: 2020-10-29

### Breaking changes

- Column names for
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  and
  [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  were changed to be in line with the *easystats* naming convention:
  `LOGLOSS` is now `Log_loss`, `SCORE_LOG` is `Score_log` and
  `SCORE_SPHERICAL` is now `Score_spherical`.

### New functions

- [`r2_posterior()`](https://easystats.github.io/performance/reference/r2_bayes.md)
  for Bayesian models to obtain posterior distributions of R-squared.

### Changes to functions

- [`r2_bayes()`](https://easystats.github.io/performance/reference/r2_bayes.md)
  works with Bayesian models from `BayesFactor` (
  [\#143](https://github.com/easystats/performance/issues/143) ).

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  works with Bayesian models from `BayesFactor` (
  [\#150](https://github.com/easystats/performance/issues/150) ).

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  now also includes the residual standard deviation.

- Improved formatting for Bayes factors in
  [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md).

- [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  with `rank = TRUE` doesn’t use the `BF` values when `BIC` are present,
  to prevent “double-dipping” of the BIC values
  ([\#144](https://github.com/easystats/performance/issues/144)).

- The `method` argument in
  [`check_homogeneity()`](https://easystats.github.io/performance/reference/check_homogeneity.md)
  gains a `"levene"` option, to use Levene’s Test for homogeneity.

### Bug fixes

- Fix bug in
  [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  when `...` arguments were function calls to regression objects,
  instead of direct function calls.

## performance 0.5.0

CRAN release: 2020-09-12

### General

- [`r2()`](https://easystats.github.io/performance/reference/r2.md) and
  [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  support `semLME` models (package *smicd*).

- [`check_heteroscedasticity()`](https://easystats.github.io/performance/reference/check_heteroscedasticity.md)
  should now also work with zero-inflated mixed models from *glmmTMB*
  and *GLMMadpative*.

- [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md)
  now returns a logical vector. Original numerical vector is still
  accessible via [`as.numeric()`](https://rdrr.io/r/base/numeric.html).

### New functions

- [`pp_check()`](https://mc-stan.org/bayesplot/reference/pp_check.html)
  to compute posterior predictive checks for frequentist models.

### Bug fixes

- Fixed issue with incorrect labeling of groups from
  [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  when `by_group = TRUE`.

- Fixed issue in
  [`check_heteroscedasticity()`](https://easystats.github.io/performance/reference/check_heteroscedasticity.md)
  for mixed models where sigma could not be calculated in a
  straightforward way.

- Fixed issues in
  [`check_zeroinflation()`](https://easystats.github.io/performance/reference/check_zeroinflation.md)
  for [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html).

- Fixed CRAN check issues.

## performance 0.4.8

CRAN release: 2020-07-27

### General

- Removed suggested packages that have been removed from CRAN.

### Changes to functions

- [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  now also computes a “classical” ICC for `brmsfit` models. The former
  way of calculating an “ICC” for `brmsfit` models is now available as
  new function called
  [`variance_decomposition()`](https://easystats.github.io/performance/reference/icc.md).

### Bug fixes

- Fix issue with new version of *bigutilsr* for
  [`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md).

- Fix issue with model order in `performance_lrt()`.

## performance 0.4.7

CRAN release: 2020-06-14

### General

- Support for models from package *mfx*.

### Changes to functions

- [`model_performance.rma()`](https://easystats.github.io/performance/reference/model_performance.rma.md)
  now includes results from heterogeneity test for meta-analysis
  objects.

- [`check_normality()`](https://easystats.github.io/performance/reference/check_normality.md)
  now also works for mixed models (with the limitation that studentized
  residuals are used).

- [`check_normality()`](https://easystats.github.io/performance/reference/check_normality.md)
  gets an `effects`-argument for mixed models, to check random effects
  for normality.

### Bug fixes

- Fixed issue in
  [`performance_accuracy()`](https://easystats.github.io/performance/reference/performance_accuracy.md)
  for binomial models when response variable had non-numeric factor
  levels.

- Fixed issues in
  [`performance_roc()`](https://easystats.github.io/performance/reference/performance_roc.md),
  which printed 1 - AUC instead of AUC.

## performance 0.4.6

CRAN release: 2020-05-03

### General

- Minor revisions to
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  to meet changes in *mlogit* package.

- Support for `bayesx` models.

### Changes to functions

- [`icc()`](https://easystats.github.io/performance/reference/icc.md)
  gains a `by_group` argument, to compute ICCs per different group
  factors in mixed models with multiple levels or cross-classified
  design.

- [`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md)
  gains a `by_group` argument, to compute explained variance at
  different levels (following the variance-reduction approach by Hox
  2010).

- `performance_lrt()` now works on *lavaan* objects.

### Bug fixes

- Fix issues in some functions for models with logical dependent
  variable.

- Fix bug in
  [`check_itemscale()`](https://easystats.github.io/performance/reference/check_itemscale.md),
  which caused multiple computations of skewness statistics.

- Fix issues in
  [`r2()`](https://easystats.github.io/performance/reference/r2.md) for
  *gam* models.

## performance 0.4.5

CRAN release: 2020-03-28

### General

- [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
  and [`r2()`](https://easystats.github.io/performance/reference/r2.md)
  now support *rma*-objects from package *metafor*, *mlm* and *bife*
  models.

### Changes to functions

- [`compare_performance()`](https://easystats.github.io/performance/reference/compare_performance.md)
  gets a `bayesfactor` argument, to include or exclude the Bayes factor
  for model comparisons in the output.

- Added `r2.aov()`.

### Bug fixes

- Fixed issue in
  [`performance_aic()`](https://easystats.github.io/performance/reference/performance_aicc.md)
  for models from package *survey*, which returned three different AIC
  values. Now only the AIC value is returned.

- Fixed issue in
  [`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md)
  for *glmmTMB* models when zero-inflated formula only had one
  predictor.

- Fixed issue in
  [`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
  for *lme* models.

- Fixed issue in
  [`check_distribution()`](https://easystats.github.io/performance/reference/check_distribution.md)
  for *brmsfit* models.

- Fixed issue in
  [`check_heteroscedasticity()`](https://easystats.github.io/performance/reference/check_heteroscedasticity.md)
  for *aov* objects.

- Fixed issues for *lmrob* and *glmrob* objects.
