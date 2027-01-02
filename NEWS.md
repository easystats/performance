# performance (devel)

## New functions

* New function `r2_prediction()` calculates R2 from predicted and observed values.
  It gives the same value for models with and without an intercept term in
  the formula (#491).

* New function `test_clusters()` uses the `matchednull` package to compare a
  selected cluster count with the counts obtained from matched-null data that
  keep the observed margins and approximately the observed correlations. It
  reports one of three outcomes (no detected excess, departure from the
  reference model, below the reference range) and validates the return values of
  the clustering function.

* New function `test_random()` tests each random effects term of `lmerMod`,
  `glmerMod` and `glmmTMB` models with a likelihood ratio test against the model
  without the term, and reports p-values that account for the boundary of the
  parameter space (#88).

* New function `test_rmsea_equivalence()` tests whether the RMSEA of a *lavaan*
  model is below tolerance thresholds (equivalence test) (#614).

* New function `r2_multilevel()`, which returns the proportional reduction in
  variance at level 1 and level 2 of linear mixed models with one grouping
  factor, using the measures of Snijders and Bosker and of Raudenbush and Bryk
  (#334).

* New function `test_r2()`, which compares the R2 of nested linear models in
  sequential order. It returns the change in R2, a bootstrap confidence interval
  of the change, and the F-test (#28).

* New function `item_guttman()` computes Guttman's lambda 1 to 6 reliability
  coefficients (lambda 3 is Cronbach's alpha) for a set of items (#96).

* New `sqrt()` methods for the output of `r2()` and `model_performance()`
  transform R2 values into multiple correlations R (#371).

## Changes

* `check_normality()` for `afex_aov` objects gets an `effects` argument. With
  `effects = "random"`, it tests the normality of the random deviations of each
  error stratum of ANOVAs with within-subjects factors (#577).

* `check_normality()` stores the data for its Q-Q plot in the `qq` attribute,
  the same data that `check_model(residual_type = "normal")` uses: signed
  residuals against normal quantiles for linear models, and absolute deviance
  residuals against half-normal quantiles for other families. P-values do not
  change (#1146).

* `r2_nakagawa(by_group = TRUE)` is faster for generalized linear mixed models,
  because it fits the null model once. Before, it fitted the null model three
  times.

* `check_autocorrelation()` is faster for small samples and needs less memory
  for large samples. For 2,000 observations, the time decreased from 0.15 to
  0.05 seconds. For 100,000 observations, the peak memory decreased from 4.6 to
  0.5 GB. The results do not change.

* The documentation of `r2()` explains when R2 values are comparable and
  suggests prediction metrics for comparisons across families (#332).

* `r2()` for non-mixed *glmmTMB* models with a dispersion model warns that the
  effects of the dispersion model are ignored (#435).

* `check_model()` supports `lavaan` models. It reports Mardia's tests of
  multivariate normality, multivariate outliers (Mahalanobis distance), and
  standardized residual covariances (#128).

* `performance_cv()` supports `glm` models and has a new metric `"Deviance"`,
  the mean deviance of the held-out observations (#413).

* `check_predictions()` and `check_model()` work for *sdmTMB* models, and
  `check_overdispersion()` supports them using simulated residuals (#800).

* `compare_performance()` orders columns with
  `insight::standardize_column_order()`. This needs a version of *insight* that
  has the method for `compare_performance` objects (#502).

* The QQ data of `check_model()` have an `Index` column with the position of the
  observation of each residual in the model data, and the row names are the
  observation names of the residuals. Before, the row names came from the sorted
  fitted values (#849).

* `check_autocorrelation()` stores the residual autocorrelation function in the
  `acf` attribute and gains a `maximum_lag` argument. `plot()` draws the
  residual autocorrelogram with the *see* package (#274).

* `check_predictions()` supports models fit with *parsnip* by checking the
  underlying model (easystats/easystats#452).

* `check_predictions()` supports `multinom` models from package *nnet* and
  `bracl` models from package *brglm2*. Responses are simulated by drawing one
  category per observation from the fitted class probabilities
  (easystats/easystats#452).

* `check_model()`, `check_outliers()` and `check_predictions()` support models
  of class `nls`. Cook's distance uses the hat values from `hatvalues()`, and
  `check_predictions()` draws responses from a normal distribution around the
  fitted values (#327).

* `check_model()`, `check_predictions()` and `model_performance()` support
  models from `rethinking::ulam()`. `check_predictions()` simulates the outcome
  with `rethinking::sim()`, `check_model()` shows the posterior predictive
  check, and `model_performance()` reports ELPD, LOOIC and WAIC for models
  fitted with `log_lik = TRUE` (#412).

* `check_zeroinflation()` gets a `weighted` argument that weights observed and
  predicted zero counts by the prior weights of the model (#475).

* The package license changed from GPL-3 to MIT (#368).

* `check_model()` for *brms* models that cannot be converted to frequentist
  models now also returns the outlier check, which uses Pareto k values from
  `loo()`, in addition to the posterior predictive check and the check for
  multicollinearity (#461).

* `test_vuong()` gives an informative error for mixed models. Vuong's test
  assumes independent observations, and it previously failed with an error from
  `CompQuadForm::imhof()`. `test_performance()` has no `test` argument. For
  mixed models, it skips Vuong's test and reports the Bayes factor only (#186).

* `r2_nagelkerke()` for `DirichletRegModel` models uses an intercept-only null
  model for all components (requires a version of *insight* with `null_model()`
  support for these models). It returns `NULL` with a warning when the null
  log-likelihood is non-negative, which is the usual case for Dirichlet models
  because the log-likelihood is a log density. Use `r2_coxsnell()` instead
  (#683).

* `r2()` for `DirichletRegModel` models returns the pseudo-R2 of Riera et al.
  (2025), the squared correlation between observed and fitted proportions,
  averaged across response categories. The values per category are returned as
  `R2_categories`. `r2_mcfadden()` supports `DirichletRegModel` models (#683).

* `r2_mcfadden()` returns `NA` with a warning when the log-likelihood of the
  model or of the null model is not negative, because McFadden's R2 is undefined
  then. This affects models with positive log-likelihoods, such as Dirichlet or
  Gaussian models with small residual variance (#683).

* `model_performance()`, `performance_logloss()`, `performance_score()`,
  `r2_tjur()`, and `binned_residuals()` work for binary models from
  `rms::lrm()`, and `check_model()` shows the binned residuals plot for them
  (#471). This requires a version of *insight* with `get_residuals()` support
  for `lrm` models.

* `check_predictions()` and the `"pp_check"` panel of `check_model()` support
  linear mixed models from package *nlme* (`lme`). Responses are simulated from
  the fixed effects, new random effects and the residual variance. Models with
  `correlation` or `weights` structures give an error (#499).
* `check_model()` stops with an informative error naming the model class when no
  check can be computed, e.g., for `glmnet` models, instead of failing with a
  viewport error (#301).

* `check_normality()` supports `stanreg` and `brmsfit` models (#354). For
  `stanreg`, the residuals are based on the posterior medians of the
  coefficients, and for `brmsfit`, on the posterior mean of the expected
  response. Before, `check_normality()` failed for `brmsfit` objects.

* `check_model()` no longer refits Bayesian models with `prior_PD = TRUE` and no
  longer requires prior samples for `brmsfit` objects. The refit result was not
  used by any plot (#354).

* `r2()` and `model_performance()` for quantile regression models from package
  *quantreg* (`rq` and `rqs`) report the R1 of Koenker and Machado (1999), which
  compares the check loss of the model with that of the intercept-only model at
  the same quantile. They previously reported a squared-error R2, which is not a
  quantile regression measure. `rqs` objects give one value per quantile. The
  value is returned as `R2`, so that functions that use the `R2` column find it,
  and the printed output labels it R1.

* `r2()` and `model_performance()` for `svyglm` models no longer report an
  adjusted R2, because the design degrees of freedom gave invalid values (e.g.,
  -3.3), and no adjusted R2 is defined for design-based fits. AICc and BIC are
  omitted, because they have no design-based definition without a maximal model.
  `Sigma` is the square root of the dispersion once *insight* returns that
  value for `svyglm` models.

* `model_performance()` accepts a named list of functions in `metrics`. Each
  function is called with the model and adds columns to the result (#254).

* `test_wald()` gains arguments `f2` and `ci` to report partial Cohen's f2 and
  its confidence interval for nested models, computed from the F-statistic with
  *effectsize* (#197).

* `r2()` for linear models gets an `adjust` argument that selects the estimator
  of the adjusted R2: `"traditional"` (default, unchanged), `"olkin-pratt"`,
  `"pratt"`, `"population"` (positive-part Pratt), and `"cross-validity"`
  (Browne) (#349).

* `check_collinearity()` has a `check_collinearity.glmgee()` method with a
  `vcov` argument. The default (`"robust"`) keeps the previous results.
  `vcov = "model"` gives VIFs that match those of an equivalent `glm` (#901).

* `check_zeroinflation()` and `check_overdispersion()` support `zeroinfl` and
  `hurdle` models from package *pscl* (#825).

* Model assumption checks that return p-values now expose the test statistics in
  a `statistic` attribute and degrees of freedom, when applicable, in a `df`
  attribute (#437).

* `performance_accuracy()` can report held-out R2 for linear models with
  `metric = "r2"` (#364).

* The `ci` argument in `binned_residuals()` is now recognized for `ci_method =
  "exact"`.

* Support `stats::binomial("cloglog")` link in `r2_mckelvey()`.

* Use `model_performance(model, metrics = "F")` to report the overall F test for
  a univariate linear model (#174).

* Skip fitted-value diagnostics for constant predictions in `check_model()`.

* `model_performance()` and `compare_performance()` for *lavaan* models fitted
  with a robust estimator (e.g. `"MLM"`, `"MLR"` or `"WLSMV"`) now also return
  the scaled chi-squared test and the robust CFI, NNFI (TLI) and RMSEA
  (`Chi2_scaled`, `CFI_robust`, `NNFI_robust`, `RMSEA_robust`, ...).
  `metrics = "robust"` selects only these indices (#378).

* `r2()` reports response-specific values for lavaan models, with separate
  estimates for each group when the model has multiple groups (#199).

* `performance_hosmer()` returns the observed and expected counts per group as
  attributes `observed` and `expected` (#578).

## Bug fixes

* `check_normality()` and `check_homogeneity()` returned wrong p-values for
  t-tests with `var.equal = TRUE`. `check_normality()` also returned wrong
  p-values for `var.test()` with a formula. The p-values could be far too small.

* `check_normality()` now works for Welch and paired t-tests, and
  `check_symmetry()` for paired Wilcoxon tests. Before, they stopped with an
  error.

* `check_normality()` returns one `statistic` per group for tests with one
  p-value per group. Before, it only returned the first.

* Functions that compare the response with predictions now use the response as
  the model does (easystats/insight#1437). For a response that is computed in the
  formula, such as `status == 2`, `factor(status)`, `I(count + 1)` or `log(y)`,
  they used the values of the variable. The results were wrong without a message,
  or the function stopped with an error. This affected `r2()` for Gaussian GLMs,
  `r2_efron()`, `r2_ferrari()`, `r2_mlm()`, `r2_prediction()`, `r2_somers()`,
  `r2_tjur()`, `r2_xu()`, `r2_zeroinflated()`, `performance_mae()`,
  `performance_rmse()` with `normalized = TRUE`, `performance_cv()`,
  `performance_accuracy()`, `performance_logloss()`, `performance_pcp()`,
  `performance_score()`, `binned_residuals()`, `check_distribution()`,
  `check_predictions()`, `check_zeroinflation()`, and the overdispersion plot of
  `check_model()`.

* `performance_aic()` and `performance_aicc()` for *glmmTMB* models use the
  likelihood that was used to fit the model by default, like `AIC()`.
  `test_likelihoodratio()` now detects *glmmTMB* and *nlme* models that were
  fitted by REML. It compares their REML likelihoods if the models have the same
  fixed effects. In all other cases, the output says that the ML log-likelihood
  was computed at the REML estimates (#1134).

* `performance_rmse()` with `ci_method = "analytical"` uses the residual degrees
  of freedom, not the number of observations. The intervals were too narrow, and
  they did not contain the RMSE for mixed models or with `normalized = TRUE`. For
  mixed and non-linear models, no analytical intervals are returned anymore.

* `performance_mae()` no longer returns `NA` for models with `na.action =
  na.exclude` and missing values.

* `binned_residuals()` now handles missing values when selecting bin indices.

* `check_autocorrelation()` now handles missing values (`na.rm = TRUE`) when
  computing the Durbin-Watson statistic and its p-value.

* `check_group_variation()` fixed `print_html()`, which referenced `group`
  instead of `Group`.

* `check_overdispersion()` fixed `print()` to compare the numeric
  `dispersion_ratio` instead of the formatted character string when checking for
  over- vs. underdispersion.

* `check_predictions()` now ignores missing values (`na.rm = TRUE`) in `print()`
  when comparing observed and replicated min/max values.

* `check_residuals()` now forwards the `distribution` argument when called on a
  model object.

* `compare_performance()` no longer returns `NA` for all IC weights when one
  model has a missing information criterion value.

* `item_discrimination()` fixed a crash for two-column data frames or matrices
  by using `drop = FALSE`.

* `test_bf()` now properly throws an error when only a single model or invalid
  objects are provided.

* `test_performance()` fixed an inverted `insight::formula_ok()` check when
  checking multiple models.

* Additional minor bug fixes for `as.dag()` (missing backtick in error message),
  `check_htest()` (avoiding duplicate `solve()` calls in `.MVN_hz()`),
  `check_model_diagnostics()` (removing duplicate zero-inflated negative
  binomial branch), `check_overdispersion()` (typo in default error message),
  `check_singularity()` (removing unused variable), `item_reliability()`
  (respecting `verbose = FALSE` when fewer than three columns are passed),
  `simulate_residuals()` (removing dead `NULL` branch in
  `.simres_statistics()`), and `.recode_to_zero()` (vectorized subtraction).

* The overdispersion panel of `check_model()` and `plot()` for
  `check_overdispersion()` use the mean squared simulated residual of each
  observation as reference when the test uses simulated residuals. The reference
  now includes the random effects of mixed models, so that the plot agrees with
  the test (#464).

* `check_singularity()` for models from *lme4*, *robustlmm* and *glmmTMB* no
  longer depends on the unit of the outcome. Models for outcomes with small
  values, such as reaction times in seconds, were reported as singular, and
  `r2()` and `icc()` then ignored their random effects. Models with many random
  effects that have small variances are also no longer reported as singular
  (#1138).

* `check_zeroinflation()` uses the negative binomial distribution to predict
  zeros for negative binomial models from *fixest* and *glmx*. It used the
  Poisson distribution before, which underestimates the expected zeros and
  reported zero-inflation for models that fit the zeros.

* `performance_pcp()` returns `NULL` for binomial models with a proportion
  response instead of a meaningless percentage. `model_performance()` omits
  `PCP` for these models.

* `model_performance()` no longer fails for multivariate *brms* models with "$
  operator is invalid for atomic vectors". It returns one row per response with
  the R2 of that response, and the marginal R2 for mixed models.

* `plot()` for `check_overdispersion()` results no longer fails when the test
  did not use simulated residuals, for example for Poisson `glm()` models.

* `check_model()` falls back to model residuals for the default Q-Q plot if it
  cannot simulate residuals, as with some ordered categorical GAMs (#794).

* `print()` for `check_heteroscedasticity()` results of non-Gaussian `glm()` and
  `glmmTMB` models no longer fails. These results have no test, and `print()`
  now says to use `plot()`.

* `r2_coxsnell()` and `r2_nagelkerke()` now compute pseudo-$R^2$ values from
  model log-likelihoods (`stats::logLik()`) rather than unscaled deviances
  (falling back to deviances only for quasi-families), fixing incorrect results
  for Gaussian, Poisson, and other GLMs. In addition, `r2()` now properly
  returns `NULL` when `r2_nagelkerke()` returns `NULL`.

* `binned_residuals()` now uses the fitted observations for models fitted with
  `na.action = na.exclude` (#1038).

* `check_model()` builds the Homogeneity of Variance panel of non-Gaussian
  models from simulated quantile residuals when `residual_type = "simulated"`.
  The reference line is flat for a correctly specified model, also for
  binomial models with few trials and for Poisson and negative binomial models
  with small counts (#1003).

* `check_model()` no longer shows the Homogeneity of Variance panel for binomial
  models with a binary outcome. For these models, the panel's reference line is
  curved even when the model is correct, so earlier plots were misleading.
  Asking for the panel by name gives a message pointing to the binned residuals
  panel, or an error when no other requested check can be shown. Models with
  `cbind()` or proportion outcomes, and count models, still show the panel
  (#1003).

* `performance_hosmer()` returned wrong results for models with a
  `cbind(successes, failures)` response, or with proportions and the number of
  trials as weights, because it counted each row as one observation. It now
  counts each trial, so the results match those for the data with one row per
  trial.

* `check_homogeneity()` now gives an informative error when a group formed by
  the predictors has fewer than 2 observations, as with continuous predictors,
  or when the model has no predictors. Before, the Bartlett test failed with an
  unclear error, and the Fligner-Killeen test returned a p-value that was not
  valid, because each value of a continuous predictor was treated as its own
  group.

* `performance_hosmer()` no longer fails with "'breaks' are not unique" when
  fitted values are tied. It now uses each tied cut point once, bases the
  degrees of freedom on the number of groups formed, and gives a message when
  there are fewer groups than `n_bins`, which `verbose = FALSE` turns off
  (#578).

* `check_outliers()` now gives an error when none of the requested methods can
  be used, e.g. for models from *fixest* or *nlme* (`gls()`, `lme()`), whose
  default method (Pareto k) only works for Bayesian models. Before, it reported
  "No outliers detected" although no check was run.

* `check_outliers()` for `fixest_multi` objects now passes `method` and
  `threshold` on to each model. Before, both arguments were ignored.

* The documentation of `variance_decomposition()` no longer suggests `robust =
  TRUE` for negative variance ratios, since it is already the default. It now
  explains that a negative ratio can be interpreted as 0, because it arises from
  a random effect variance close to zero (#204).

* `performance_cv()` with `method = "loo"` no longer uses the hat-value shortcut
  for models where it is not exact (e.g. mixed models from *lme4*, robust
  regression, or Gaussian models with a non-identity link). For mixed models,
  the shortcut over-stated out-of-sample accuracy, because the hat values
  condition on variance parameters estimated with the left-out observation
  included. These models are now refitted for each left-out observation. The
  shortcut is still used for `lm()` and Gaussian `glm()` with identity link,
  where it is exact.

* Fix self-distance and sampling bugs, and performance-improvements in
  `check_clusterstructure()`.

* Fixed bug in `test_vuong()`, which returned wrong residual degrees of freedom.

* Fixed bug in `test_vuong()` when `reference` was not `1`.

* Fix `standardize = TRUE` in `item_reliability()` and `item_discrimination()`
  when input was a data frame or matrix.

* Fix parameter count k in `performance_aicc()` for Arima models.

* Fixed issue where `check_overdispersion()` for models of package *lme4* could
  fail when they were fitted using `na.action = na.exclude`.

* Fix Rouder & Mehrvarz reliability formula in `performance_reliability()`.

* Fix two-sided p-value and asymptotic variance in `check_symmetry()`.

* Fixed `performance_roc()` to collapse tied predicted probabilities into a
  single ROC curve point, making the curve and AUC invariant to row order.

* The overdispersion plot of `check_model()` used a wrong expected variance for
  `zeroinfl` models (package *pscl*) with a negative binomial or geometric count
  distribution, and for `glm.nb` models (package *MASS*). It now uses the theta
  parameter of the model.

* The overdispersion plot of `check_model()` used the expected variance of a
  zero-inflated model for `hurdle` models (package *pscl*). It now uses the
  variance of the hurdle model.

# performance 0.20.0

## Changes

* `model_performance()` for mixed models now fits the null model only once
  when both R2 and ICC are requested, instead of once for each index. This
  applies to non-Gaussian models, for which both indices need the null model.
  A new `null_model` argument takes a null model that was already fitted, and
  passes it to `r2()` and `icc()`.

## Bug fixes

* Fixed the overdispersion plot for binomial models with grouped successes and
  trials, including proportion responses with trial weights.

* Fix failing tests due to latest *dbscan* update.

* `check_model()` no longer says that it cannot simulate residuals when
  `check` does not include the Q-Q plot, for example
  `check_model(model, check = "homogeneity")` for a binomial model.

* Collinearity severity groups and plot data now use `GVIF^(1/df)`, including
  transformed confidence limits, so multi-coefficient terms are not classified
  using raw GVIFs and one-coefficient VIF cutoffs. Tables retain raw GVIFs.

* Fixed issue in `fitted()` and `residuals()` for *BayesFactor* models, which
  returned wrong values for models with continuous predictors. The predictions
  were shifted, because continuous predictors were not centered the way
  *BayesFactor* centers them. This also gave wrong results in
  `check_heteroscedasticity()`, `check_normality()`,
  `check_autocorrelation()`, `check_predictions()`, `binned_residuals()`,
  `performance_rmse()`, `performance_mae()` and `performance_mse()`, and
  wrong R2 from `r2_bayes()` for models with an interaction between a
  continuous predictor and a factor, or with random slopes.

* `check_heteroscedasticity()` now gives the same result whatever the units of
  the response for mixed models (*lme4*, *glmmTMB*) and for `nlme::lme()` and
  `nlme::gls()`. The squared residuals are now scaled by their mean, as in the
  original Breusch-Pagan test, instead of by a residual variance derived from
  `insight::get_deviance()`, which for these models is a likelihood-based
  deviance. Results for `lm()` are unchanged (#997).

* Fixed issue in the overdispersion plot of `check_model()`, which showed wrong
  residuals for count models fitted with `na.action = na.exclude` to data with
  missing values.

* Fixed issue in `check_collinearity()` for models from `mgcv::gam()`,
  `mgcv::bam()`, `survival::survreg()` and `survival::coxph()`, where VIFs were
  computed from the coefficients of other terms, and `coxph()` models lost
  their first term. Smooth terms are now named by their *mgcv* label.

* `check_model()` now applies its defaults for `type` and `detrend` to more
  objects. These are *rstanarm* and *brms* models that can be converted to a
  frequentist model, and `model_fit` objects from package *parsnip*. They are
  also objects from `simulate_residuals()` or package *DHARMa*. Models with a
  binary, count, ordinal, categorical, or multinomial response thus get the
  `"discrete_interval"` posterior predictive check. Q-Q plots of simulated
  residuals are no longer detrended by default. Before, these objects always got
  `type = "density"` and `detrend = TRUE` by default. These objects also ignored
  `size_title`, which is now passed on.

* `check_collinearity()` now computes the adjusted VIF (`SE_factor`) of each
  term from its number of coefficients, as `car::vif()` does. Before,
  polynomial and spline terms and interaction terms got the square root of the
  VIF, as did factors converted inside the formula when the model also had a
  polynomial or spline term. The first factor in a model without intercept used
  one coefficient less than it has.

* `compare_performance()` no longer returns wrong LOOIC weights for models fit
  to different numbers of observations. Before, it recycled the pointwise LOO
  values of the smaller model to the length of the larger one. Now all LOOIC
  weights are `NA`, with a warning.

* `check_collinearity()` now uses only the location slopes of `ordinal::clm()`
  models with scale effects. Before, the VIF of a location slope also used the
  scale effect with the same name. For `clm()` models with scale or nominal
  effects, a message names the effects that the VIFs leave out.

* `check_collinearity()` now works for `VGAM::vglm()` models with the
  `sratio()`, `cratio()`, `acat()`, and `poissonff()` families. Before, it
  failed with "'list' object cannot be coerced to type 'integer'" or gave VIFs
  for the wrong terms.

* `check_collinearity()` now works for multinomial models from *nnet*,
  *brglm2*, and *mclogit* with backticked variable names, such as
  `` `my x` ``. Before, it returned `NULL` with "Could not extract model
  terms".

* `check_collinearity()` now returns correct VIFs for the zero-inflation
  component of *glmmTMB* models whose zero-inflation formula differs from the
  conditional formula. Before, the zero-inflation terms used the term blocks of
  the conditional formula, so rows were missing or had the VIF of another term.
  For *glmmTMB* and *pscl* models, the zero-inflation component now keeps or
  drops its intercept by its own formula, not by the conditional formula. If
  the zero-inflation component gets no VIFs with `component = "all"` and
  `verbose = TRUE`, a message now says so.

* If `check_collinearity()` has a message to give for a *pscl* model, for
  example for a count formula with one term, it no longer fails with "promise
  already under evaluation".

# performance 0.19.0

## Changes

* `check_model()` gets a `show_smooth` argument. With `show_smooth = FALSE`,
  the Linearity and Homogeneity of Variance panels draw neither the LOESS
  smoother nor the cell means, and the Influential Observations panel draws no
  LOESS smoother. This needs *see* newer than 0.14.2. Older versions ignore the
  setting.

* `check_model()` and `check_predictions()` now work for multivariate models
  from package *brms*. Use the `response` argument to name the response to
  check. Without `response`, both functions give an error that lists the names
  of the responses (#908).

* `check_model()` now shows the plot of influential observations for models
  from package *glmmTMB* with a gaussian, poisson, binomial, Gamma, or `nbinom2`
  family, and without zero-inflation or a dispersion formula. The plot uses hat
  values and a one-step approximation of Cook's distance, so the model is not
  refit. For other *glmmTMB* models, the plot is skipped, and with
  `verbose = TRUE` a message names the reason. For the same models,
  `plot(check_outliers())` shows this plot with the Cook's distances from the
  refits (#95).

* `check_outliers()` now computes the default threshold for Cook's distance as
  `qf(0.5, p, n - p)`, as the documentation states. Here `p` is the number of
  fixed effects of the conditional model, and `n` is the number of
  observations in the fit. Before, `p` was the number of numeric variables in
  the data. If `n - p` is less than 1, `method = "cook"` gives an error.

* `check_outliers()` gets a `group` argument for models from packages
  *glmmTMB* and *lme4*. It gives Cook's distance for each level of a grouping
  variable. The model is refit without each level in turn. With `G` the
  number of levels, levels above `4 / G` are flagged (#95).

* `check_outliers()` now supports models from package *glmmTMB*. Cook's
  distance is computed by refitting the model without each observation, and
  all data-based methods (like `"zscore_robust"` or `"mahalanobis"`) work as
  well (#95).

* `model_performance()` now supports models fitted to multiple imputed data
  sets with package *lavaan.mi*. The fit indices are pooled across imputations
  by `lavaan::fitMeasures()`, and pooling arguments such as `pool.method` can
  be passed through `...` (#888).

* `check_overdispersion()` now warns for models with a `quasipoisson` or
  `quasibinomial` family. These models already estimate a dispersion
  parameter, so their standard errors account for overdispersion. When over- or
  underdispersion is detected, the printed conclusion also says so (#734).

## Bug fixes

* `check_collinearity()` now gives the correct adjusted VIF (`SE_factor`) for
  factor terms in models with a factor response, such as logistic and ordinal
  models, and in mixed models with grouping factors. Before, these models got
  the square root of the VIF for every term, also for factors with more than
  two levels.

* `check_collinearity()` now gives the correct VIFs for ordinal models from
  `MASS::polr()`, `survey::svyolr()`, `ordinal::clm2()`, `ordinal::clmm2()`, and
  `rstanarm::stan_polr()`. These models have one threshold for each outcome
  level except one, and no single intercept. Before, `check_collinearity()`
  dropped only the first column of the variance-covariance matrix as the
  intercept. The VIFs then included the thresholds. For `MASS::polr()`,
  `survey::svyolr()`, and `rstanarm::stan_polr()`, they also left out the first
  slope. Thus the VIFs were wrong.

* Some models drop an aliased predictor, which is a linear combination of other
  predictors. For such `ordinal::clm()` and `MASS::polr()` models,
  `check_collinearity()` now warns that the model matrix is rank deficient. It
  also labels each VIF with its own term.

* `check_collinearity()` uses a new method for the confidence intervals of
  VIF and tolerance. The method inverts the noncentral F distribution of the
  auxiliary regression of each term, as `MBESS::ci.R2()` does for fixed
  predictors (Kelley 2007). The old interval had an infinite upper limit for
  VIFs close to 1, and no upper limit for a VIF of exactly 1 (#597).

* `check_overdispersion()` now uses the residual degrees of freedom of the
  model (`df.residual()`) for `glm` and *fixest* models, but not for `svyglm()`
  models (package *survey*). Before, it subtracted the number of coefficients
  from the number of observations. That was wrong for models with aliased
  coefficients and for *fixest* models with fixed effects. Now, the dispersion
  ratio of `quasipoisson` and `quasibinomial` `glm` models with aliased
  coefficients matches `summary(model)$dispersion` up to the fitting tolerance.
  It already did so for other `stats::glm()` models. Other classes that inherit
  from `glm` now also use their own `df.residual()`. For example, `gam()`
  models (package *mgcv*) use the effective degrees of freedom.

* `check_overdispersion()` now gives correct results for models from package
  *glmx* with a negative binomial family, or with a binomial family and more
  than one trial. *glmx* has no method for Pearson residuals, so its stored
  deviance contributions were used before. Bernoulli models and other *glmx*
  families give an error.

* If a model has no Pearson residuals, `check_overdispersion()` now gives an
  error. Before, it used the formula for Poisson models, which is wrong for
  other families.

* The overdispersion plot of `check_model()` now uses the estimated dispersion
  for `quasipoisson` `glm` models. Before, it showed the variance of a Poisson
  model.

* Fixed issue in `check_predictions()` for *brms* models with `dec()` response
  (Wiener and RT-choice families); the RT part of the model is now checked.

* `test_performance()` now works for models from package *lavaan*. Before, it
  failed with an infinite recursion. It returns the Bayes factor and the
  likelihood-ratio test from `lavaan::lavTestLRT()`, and compares the models
  in order of their degrees of freedom. `test_vuong()` and `test_wald()` now give
  a clear error for *lavaan* models instead of the same recursion (#427).

* `check_collinearity()` uses a new method for the confidence intervals of
  VIF and tolerance. The method inverts the noncentral F distribution of the
  auxiliary regression of each term, as `MBESS::ci.R2()` does for fixed
  predictors (Kelley 2007). The old interval had an infinite upper limit for
  VIFs close to 1, and no upper limit for a VIF of exactly 1 (#597).

* `check_overdispersion()` now uses the residual degrees of freedom of the
  model (`df.residual()`) for `glm` and *fixest* models, but not for `svyglm()`
  models (package *survey*). Before, it subtracted the number of coefficients
  from the number of observations. That was wrong for models with aliased
  coefficients and for *fixest* models with fixed effects. Now, the dispersion
  ratio of `quasipoisson` and `quasibinomial` `glm` models with aliased
  coefficients matches `summary(model)$dispersion` up to the fitting tolerance.
  It already did so for other `stats::glm()` models. Other classes that inherit
  from `glm` now also use their own `df.residual()`. For example, `gam()`
  models (package *mgcv*) use the effective degrees of freedom.

* `check_overdispersion()` now gives correct results for models from package
  *glmx* with a negative binomial family, or with a binomial family and more
  than one trial. *glmx* has no method for Pearson residuals, so its stored
  deviance contributions were used before. Bernoulli models and other *glmx*
  families give an error.

* If a model has no Pearson residuals, `check_overdispersion()` now gives an
  error. Before, it used the formula for Poisson models, which is wrong for
  other families.

* The overdispersion plot of `check_model()` now uses the estimated dispersion
  for `quasipoisson` `glm` models. Before, it showed the variance of a Poisson
  model.

* Fixed issue in `check_predictions()` for *brms* models with `dec()` response
  (Wiener and RT-choice families); the RT part of the model is now checked.

* `test_performance()` now works for models from package *lavaan*. Before, it
  failed with an infinite recursion. It returns the Bayes factor and the
  likelihood-ratio test from `lavaan::lavTestLRT()`, and compares the models
  in order of their degrees of freedom. `test_vuong()` and `test_wald()` now give
  a clear error for *lavaan* models instead of the same recursion (#427).

* `check_collinearity()` now gives correct VIFs for multinomial models from
  package *brglm2* (`brmultinom()`, and `bracl()` for adjacent-category
  models). It also gives correct VIFs for `VGAM::vglm()` models with the
  multinomial or cumulative family. Before, `brmultinom()` models and parallel
  `bracl()` models got VIFs for the wrong coefficients. Other `bracl()` models
  got no result, and `vglm()` models gave an error.
  Some models keep all coefficients for exactly collinear predictors, for
  example `nnet::multinom()`. For a singular correlation matrix of the
  coefficients, `check_collinearity()` now gives a warning and returns `NULL`.
  Before, it returned meaningless VIFs.

* If you combine `"cook"` with a method that flags no observation, such as
  `"zscore_robust"`, `check_outliers()` no longer fails. Cook's distance now
  also works for binomial models with only factor predictors. For *glmmTMB*
  models, the refits for Cook's distance now use the data given to the model.
  Thus, models with missing values, a `subset`, or weights and offsets outside
  the data get correct values. If a refit fails with the full model's
  estimates as start values, `check_outliers()` tries it again without them.

* `check_collinearity()` now gives correct VIFs for multinomial models from
  packages *nnet* (`multinom()`) and *mclogit* (`mblogit()`). Before, only the
  first intercept was removed and coefficients were matched to terms by
  position, so the VIFs belonged to the wrong coefficients.
  Now each term gets one VIF, computed from its slopes across all outcome
  levels, so it does not depend on the reference level (#907).

* `check_model()` now uses the value of `show_ci` that the user sets. Before,
  it ignored that value. It always hid the confidence bands for models with
  only categorical predictors and always showed them for other models
  (#642, #490).

* `check_collinearity()` now returns interaction terms for *brms* models.
  Before, a model such as `y ~ a * b` gave no `a:b` row, and the VIFs of the
  other terms belonged to the wrong coefficients. Models with more than one
  intercept, such as ordinal models, also gave VIFs for the wrong
  coefficients.

* `compare_performance()` no longer fails when only some of the models have
  LOOIC, for example a *brms* model and a `glm` (#738). It now computes
  stacking weights for the models that have LOOIC and gives `NA` for the
  others. A missing weight now prints as an empty cell, not as `(>.999)`.

* `check_model()` no longer fails for *brms* models that cannot be converted
  to a frequentist model. It now returns only the posterior predictive check
  and multicollinearity panels, and a message lists the panels that were
  skipped (#461).

* `check_collinearity()` now labels terms correctly for *brms* models that use
  the `0 + Intercept` formula syntax. Before, each VIF was shown under the name
  of the previous term and the last term was missing (#417).

* `r2_nakagawa()` and `icc()` now include the random-slope variance for *lme4*
  models with uncorrelated random slopes, such as `(x || group)`. The fix is in
  `insight::get_variance()`. For these models, a shift of a predictor changes
  the values, and the documentation of both functions now says so (#428).

* `model_performance()` for *lavaan* models now passes further arguments in
  `...` to `lavaan::fitMeasures()` by name. Before, any extra argument other
  than `estimator` caused an error, even an argument that `fitMeasures()`
  accepts, such as `fm_args` (`fm.args` in *lavaan* before 0.7).

* `model_performance()` for *lavaan* models no longer errors when
  `lavaan::fitMeasures()` does not return an index, for example the
  loglikelihood, AIC, and BIC of models with ordinal indicators. These
  indices are now `NA`.

* `check_overdispersion()` now computes the Pearson chi-squared statistic from
  the model's own Pearson residuals whenever it does not use simulated
  residuals. Results change, and are now correct, for binomial models with
  more than one trial per observation (a `cbind()` response, or proportions
  with `weights`) and for models with prior weights. Before, the statistic
  used unweighted Poisson-style residuals and could be far off.

* `check_model()` now correctly returns the random-effects normality panel for
  mixed models that specify random slopes using split terms such as
  `(1 | group) + (0 + slope | group)` (including `||` expansions, #845).

* `check_singularity()` for models from package *nlme* no longer errors for
  nested random effects with more than one grouping level and now applies the
  tolerance check to the absolute values of the variance-covariance diagonal.

* `check_collinearity()` no longer drops interaction terms when fallback term
  assignment is used (for example, in some `brmsfit` models, #936).

* Preserve method–threshold alignment in `print()` method for `check_outliers()`
  for multi-method input.

* `r2_tjur()`, `r2_somers()`, `r2_efron()` and `r2_mckelvey()` now warn and
  return `NULL` for binomial models that are not Bernoulli models, like `r2()`.
  Examples are a proportion response with weights and a `cbind()` response.
  Before, these functions returned inaccurate values or failed with an unclear
  error (#165).

* The influential observations plot of `check_model()` and `check_outliers()`
  for linear mixed models from package *lme4* now shows standardized residuals
  instead of raw residuals. Before this fix, points fell outside the Cook's
  distance lines but were not flagged as outliers (#857).

* The Cook's distance lines in the influential observations plot of
  `check_model()` and `check_outliers()` now use the threshold of
  `check_outliers()`, including a user-supplied `threshold`. Before this fix,
  linear models always used a threshold from the model's F statistic, so the
  lines did not match the flagged outliers (#916).

# performance 0.18.2

## Bug fixes

* `check_singularity()` for models from package *nlme* now applies the
  tolerance to the absolute values of the variance-covariance diagonal.

* `check_heteroscedasticity()` now includes the hint about overdispersion and
  zero-inflation in the message for count models.

* Updated tests to fix CRAN check failures.

# performance 0.18.1

## Bug fixes

* Fixed overly strict test tolerance that caused tests to fail on CRAN.

* `binned_residuals()` still defaults to using response residuals, however, only
  for Bernoulli models. For other binomial models, the default is deviance
  residuals.

# performance 0.18.0

## Breaking Changes

* `binned_residuals()` now defaults to using response residuals, in line with
  the suggestion from Gelman and Hill (2007).

## Changes

* New functions `performance_mor()`, `performance_poor()` and `performance_ior()`
  to calculate median odds ratios, proportions of opposed odds ratios, and
  interval odds ratios for logistic multilevel regression.

* `check_group_variation()` now returns a numeric effect size of the grouping
  variable's predictive association strength.

* Updated test-files to fix deprecated names.

* `r2()` now also covers remaining families from package *glmmTMB* and defaults
  to returning McFadden's R2. Documentation of `r2()` was updated accordingly.

## Bug fixes

* `compare_performance(rank = TRUE)` now ranks `Log_loss` in the right
  direction. It was normalized along with the other indices but never flipped,
  so the model with the largest log-loss got the highest performance score and
  the best-fitting model was listed last (#917).

* `r2_mcfadden()` now uses the number of estimated parameters in the penalty
  of the adjusted R2. Previously the component list returned by
  `insight::find_parameters()` was counted instead of the parameters inside
  it, so the penalty was almost always 1 and the adjusted value barely
  differed from the unadjusted one (#933).

* `check_collinearity()` now properly warns when the `vcov` matrix is rank
  deficient (#922).

* `r2()` (and hence `model_performance()`) no longer errors for `glmmTMB`
  negative-binomial models (`nbinom1`/`nbinom2`) without random effects, and now
  returns McFadden's R2 for them.

* `check_model()` now uses Pearson residuals for the homogeneity-of-variance
  plot of `glmmTMB` and `MixMod` models. Previously these residuals were divided
  by a single scalar, which is only correct when the variance function does not
  depend on the mean; for non-mixed binomial and Poisson models that scalar was
  1, so the plot could suggest heteroscedasticity for correctly specified models
  (#926).

* Fixed issue in `compare_performance()` for objects from package *lavaan*.

# performance 0.17.1

## Changes

* `check_overdispersion()` gets a `residual_type` argument, to decide whether
  overdispersion tests are based on simulated or "standard" residuals.

* `check_model()` gains a `ppc_range` argument for posterior predictive checks
  plot. Use this to zoom in on a specific region of interest, especially if the
  response variable has a large range.

* `check_predictions()` gains a `x_limits` argument for plots. Use this to zoom
  in on a specific region of interest, especially if the response variable has
  a large range.

* New function `check_priors()` to conduct prior predictive checks for Bayesian
  models.

## Bug fixes

* The overdispersion plot in `check_model()` now uses simulated residuals (based
  on the *DHARMa* package) for `glmmTMB` models and mixed models. This fixes
  wonky-looking overdispersion plots for these model types (#654).

* Fixed the expected variance calculation in `.expected_variance()` so that
  `glmmTMB` `nbinom1` and `nbinom2` families use the correct formulas from the
  glmmTMB documentation: `nbinom1`: V = μ(1 + φ); `nbinom2`: V = μ(1 + μ/φ).
  Previously, glmmTMB `nbinom1` models incorrectly used the `nbinom2` formula
  because it matched a more general `is_negbin` branch first (#654).

# performance 0.17.0

## Changes

* `test_likelihoodratio()` now has a new 'Criterion' column containing the
  -2 * log-likelihood (-2LL) value for each model.

* Added more details to the troubleshooting section to the documentation of
  `check_model()`.

* `check_predictions()` for Bayesian models now uses
  `modelbased::estimate_prediction()` and returns posterior predictive data in
  the same format as for other supported models.

* Updated tests to work with the next release of the *DHARMa* package
  (version 0.5.0).

## Bug fixes

* Fixed issue in `check_collinearity()` for models from the *fixest* package.

* Fixed issue in `check_collinearity()` that was causing inflated VIF values
  when applied to clm and clmm models from the ordinal package.

* Fixed issue in `test_likelihoodratio.ListLavaan()` that was extracting the
  absolute model fit (Chisq) from the lavTestLRT output instead of the actual
  LRT test statistic (Chisq diff).

# performance 0.16.0

## Breaking Changes

* `model_performance()` for psych FA objects now correctly names the metric as
  `RMSR` (Root Mean Square Residual) instead of `RMSA`. The `RMSR_corrected`
  column (previously `RMSA_corrected`) is also renamed accordingly.

* The first argument in `check_model()`, `check_predictions()` and
  `check_convergence()` was renamed to `model`.

## Changes

* `check_model()` now limits the number of data points for models with many
  observations, to reduce the time for rendering the plot via the `maximum_dots`
  argument.

* `check_model()` can now show or hide confidence intervals using the `show_ci`
  argument. For models with only categorical predictors, confidence intervals
  are not shown by default.

## Bug fixes

* Fixed issue in `check_dag()` with multiple colliders.

* Fixed CRAN check issues.

# performance 0.15.3

## Changes

* `check_autocorrelation()` gets methods for `DHARMa` objects and objects from
  `simulate_residuals()`.

* Improved documentation for printing-methods.

# performance 0.15.2

## Bug fixes

* Fixed failing CRAN checks, related to the latest *rstanarm* update.

# performance 0.15.1

## Changes

* `display()` now supports the `tinytable` format, when `format = "tt"`.

* Better handling of non-converged lavaan-models in `model_performance()`.

# performance 0.15.0

## New functions

* `item_omega()`, to calculate the McDonald's Omega reliability coefficient.

* `item_totalcor()` calculates the total correlation of an item with the
  sum of all other items in a scale. If `corrected = TRUE`, the total
  correlation is corrected for the number of items in the scale (which is
  equivalent to `item_discrimination()`).

* Column names of `item_reliability()` were changed to be in line with the
  _easystats_ naming convention and to be consistent with the output of other
  related functions.

## Changes

* `check_itemscale()` now work with factor analysis results, from
  `parameters::factor_analysis()`.

* `item_reliability()` now includes the item-total correlation, and information
  about Cronbach's alpha and mean inter-item correlation in the printed output.

* `cronbachs_alpha()` now work with factor analysis results, from
  `parameters::factor_analysis()`.

* Formatting of p-values in `test_likelihoodratio()` is now consistent with
  formatted p-values from other functions.

* Added following methods for `psych::fa()`, `psych::principal()`, `item_omega()`,
  `psych::omega()`, and `parameters::factor_analysis()`: `check_normality()`, `check_residuals()`, `check_outliers()`, and `model_performance()`.

* `item_alpha()` was added as an alias for `cronbachs_alpha()`.

* Further functions get a `display()`, `print_md()` and `print_html()` method.

## Bug fixes

* Fixed issue in `check_predictions()` for binomial models with a response
  defined as proportion or matrix of successes and trials.

* `print_md()` for objects returned by `check_itemscale()` now include the footer
  with information about Cronbach's alpha and mean inter-item correlation.

# performance 0.14.0

## Breaking Changes

* The `"Increased SE"` column in the output of `check_collinearity()` was renamed
  into `"adj. VIF"` (=adjusted VIF). Furthermore, the computation of the adjusted
  VIF now correctly accounts for the numbers of levels (i.e. degrees of freedom)
  for factors.

## New functions

* New function `check_group_variation()` to check within-/between-group
  variability (this function will replace `check_heterogeneity_bias()` in
  future releases.)

* New functions `performance_reliability()` and `performance_dvour()`. These
  functions provide information about the reliability of group-level estimates
  (i.e., random effects) in mixed models.

## Changes

* Singularity checks with `check_singularity()` are now more efficient and also
  include the random effects for the dispersion component (from package
  *glmmTMB*). Furthermore, a `check` argument allows to check for general
  singularity (for the full model), or can return singularity checks for each
  random effects term separately.

## Bug fixes

* Fixed issue with wrong computation of pseudo-R2 for some models where the
  base-model (null model) was updated using the original data, which could
  include missing values. Now the model frame is used, ensuring the correct
  number of observations in the returned base-model, thus calculating the
  correct log-likelihood and returning the correct pseudo-R2.

* Fixed examples in `check_outliers()`.

# performance 0.13.0

## Breaking changes

* `check_outliers()` with `method = "optics"` now returns a further refined
  cluster selection, by passing the `optics_xi` argument to
  `dbscan::extractXi()`.

* Deprecated arguments and alias-function-names have been removed.

* Argument names in `check_model()` that refer to plot-aesthetics (like
  `dot_size`) are now harmonized across *easystats* packages, meaning that
  these have been renamed. They now follow the pattern `aesthetic_type`, e.g.
  `size_dot` (instead of `dot_size`).

## Changes

* Increased accuracy for `check_convergence()` for *glmmTMB* models.

* `r2()` and `r2_mcfadden()` now support beta-binomial (non-mixed) models from
  package *glmmTMB*.

* An `as.numeric()` resp. `as.double()` method for objects of class
  `performance_roc` was added.

* Improved documentation for `performance_roc()`.

## Bug fixes

* `check_outliers()` did not warn that no numeric variables were found when only
  the response variable was numeric, but all relevant predictors were not.

* `check_collinearity()` did not work for glmmTMB models when zero-inflation
  component was set to `~0`.

# performance 0.12.4

## Changes

* `check_dag()` now also checks for colliders, and suggests removing it in the
  printed output.

* Minor revisions to the printed output of `check_dag()`.

## Bug fixes

* Fixed failing tests that broke due to changes in latest *glmmTMB* update.

# performance 0.12.3

## New functions

* `check_dag()`, to check DAGs for correct adjustment sets.

## Changes

* `check_heterogeneity_bias()` gets a `nested` argument. Furthermore, `by` can
  specify more than one variable, meaning that nested or cross-classified
  model designs can also be tested for heterogeneity bias.

# performance 0.12.2

Patch release, to ensure that _performance_ runs with older version of
_datawizard_ on Mac OSX with R (old-release).

# performance 0.12.1

## General

* `icc()` and `r2_nakagawa()` get a `null_model` argument. This can be useful
  when computing R2 or ICC for mixed models, where the internal computation of
  the null model fails, or when you already have fit the null model and want
  to save time.

* `icc()` and `r2_nakagawa()` get a `approximation` argument indicating the
  approximation method for the distribution-specific (residual) variance. See
  Nakagawa et al. 2017 for details.

* `icc()` and `r2_nakagawa()` get a `model_component` argument indicating the
  component for zero-inflation or hurdle models.

* `performance_rmse()` (resp. `rmse()`) can now compute analytical and
  bootstrapped confidence intervals. The function gains following new arguments:
  `ci`, `ci_method` and `iterations`.

* New function `r2_ferrari()` to compute Ferrari & Cribari-Neto's R2 for
  generalized linear models, in particular beta-regression.

* Improved documentation of some functions.

## Bug fixes

* Fixed issue in `check_model()` when model contained a transformed response
  variable that was named like a valid R function name (e.g., `lm(log(lapply) ~ x)`,
  when data contained a variable named `lapply`).

* Fixed issue in `check_predictions()` for linear models when response was
  transformed as ratio (e.g. `lm(succes/trials ~ x)`).

* Fixed issue in `r2_bayes()` for mixed models from *rstanarm*.

# performance 0.12.0

## Breaking

* Aliases `posterior_predictive_check()` and `check_posterior_predictions()` for
  `check_predictions()` are deprecated.

* Arguments named `group` or `group_by` will be deprecated in a future release.
  Please use `by` instead. This affects `check_heterogeneity_bias()` in
  *performance*.

## General

* Improved documentation and new vignettes added.

* `check_model()` gets a `base_size` argument, to set the base font size for plots.

* `check_predictions()` for `stanreg` and `brmsfit` models now returns plots in
  the usual style as for other models and no longer returns plots from
  `bayesplot::pp_check()`.

* Updated the trained model that is used to prediction distributions in
  `check_distribution()`.

## Bug fixes

* `check_model()` now falls back on normal Q-Q plots when a model is not supported
  by the DHARMa package and simulated residuals cannot be calculated.

# performance 0.11.0

## New supported models

* Rudimentary support for models of class `serp` from package *serp*.

## New functions

* `simulate_residuals()` and `check_residuals()`, to simulate and check residuals
  from generalized linear (mixed) models. Simulating residuals is based on the
  DHARMa package, and objects returned by `simulate_residuals()` inherit from
  the `DHARMa` class, and thus can be used with any functions from the *DHARMa*
  package. However, there are also implementations in the *performance* package,
  such as `check_overdispersion()`, `check_zeroinflation()`, `check_outliers()`
  or `check_model()`.

* Plots for `check_model()` have been improved. The Q-Q plots are now based
  on simulated residuals from the DHARMa package for non-Gaussian models, thus
  providing more accurate and informative plots. The half-normal QQ plot for
  generalized linear models can still be obtained by setting the new argument
  `residual_type = "normal"`.

* Following functions now support simulated residuals (from `simulate_residuals()`)
  resp. objects returned from `DHARMa::simulateResiduals()`:
  - `check_overdispersion()`
  - `check_zeroinflation()`
  - `check_outliers()`
  - `check_model()`

## General

* Improved error messages for `check_model()` when QQ-plots cannot be created.

* `check_distribution()` is more stable for possibly sparse data.

## Bug fixes

* Fixed issue in `check_normality()` for t-tests.

* Fixed issue in `check_itemscale()` for data frame inputs, when `factor_index`
  was not a named vector.

# performance 0.10.9

## Changes

* `r2()` for models of class `glmmTMB` without random effects now returns the
  correct r-squared value for non-mixed models.

* `check_itemscale()` now also accepts data frames as input. In this case,
  `factor_index` must be specified, which must be a numeric vector of same
  length as number of columns in `x`, where each element is the index of the
  factor to which the respective column in `x`.

* `check_itemscale()` gets a `print_html()` method.

* Clarification in the documentation of the `estimator` argument for
  `performance_aic()`.

* Improved plots for overdispersion-checks for negative-binomial models from
  package *glmmTMB* (affects `check_overdispersion()` and `check_model()`).

* Improved detection rates for singularity in `check_singularity()` for models
  from package *glmmTMB*.

* For model of class `glmmTMB`, deviance residuals are now used in the
  `check_model()` plot.

* Improved (better to understand) error messages for `check_model()`,
  `check_collinearity()` and `check_outliers()` for models with non-numeric
  response variables.

* `r2_kullback()` now gives an informative error for non-supported models.

## Bug fixes

* Fixed issue in `binned_residuals()` for models with binary outcome, where
  in rare occasions empty bins could occur.

* `performance_score()` should no longer fail for models where scoring rules
  can't be calculated. Instead, an informative message is returned.

* `check_outliers()` now properly accept the `percentage_central` argument when
  using the `"mcd"` method.

* Fixed edge cases in `check_collinearity()` and `check_outliers()` for models
  with response variables of classes `Date`, `POSIXct`, `POSIXlt` or `difftime`.

* Fixed issue with `check_model()` for models of package *quantreg*.

# performance 0.10.8

## Changes

* Changed behaviour of `check_predictions()` for models from binomial family,
  to get comparable plots for different ways of outcome specification. Now,
  if the outcome is a proportion, or defined as matrix of trials and successes,
  the produced plots are the same (because the models should be the same, too).

## Bug fixes

* Fixed CRAN check errors.

* Fixed issue with `binned_residuals()` for models with binomial family, where
  the outcome was a proportion.

# performance 0.10.7

## Breaking changes

* `binned_residuals()` gains a few new arguments to control the residuals used
  for the test, as well as different options to calculate confidence intervals
  (namely, `ci_type`, `residuals`, `ci` and `iterations`). The default values
  to compute binned residuals have changed. Default residuals are now "deviance"
  residuals (and no longer "response" residuals). Default confidence intervals
  are now "exact" intervals (and no longer based on Gaussian approximation).
  Use `ci_type = "gaussian"` and `residuals = "response"` to get the old defaults.

## Changes to functions

* `binned_residuals()` - like `check_model()` - gains a `show_dots` argument to
  show or hide data points that lie inside error bounds. This is particular
  useful for models with many observations, where generating the plot would be
  very slow.

# performance 0.10.6

## General

* Support for `nestedLogit` models.

## Changes to functions

* `check_outliers()` for method `"ics"` now detects number of available cores
  for parallel computing via the `"mc.cores"` option. This is more robust than
  the previous method, which used `parallel::detectCores()`. Now you should
  set the number of cores via `options(mc.cores = 4)`.

## Bug fixes

* Fixed issues is `check_model()` for models that used data sets with
  variables of class `"haven_labelled"`.

# performance 0.10.5

## Changes to functions

* More informative message for `test_*()` functions that "nesting" only refers
  to fixed effects parameters and currently ignores random effects when detecting
  nested models.

* `check_outliers()` for `"ICS"` method is now more stable and less likely to
  fail.

* `check_convergence()` now works for *parsnip* `_glm` models.

## Bug fixes

* `check_collinearity()` did not work for hurdle- or zero-inflated models of
  package *pscl* when model had no explicitly defined formula for the
  zero-inflation model.

# performance 0.10.4

## Changes to functions

* `icc()` and `r2_nakagawa()` gain a `ci_method` argument, to either calculate
  confidence intervals using `boot::boot()` (instead of `lmer::bootMer()`) when
  `ci_method = "boot"` or analytical confidence intervals
  (`ci_method = "analytical"`). Use `ci_method = "boot"` when the default method
  fails to compute confidence intervals and use `ci_method = "analytical"` if
  bootstrapped intervals cannot be calculated at all. Note that the default
  computation method is preferred.

* `check_predictions()` accepts a `bandwidth` argument (smoothing bandwidth),
  which is passed down to the `plot()` methods density-estimation.

* `check_predictions()` gains a `type` argument, which is passed down to the
  `plot()` method to change plot-type (density or discrete dots/intervals).
  By default, `type` is set to `"default"` for models without discrete outcomes,
  and else `type = "discrete_interval"`.

* `performance_accuracy()` now includes confidence intervals, and reports those
  by default (the standard error is no longer reported, but still included).

## Bug fixes

* Fixed issue in `check_collinearity()` for _fixest_ models that used `i()`
  to create interactions in formulas.

# performance 0.10.3

## New functions

* `item_discrimination()`, to calculate the discrimination of a scale's items.

## Support for new models

* `model_performance()`, `check_overdispersion()`, `check_outliers()` and `r2()`
  now work with objects of class `fixest_multi` (@etiennebacher, #554).

* `model_performance()` can now return the "Weak instruments" statistic and
  p-value for models of class `ivreg` with `metrics = "weak_instruments"`
  (@etiennebacher, #560).

* Support for `mclogit` models.

## Changes to functions

* `test_*()` functions now automatically fit a null-model when only one model
  objects was provided for testing multiple models.

* Warnings in `model_performance()` for unsupported objects of class
  `BFBayesFactor` can now be suppressed with `verbose = FALSE`.

* `check_predictions()` no longer fails with issues when `re_formula = NULL`
  for mixed models, but instead gives a warning and tries to compute posterior
  predictive checks with `re_formuka = NA`.

* `check_outliers()` now also works for meta-analysis models from packages
  *metafor* and *meta*.

* `plot()` for `performance::check_model()` no longer produces a normal QQ plot
  for GLMs. Instead, it now shows a half-normal QQ plot of the absolute value
  of the standardized deviance residuals.

## Bug fixes

* Fixed issue in `print()` method for `check_collinearity()`, which could mix
  up the correct order of parameters.

# performance 0.10.2

## General

* Revised usage of `insight::get_data()` to meet forthcoming changes in the
  _insight_ package.

## Changes to functions

* `check_collinearity()` now accepts `NULL` for the `ci` argument.

## Bug fixes

* Fixed issue in `item_difficulty()` with detecting the maximum values of an
  item set. Furthermore, `item_difficulty()` gets a `maximum_value` argument
  in case no item contains the maximum value due to missings.

# performance 0.10.1

## General

* Minor improvements to the documentation.

## Changes to functions

* `icc()` and `r2_nakagawa()` get `ci` and `iterations` arguments, to compute
  confidence intervals for the ICC resp. R2, based on bootstrapped sampling.

* `r2()` gets `ci`, to compute (analytical) confidence intervals for the R2.

* The model underlying `check_distribution()` was now also trained to detect
  cauchy, half-cauchy and inverse-gamma distributions.

* `model_performance()` now allows to include the ICC for Bayesian models.

## Bug fixes

* `verbose` didn't work for `r2_bayes()` with `BFBayesFactor` objects.

* Fixed issues in `check_model()` for models with convergence issues that lead
  to `NA` values in residuals.

* Fixed bug in `check_outliers` whereby passing multiple elements to the
  threshold list generated an error (#496).

* `test_wald()` now warns the user about inappropriate F test and calls
  `test_likelihoodratio()` for binomial models.

* Fixed edge case for usage of `parellel::detectCores()` in `check_outliers()`.

# performance 0.10.0

## Breaking Change

* The minimum needed R version has been bumped to `3.6`.

* The alias `performance_lrt()` was removed. Use `test_lrt()` resp.
  `test_likelihoodratio()`.

## New functions

* Following functions were moved from package *parameters* to *performance*:
  `check_sphericity_bartlett()`, `check_kmo()`, `check_factorstructure()` and
  `check_clusterstructure()`.

## Changes to functions

* `check_normality()`, `check_homogeneity()` and `check_symmetry()` now works
  for `htest` objects.

* Print method for `check_outliers()` changed significantly: now states the
  methods, thresholds, and variables used, reports outliers per variable (for
  univariate methods) as well as any observation flagged for several
  variables/methods. Includes a new optional ID argument to add along the
  row number in the output (@rempsyc #443).

* `check_outliers()` now uses more conventional outlier thresholds. The `IQR`
  and confidence interval methods now gain improved distance scores that
  are continuous instead of discrete.

## Bug Fixes

* Fixed wrong *z*-score values when using a vector instead of a data frame in
  `check_outliers()` (#476).

* Fixed `cronbachs_alpha()` for objects from `parameters::principal_component()`.

# performance 0.9.2

## General

* `print()` methods for `model_performance()` and `compare_performance()` get a
  `layout` argument, which can be `"horizontal"` (default) or `"vertical"`, to
  switch the layout of the printed table.

* Improved speed performance for `check_model()` and some other
  `performance_*()` functions.

* Improved support for models of class `geeglm`.

## Changes to functions

* `check_model()` gains a `show_dots` argument, to show or hide data points.
  This is particular useful for models with many observations, where generating
  the plot would be very slow.

## Bug Fixes

* Fixes wrong column names in `model_performance()` output for `kmeans` objects
  (#453)

# performance 0.9.1

## Breaking

* The formerly "conditional" ICC in `icc()` is now named "unadjusted" ICC.

## New functions

* `performance_cv()` for cross-validated model performance.

## Support for new models

* Added support for models from package *estimator*.

## Changes to functions

* `check_overdispersion()` gets a `plot()` method.

* `check_outliers()` now also works for models of classes `gls` and `lme`. As a
  consequence, `check_model()` will no longer fail for these models.

* `check_collinearity()` now includes the confidence intervals for the VIFs and
  tolerance values.

* `model_performance()` now also includes within-subject R2 measures, where
  applicable.

* Improved handling of random effects in `check_normality()` (i.e. when argument
  `effects = "random"`).

## Bug fixes

* `check_predictions()` did not work for GLMs with matrix-response.

* `check_predictions()` did not work for logistic regression models (i.e. models
  with binary response) from package *glmmTMB*

* `item_split_half()` did not work when the input data frame or matrix only
  contained two columns.

* Fixed wrong computation of `BIC` in `model_performance()` when models had
  transformed response values.

* Fixed issues in `check_model()` for GLMs with matrix-response.

# performance 0.9.0

## New functions

* `check_concurvity()`, which returns GAM concurvity measures (comparable to
  collinearity checks).

## Changes to functions

### Check functions

* `check_predictions()`, `check_collinearity()` and `check_outliers()` now
  support (mixed) regression models from `BayesFactor`.

* `check_zeroinflation()` now also works for `lme4::glmer.nb()` models.

* `check_collinearity()` better supports GAM models.

### Test functions

* `test_performance()` now calls `test_lrt()` or `test_wald()` instead of
  `test_vuong()` when package *CompQuadForm* is missing.

* `test_performance()` and `test_lrt()` now compute the corrected log-likelihood
  when models with transformed response variables (such as log- or
  sqrt-transformations) are passed to the functions.

### Model performance functions

* `performance_aic()` now corrects the AIC value for models with transformed
  response variables. This also means that comparing models using
  `compare_performance()` allows comparisons of AIC values for models with and
  without transformed response variables.

* Also, `model_performance()` now corrects both AIC and BIC values for models
  with transformed response variables.

### Plotting and printing

* The `print()` method for `binned_residuals()` now prints a short summary of
  the results (and no longer generates a plot). A `plot()` method was added to
  generate plots.

* The `plot()` output for `check_model()` was revised:

  - For binomial models, the constant variance plot was omitted, and a binned
    residuals plot included.

  - The density-plot that showed normality of residuals was replaced by the
    posterior predictive check plot.

## Bug fixes

* `model_performance()` for models from *lme4* did not report AICc when
  requested.

* `r2_nakagawa()` messed up order of group levels when `by_group` was `TRUE`.

# performance 0.8.0

## Breaking Changes

* The `ci`-level in `r2()` for Bayesian models now defaults to `0.95`, to be in
  line with the latest changes in the *bayestestR* package.

* S3-method dispatch for `pp_check()` was revised, to avoid problems with the
  _bayesplot_ package, where the generic is located.

## General

* Minor revisions to wording for messages from some of the check-functions.

* `posterior_predictive_check()` and `check_predictions()` were added as aliases
  for `pp_check()`.

## New functions

* `check_multimodal()` and `check_heterogeneity_bias()`. These functions will be
  removed from the _parameters_ packages in the future.

## Changes to functions

* `r2()` for linear models can now compute confidence intervals, via the `ci`
  argument.

## Bug fixes

* Fixed issues in `check_model()` for Bayesian models.

* Fixed issue in `pp_check()` for models with transformed response variables, so
  now predictions and observed response values are on the same (transformed)
  scale.

# performance 0.7.3

## Changes to functions

* `check_outliers()` has new `ci` (or `hdi`, `eti`) method to filter based on
  Confidence/Credible intervals.

* `compare_performance()` now also accepts a list of model objects.

* `performance_roc()` now also works for binomial models from other classes than
  *glm*.

* Several functions, like `icc()` or `r2_nakagawa()`, now have an
  `as.data.frame()` method.

* `check_collinearity()` now correctly handles objects from forthcoming *afex*
  update.

# performance 0.7.2

## New functions

* `performance_mae()` to calculate the mean absolute error.

## Bug fixes

* Fixed issue with `"data length differs from size of matrix"` warnings in
  examples in forthcoming R 4.2.

* Fixed issue in `check_normality()` for models with sample size larger than

5.000 observations.

* Fixed issue in `check_model()` for *glmmTMB* models.

* Fixed issue in `check_collinearity()` for *glmmTMB* models with
  zero-inflation, where the zero-inflated model was an intercept-only model.

# performance 0.7.1

## New supported models

* Add support for `model_fit` (*tidymodels*).

* `model_performance` supports *kmeans* models.

## General

* Give more informative warning when `r2_bayes()` for *BFBayesFactor* objects
  can't be calculated.

* Several `check_*()` functions now return informative messages for invalid
  model types as input.

* `r2()` supports `mhurdle` (*mhurdle*) models.

* Added `print()` methods for more classes of `r2()`.

* The `performance_roc()` and `performance_accuracy()` functions unfortunately
  had spelling mistakes in the output columns: *Sensitivity* was called
  *Sensivity* and *Specificity* was called *Specifity*. We think these are
  understandable mistakes :-)

## Changes to functions

### `check_model()`

* `check_model()` gains more arguments, to customize plot appearance.

* Added option to detrend QQ/PP plots in `check_model()`.

### `model_performance()`

* The `metrics` argument from `model_performance()` and `compare_performance()`
  gains a `"AICc"` option, to also compute the 2nd order AIC.

* `"R2_adj"` is now an explicit option in the `metrics` argument from
  `model_performance()` and `compare_performance()`.

### Other functions

* The default-method for `r2()` now tries to compute an r-squared for all models
  that have no specific `r2()`-method yet, by using following formula:
  `1-sum((y-y_hat)^2)/sum((y-y_bar)^2))`

* The column name `Parameter` in `check_collinearity()` is now more
  appropriately named `Term`.

## Bug fixes

* `test_likelihoodratio()` now correctly sorts models with identical fixed
  effects part, but different other model parts (like zero-inflation).

* Fixed incorrect computation of models from inverse-Gaussian families, or
  Gaussian families fitted with `glm()`.

* Fixed issue in `performance_roc()` for models where outcome was not 0/1
  coded.

* Fixed issue in `performance_accuracy()` for logistic regression models when
  `method = "boot"`.

* `cronbachs_alpha()` did not work for `matrix`-objects, as stated in the docs.
  It now does.

# performance 0.7.0

## General

* Roll-back R dependency to R >= 3.4.

## Breaking Changes

* `compare_performance()` doesn't return the models' Bayes Factors, now returned
  by `test_performance()` and `test_bf()`.

## New functions to test or compare models

* `test_vuong()`, to compare models using Vuong's (1989) Test.

* `test_bf()`, to compare models using Bayes factors.

* `test_likelihoodratio()` as an alias for `performance_lrt()`.

* `test_wald()`, as a rough approximation for the LRT.

* `test_performance()`, to run the most relevant and appropriate tests based on
  the input.

## Changes to functions

### `performance_lrt()`

* `performance_lrt()` get an alias `test_likelihoodratio()`.

* Does not return AIC/BIC now (as they are not related to LRT *per se* and can
  be easily obtained with other functions).

* Now contains a column with the difference in degrees of freedom between
  models.

* Fixed column names for consistency.

### `model_performance()`

* Added more diagnostics to models of class `ivreg`.

### Other functions

* Revised computation of `performance_mse()`, to ensure that it's always based
  on response residuals.

* `performance_aic()` is now more robust.

## Bug fixes

* Fixed issue in `icc()` and `variance_decomposition()` for multivariate
  response models, where not all model parts contained random effects.

* Fixed issue in `compare_performance()` with duplicated rows.

* `check_collinearity()` no longer breaks for models with rank deficient model
  matrix, but gives a warning instead.

* Fixed issue in `check_homogeneity()` for `method = "auto"`, which wrongly
  tested the response variable, not the residuals.

* Fixed issue in `check_homogeneity()` for edge cases where predictor had
  non-syntactic names.

# performance 0.6.1

## General

* `check_collinearity()` gains a `verbose` argument, to toggle warnings and
  messages.

## Bug fixes

* Fixed examples, now using suggested packages only conditionally.

# performance 0.6.0

## General

* `model_performance()` now supports `margins`, `gamlss`, `stanmvreg` and
  `semLme`.

## New functions

* `r2_somers()`, to compute Somers' Dxy rank-correlation as R2-measure for
  logistic regression models.

* `display()`, to print output from package-functions into different formats.
  `print_md()` is an alias for `display(format = "markdown")`.

## Changes to functions

### `model_performance()`

* `model_performance()` is now more robust and doesn't fail if an index could
  not be computed. Instead, it returns all indices that were possible to
  calculate.

* `model_performance()` gains a default-method that catches all model objects
  not previously supported. If model object is also not supported by the
  default-method, a warning is given.

* `model_performance()` for metafor-models now includes the degrees of freedom
  for Cochran's Q.

### Other functions

* `performance_mse()` and `performance_rmse()` now always try to return the
  (R)MSE on the response scale.

* `performance_accuracy()` now accepts all types of linear or logistic
  regression models, even if these are not of class `lm` or `glm`.

* `performance_roc()` now accepts all types of logistic regression models, even
  if these are not of class `glm`.

* `r2()` for mixed models and `r2_nakagawa()` gain a `tolerance`-argument, to
  set the tolerance level for singularity checks when computing random effect
  variances for the conditional r-squared.

## Bug fixes

* Fixed issue in `icc()` introduced in the last update that make `lme`-models
  fail.

* Fixed issue in `performance_roc()` for models with factors as response.

# performance 0.5.1

## Breaking changes

* Column names for `model_performance()` and `compare_performance()` were
  changed to be in line with the _easystats_ naming convention: `LOGLOSS` is now
  `Log_loss`, `SCORE_LOG` is `Score_log` and `SCORE_SPHERICAL` is now
  `Score_spherical`.

## New functions
* `r2_posterior()` for Bayesian models to obtain posterior distributions of
  R-squared.

## Changes to functions

* `r2_bayes()` works with Bayesian models from `BayesFactor` ( #143 ).

* `model_performance()` works with Bayesian models from `BayesFactor` ( #150 ).

* `model_performance()` now also includes the residual standard deviation.

* Improved formatting for Bayes factors in `compare_performance()`.

* `compare_performance()` with `rank = TRUE` doesn't use the `BF` values when
  `BIC` are present, to prevent "double-dipping" of the BIC values (#144).

* The `method` argument in `check_homogeneity()` gains a `"levene"` option, to
  use Levene's Test for homogeneity.

## Bug fixes

* Fix bug in `compare_performance()` when `...` arguments were function calls to
  regression objects, instead of direct function calls.

# performance 0.5.0

## General

* `r2()` and `icc()` support `semLME` models (package *smicd*).

* `check_heteroscedasticity()` should now also work with zero-inflated mixed
  models from *glmmTMB* and *GLMMadpative*.

* `check_outliers()` now returns a logical vector. Original numerical vector is
  still accessible via `as.numeric()`.

## New functions

* `pp_check()` to compute posterior predictive checks for frequentist models.

## Bug fixes

* Fixed issue with incorrect labeling of groups from `icc()` when `by_group =
  TRUE`.

* Fixed issue in `check_heteroscedasticity()` for mixed models where sigma could
  not be calculated in a straightforward way.

* Fixed issues in `check_zeroinflation()` for `MASS::glm.nb()`.

* Fixed CRAN check issues.

# performance 0.4.8

## General

* Removed suggested packages that have been removed from CRAN.

## Changes to functions

* `icc()` now also computes a "classical" ICC for `brmsfit` models. The former
  way of calculating an "ICC" for `brmsfit` models is now available as new
  function called `variance_decomposition()`.

## Bug fixes

* Fix issue with new version of *bigutilsr* for `check_outliers()`.

* Fix issue with model order in `performance_lrt()`.

# performance 0.4.7

## General

* Support for models from package *mfx*.

## Changes to functions

* `model_performance.rma()` now includes results from heterogeneity test for
  meta-analysis objects.

* `check_normality()` now also works for mixed models (with the limitation that
  studentized residuals are used).

* `check_normality()` gets an `effects`-argument for mixed models, to check
  random effects for normality.

## Bug fixes

* Fixed issue in `performance_accuracy()` for binomial models when response
  variable had non-numeric factor levels.

* Fixed issues in `performance_roc()`, which printed 1 - AUC instead of AUC.

# performance 0.4.6

## General

* Minor revisions to `model_performance()` to meet changes in *mlogit* package.

* Support for `bayesx` models.

## Changes to functions

* `icc()` gains a `by_group` argument, to compute ICCs per different group
  factors in mixed models with multiple levels or cross-classified design.

* `r2_nakagawa()` gains a `by_group` argument, to compute explained variance at
  different levels (following the variance-reduction approach by Hox 2010).

* `performance_lrt()` now works on *lavaan* objects.

## Bug fixes

* Fix issues in some functions for models with logical dependent variable.

* Fix bug in `check_itemscale()`, which caused multiple computations of skewness
  statistics.

* Fix issues in `r2()` for *gam* models.

# performance 0.4.5

## General

* `model_performance()` and `r2()` now support *rma*-objects from package
  *metafor*, *mlm* and *bife* models.

## Changes to functions

* `compare_performance()` gets a `bayesfactor` argument, to include or exclude
  the Bayes factor for model comparisons in the output.

* Added `r2.aov()`.

## Bug fixes

* Fixed issue in `performance_aic()` for models from package *survey*, which
  returned three different AIC values. Now only the AIC value is returned.

* Fixed issue in `check_collinearity()` for *glmmTMB* models when zero-inflated
  formula only had one predictor.

* Fixed issue in `check_model()` for *lme* models.

* Fixed issue in `check_distribution()` for *brmsfit* models.

* Fixed issue in `check_heteroscedasticity()` for *aov* objects.

* Fixed issues for *lmrob* and *glmrob* objects.
