# Check model for independence of residuals.

Check model for independence of residuals, i.e. for autocorrelation of
error terms.

## Usage

``` r
check_autocorrelation(x, ...)

# Default S3 method
check_autocorrelation(x, nsim = 1000, maximum_lag = NULL, ...)

# S3 method for class 'performance_simres'
check_autocorrelation(x, time = NULL, maximum_lag = NULL, ...)
```

## Arguments

- x:

  A model object, or an object returned by
  [`simulate_residuals()`](https://easystats.github.io/performance/reference/simulate_residuals.md).

- ...:

  Currently not used for models. For simulated residuals, arguments are
  passed to
  [`DHARMa::testTemporalAutocorrelation()`](https://florianhartig.github.io/DHARMa/reference/testTemporalAutocorrelation.html).

- nsim:

  Number of simulations for the Durbin-Watson-Test.

- maximum_lag:

  Maximum lag of the residual autocorrelation function. Defaults to the
  default selected by
  [`stats::acf()`](https://rdrr.io/r/stats/acf.html).

- time:

  A vector with time values to specify the temporal order of the data.
  Only used if `x` is an object returned by
  [`simulate_residuals()`](https://easystats.github.io/performance/reference/simulate_residuals.md)
  or by `DHARMa`.

## Value

Invisibly returns the p-value of the test statistics. A p-value \< 0.05
indicates autocorrelated residuals. The Durbin-Watson statistic is
available in the `statistic` attribute. The attribute `acf` is a data
frame with the columns `Lag`, `ACF`, `CI_low` and `CI_high`. It holds
the autocorrelation of the residuals at positive lags in observation
steps and the bounds `+-qnorm(0.975) / sqrt(n)` for independent
residuals. Here, `n` counts nonmissing residuals.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws this
residual autocorrelogram and requires the *see* package.

## Details

Performs a Durbin-Watson-Test to check for autocorrelated residuals. In
case of autocorrelation, robust standard errors return more accurate
results for the estimates, or maybe a mixed model with error term for
the cluster groups should be used.

The autocorrelogram uses the residuals in the order of the observations
in the model. For simulated residuals, the (mean) scaled residuals are
ordered by `time`. Missing values are passed through by
[`stats::acf()`](https://rdrr.io/r/stats/acf.html).

## See also

Other functions to check model assumptions and and assess model quality:
[`check_collinearity()`](https://easystats.github.io/performance/reference/check_collinearity.md),
[`check_convergence()`](https://easystats.github.io/performance/reference/check_convergence.md),
[`check_heteroscedasticity()`](https://easystats.github.io/performance/reference/check_heteroscedasticity.md),
[`check_homogeneity()`](https://easystats.github.io/performance/reference/check_homogeneity.md),
[`check_model()`](https://easystats.github.io/performance/reference/check_model.md),
[`check_outliers()`](https://easystats.github.io/performance/reference/check_outliers.md),
[`check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.md),
[`check_predictions()`](https://easystats.github.io/performance/reference/check_predictions.md),
[`check_singularity()`](https://easystats.github.io/performance/reference/check_singularity.md),
[`check_zeroinflation()`](https://easystats.github.io/performance/reference/check_zeroinflation.md)

## Examples

``` r
m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
check_autocorrelation(m)
#> OK: Residuals appear to be independent and not autocorrelated (p = 0.270).
attr(check_autocorrelation(m), "acf")
#>    Lag         ACF    CI_low  CI_high
#> 1    1  0.07779144 -0.346476 0.346476
#> 2    2  0.11807077 -0.346476 0.346476
#> 3    3  0.01413990 -0.346476 0.346476
#> 4    4 -0.29139765 -0.346476 0.346476
#> 5    5  0.07391411 -0.346476 0.346476
#> 6    6 -0.01271798 -0.346476 0.346476
#> 7    7 -0.01422317 -0.346476 0.346476
#> 8    8  0.26270645 -0.346476 0.346476
#> 9    9 -0.11940433 -0.346476 0.346476
#> 10  10 -0.05036359 -0.346476 0.346476
#> 11  11 -0.12226970 -0.346476 0.346476
#> 12  12 -0.14761230 -0.346476 0.346476
#> 13  13 -0.08375849 -0.346476 0.346476
#> 14  14 -0.17973713 -0.346476 0.346476
#> 15  15 -0.05885161 -0.346476 0.346476

# \donttest{
if (insight::check_if_installed("see", quietly = TRUE)) {
  plot(check_autocorrelation(m))
}

# }
```
