# Check assumptions of structural equation models

Checks assumptions of structural equation models fitted with *lavaan*.
The checks use the observed variables and the residual covariances of
the model. The visual panels of
[`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
for regression models rely on a single vector of residuals. Such a
vector does not exist for latent variable models, so
[`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
for `lavaan` models returns tables and has no
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) method.

## Usage

``` r
# S3 method for class 'lavaan'
check_model(
  model = NULL,
  check = "all",
  alpha = 0.001,
  z_threshold = 1.96,
  show_smooth = TRUE,
  verbose = TRUE,
  ...
)
```

## Arguments

- model:

  A `lavaan` model, as returned by
  [`lavaan::cfa()`](https://rdrr.io/pkg/lavaan/man/cfa.html),
  [`lavaan::sem()`](https://rdrr.io/pkg/lavaan/man/sem.html), or
  [`lavaan::lavaan()`](https://rdrr.io/pkg/lavaan/man/lavaan.html).

- check:

  Character vector, indicating which checks should be performed.
  Possible values are `"multivariate_normality"`, `"outliers"`, and
  `"residuals"`. By default (`"all"`), all checks are performed.

- alpha:

  Numeric, the significance level for the critical value of the squared
  Mahalanobis distance. Observations above the critical value of the
  chi-squared distribution are multivariate outliers.

- z_threshold:

  Numeric, the absolute value of the standardized residual covariance
  above which a pair of observed variables is flagged as a local misfit.

- show_smooth:

  Not used. Argument of the generic.

- verbose:

  Toggle warnings and messages.

- ...:

  Currently not used.

## Value

A list of class `check_model_lavaan` with the data frames
`MULTIVARIATE_NORMALITY`, `OUTLIERS`, and `RESIDUALS` (only for the
requested checks).

## Checks

- **Multivariate normality**: Mardia's tests of multivariate skewness
  and kurtosis of the observed variables. Maximum likelihood estimation
  assumes multivariate normality. Large samples reject normality for
  small deviations, so the statistics are more informative than the
  p-values.

- **Outliers**: Squared Mahalanobis distance of each observation to the
  sample mean of the observed variables, compared to the critical value
  of the chi-squared distribution with one degree of freedom per
  observed variable.

- **Residuals**: Standardized residual covariances from
  [`lavaan::lavResiduals()`](https://rdrr.io/pkg/lavaan/man/lavResiduals.html)
  (correlation residuals according to Bentler). Absolute values above
  `z_threshold` indicate pairs of observed variables whose covariance
  the model does not reproduce.

Models with ordered (categorical) indicators are not supported, because
Mahalanobis distances of ordinal data are not meaningful. Observations
with missing values are dropped for the first two checks. Multivariate
normality and outlier checks require raw observations. For models fitted
from sample covariances, use `check = "residuals"`.

## References

Mardia, K. V. (1970). Measures of multivariate skewness and kurtosis
with applications. Biometrika, 57(3), 519-530.

## Examples

``` r
model <- lavaan::cfa(
  "visual =~ x1 + x2 + x3
   textual =~ x4 + x5 + x6
   speed =~ x7 + x8 + x9",
  data = lavaan::HolzingerSwineford1939
)
check_model(model)
#> # Multivariate normality
#> 
#> Test            | Statistic |  df |      p
#> ------------------------------------------
#> Mardia skewness |   344.905 | 165 | < .001
#> Mardia kurtosis |     2.830 |     | 0.005 
#> 
#> # Multivariate outliers (Mahalanobis distance)
#> 
#> Obs | Distance_Mahalanobis | Critical_Value | Outlier
#> -----------------------------------------------------
#> 163 |               28.293 |         27.877 |    TRUE
#> 180 |               28.666 |         27.877 |    TRUE
#> Warning: 2 of 301 observations exceed the critical value (alpha = 0.001).
#> 
#> # Standardized residual covariances
#> 
#> Variable1 | Variable2 | Residual |      z | Large
#> -------------------------------------------------
#> x8        |        x7 |    0.075 |  4.823 |  TRUE
#> x5        |        x3 |   -0.151 | -4.157 |  TRUE
#> x9        |        x8 |   -0.032 | -4.132 |  TRUE
#> x9        |        x1 |    0.149 |  4.077 |  TRUE
#> x7        |        x1 |   -0.140 | -3.773 |  TRUE
#> x7        |        x2 |   -0.189 | -3.654 |  TRUE
#> x9        |        x3 |    0.147 |  3.518 |  TRUE
#> x3        |        x2 |    0.094 |  2.689 |  TRUE
#> x4        |        x1 |    0.071 |  2.679 |  TRUE
#> x6        |        x4 |   -0.009 | -2.588 |  TRUE
#> x9        |        x7 |   -0.038 | -2.325 |  TRUE
#> x6        |        x1 |    0.060 |  2.155 |  TRUE
#> x8        |        x4 |   -0.067 | -2.021 |  TRUE
#> x2        |        x1 |   -0.030 | -1.996 |  TRUE
#> Warning: 14 of 36 residual covariances exceed an absolute z of 1.96.
#> 
```
