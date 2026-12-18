# Test the difference in R2 of nested linear models

Compares the R2 of nested linear models in sequential order. For each
model, the function returns R2, the change in R2 (delta R2) to the
previous model, a percentile bootstrap confidence interval of delta R2,
and the p-value of the F-test for the added predictors.

## Usage

``` r
test_r2(..., ci = 0.95, iterations = 1000, verbose = TRUE)
```

## Arguments

- ...:

  Two or more nested linear models (`lm`), fitted to the same data.

- ci:

  Confidence level of the bootstrap interval for delta R2. Use `NULL` to
  skip the bootstrap.

- iterations:

  Number of bootstrap samples.

- verbose:

  Toggle warnings and messages.

## Value

A data frame of class `test_performance` with the columns `Name`,
`Model`, `R2`, `R2_delta`, `CI_low`, `CI_high` (if `ci` is not `NULL`),
`df_diff`, `F`, and `p`.

## Details

Models are ordered by their residual degrees of freedom, as in
[`test_wald()`](https://easystats.github.io/performance/reference/test_performance.md).
The first model is the reference and has no delta R2. The bootstrap
resamples the rows of the data and refits all models in each sample.
Delta R2 is non-negative for nested models, so the percentile interval
is biased upwards and its lower limit is close to zero for small
effects. Set a seed with
[`set.seed()`](https://rdrr.io/r/base/Random.html) to reproduce the
interval. The F-test is the same test as
[`test_wald()`](https://easystats.github.io/performance/reference/test_performance.md)
and equals the test of delta R2 for nested linear models.

The R2 difference is only meaningful for linear models, for which the
total variance does not change between models. Generalized linear models
are not supported.

## See also

[`test_performance()`](https://easystats.github.io/performance/reference/test_performance.md),
[`test_wald()`](https://easystats.github.io/performance/reference/test_performance.md),
[`r2()`](https://easystats.github.io/performance/reference/r2.md)

## Examples

``` r
m1 <- lm(mpg ~ wt, data = mtcars)
m2 <- lm(mpg ~ wt + hp, data = mtcars)
m3 <- lm(mpg ~ wt + hp + qsec, data = mtcars)
set.seed(123)
test_r2(m1, m2, m3, iterations = 200)
#> Name | Model |   R2 | R2_delta |           CI | df_diff |     F |     p
#> -----------------------------------------------------------------------
#> m1   |    lm | 0.75 |          |              |         |       |      
#> m2   |    lm | 0.83 |     0.07 | [0.03, 0.16] |       1 | 12.53 | 0.001
#> m3   |    lm | 0.83 | 7.98e-03 | [0.00, 0.05] |       1 |  1.35 | 0.255
#> Models were detected as nested (in terms of fixed parameters) and are compared in sequential order.
```
