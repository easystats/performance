# Equivalence test for the RMSEA of SEM and CFA models

`test_rmsea_equivalence()` tests whether the population RMSEA of a
**lavaan** model is below one or more tolerance thresholds. For each
threshold, the null hypothesis is that the RMSEA is equal to or larger
than the threshold. A small p-value supports equivalence, which means
the model fits at least as well as the threshold demands (Yuan et al.,
2016).

## Usage

``` r
test_rmsea_equivalence(
  model,
  thresholds = c(excellent = 0.01, close = 0.05, fair = 0.08, mediocre = 0.1),
  alpha = 0.05,
  ...
)
```

## Arguments

- model:

  A **lavaan** model.

- thresholds:

  A named numeric vector of RMSEA values, for example
  `c(excellent = 0.01, close = 0.05, fair = 0.08, mediocre = 0.10)`,
  which is the default. The names are used as labels.

- alpha:

  Significance level of the tests.

- ...:

  Arguments passed to
  [`lavaan::fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html).

## Value

A data frame with class `test_rmsea_equivalence` and one row per
threshold. The columns are `Label`, `Threshold`, `RMSEA`, `p`, and
`Equivalent` (`TRUE` if `p < alpha`).

## Details

The test uses the noncentral chi-squared distribution of the model
chi-squared statistic, as the not-close-fit test in **lavaan**
(`rmsea.notclose.pvalue`), with the threshold as null value. The
function does not cover equivalence tests for other fit indices, such as
the SRMR.

## References

Yuan, K.-H., Chan, W., Marcoulides, G. A., and Bentler, P. M. (2016).
Assessing Structural Equation Models by Equivalence Testing With
Adjusted Fit Indexes. Structural Equation Modeling, 23(3), 319-330.
[doi:10.1080/10705511.2015.1065414](https://doi.org/10.1080/10705511.2015.1065414)

## Examples

``` r
model <- lavaan::cfa(
  "visual =~ x1 + x2 + x3; textual =~ x4 + x5 + x6; speed =~ x7 + x8 + x9",
  data = lavaan::HolzingerSwineford1939
)
test_rmsea_equivalence(model)
#> # Equivalence test for the RMSEA
#> 
#> Label     | Threshold | RMSEA |      p | Equivalent
#> ---------------------------------------------------
#> excellent |     0.010 | 0.092 | > .999 |      FALSE
#> close     |     0.050 | 0.092 | > .999 |      FALSE
#> fair      |     0.080 | 0.092 |  0.840 |      FALSE
#> mediocre  |     0.100 | 0.092 |  0.287 |      FALSE
#>  
#> H0: population RMSEA >= threshold. Equivalent: p < 0.05.
```
