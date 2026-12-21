# Guttman's Lambda Reliability Coefficients

Compute Guttman's lower bounds of reliability (lambda 1 to 6) for a set
of items or a scale. Lambda 3 equals Cronbach's alpha. The bounds
complement
[`item_reliability()`](https://easystats.github.io/performance/reference/item_reliability.md),
[`item_split_half()`](https://easystats.github.io/performance/reference/item_split_half.md)
and
[`item_omega()`](https://easystats.github.io/performance/reference/item_omega.md).

## Usage

``` r
item_guttman(x, lambda4 = TRUE, verbose = TRUE)
```

## Arguments

- x:

  A data frame or matrix with items in columns.

- lambda4:

  Logical, if `TRUE` (default), lambda 4 (the largest split-half
  reliability) is computed with
  [`psych::splitHalf()`](https://rdrr.io/pkg/psych/man/splitHalf.html).
  This requires the **psych** package. If `FALSE`, lambda 4 is `NA`.

- verbose:

  Toggle warnings and messages.

## Value

A data frame with one row and the columns `Lambda_1` to `Lambda_6`.
Higher values indicate higher reliability. `Lambda_2` is at least as
large as `Lambda_3` (Cronbach's alpha).

## Details

All coefficients are computed from the covariance matrix `C` of the
items (rows with missing values are removed), with `k` items and total
variance `V = sum(C)`.

- Lambda 1: `1 - sum(diag(C)) / V`.

- Lambda 2: lambda 1 plus `sqrt(k / (k - 1) * sum(C_ij^2)) / V` for
  `i != j`.

- Lambda 3: `k / (k - 1) * lambda 1`, which is Cronbach's alpha.

- Lambda 4: largest split-half reliability over all splits of the items
  into two halves. For more than 16 items, **psych** samples the splits.

- Lambda 5: lambda 1 plus `2 * sqrt(max_j sum_i C_ij^2) / V` for
  `i != j`.

- Lambda 6: `1 - sum(e_j^2) / V`, where `e_j^2` is the residual variance
  of item `j` in the regression on all other items.

## References

- Guttman, L. (1945). A basis for analyzing test-retest reliability.
  Psychometrika, 10(4), 255-282.
  [doi:10.1007/BF02288892](https://doi.org/10.1007/BF02288892)

- Revelle, W., & Zinbarg, R. E. (2009). Coefficients alpha, beta, omega,
  and the glb: Comments on Sijtsma. Psychometrika, 74(1), 145-154.
  [doi:10.1007/s11336-008-9102-z](https://doi.org/10.1007/s11336-008-9102-z)

## Examples

``` r
data(mtcars)
x <- mtcars[, c("cyl", "gear", "carb", "hp")]
item_guttman(x, lambda4 = FALSE)
#>     Lambda_1  Lambda_2   Lambda_3 Lambda_4  Lambda_5  Lambda_6
#> 1 0.07097405 0.1133995 0.09463206       NA 0.1229302 0.8468083

item_guttman(x)
#> Warning: Some items were negatively correlated with total scale and were automatically reversed.
#>     Lambda_1  Lambda_2   Lambda_3  Lambda_4  Lambda_5  Lambda_6
#> 1 0.07097405 0.1133995 0.09463206 0.1455098 0.1229302 0.8468083
```
