# Multiple correlation R from R2 values

Transform R2 values into multiple correlations R, the square root of R2.
The methods apply [`sqrt()`](https://rdrr.io/r/base/MathFun.html) to all
R2 values of the output of
[`r2()`](https://easystats.github.io/performance/reference/r2.md) and
[`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md).
R2 values are renamed to R, for example `R2` becomes `R` and
`R2_adjusted` becomes `R_adjusted`. Other indices of
[`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
remain unchanged.

## Usage

``` r
# S3 method for class 'performance_model'
sqrt(x)

# S3 method for class 'r2_generic'
sqrt(x)

# S3 method for class 'r2_pseudo'
sqrt(x)

# S3 method for class 'r2_nakagawa'
sqrt(x)
```

## Arguments

- x:

  An object returned by
  [`r2()`](https://easystats.github.io/performance/reference/r2.md)
  (classes `r2_generic`, `r2_pseudo`, or `r2_nakagawa`), or by
  [`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md).

## Value

For
[`model_performance()`](https://easystats.github.io/performance/reference/model_performance.md)
output, a data frame of class `performance_model` with the R2 columns
replaced by R columns. For
[`r2()`](https://easystats.github.io/performance/reference/r2.md)
output, a list with the R2 values replaced by R values. Negative values
(possible for adjusted R2) have no real square root and return `NaN`
with a warning.

## Examples

``` r
m <- lm(mpg ~ disp * hp, data = mtcars)
sqrt(r2(m))
#> $R
#>         R 
#> 0.9054554 
#> 
#> $R_adjusted
#> adjusted R 
#>  0.8947332 
#> 
#> attr(,"p")
#>        value 
#> 1.498982e-10 
#> attr(,"F")
#>    value 
#> 42.47518 
#> attr(,"df")
#> numdf 
#>     3 
#> attr(,"df_residual")
#> dendf 
#>    28 
#> attr(,"model_type")
#> [1] "Linear"
sqrt(model_performance(m))
#> # Indices of model performance
#> 
#> AIC   |  AICc |   BIC |     R | R_adjusted |  RMSE | Sigma
#> ----------------------------------------------------------
#> 159.9 | 162.2 | 167.2 | 0.905 |      0.895 | 2.518 | 2.692
```
