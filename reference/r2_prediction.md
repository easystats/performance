# Prediction-based R2

Calculates R2 from the model's predictions and the observed response.
The result does not depend on how the model is parameterized. In
contrast, [`summary.lm()`](https://rdrr.io/r/stats/summary.lm.html) and
[`r2()`](https://easystats.github.io/performance/reference/r2.md) for
linear models change the formula of R2 when the formula contains no
intercept, even if the model matrix contains an intercept column (see
\#491). R2 values from models without an intercept are not comparable to
those from models with one.

## Usage

``` r
r2_prediction(model, method = c("variance", "correlation"), ...)

# Default S3 method
r2_prediction(model, method = "variance", verbose = TRUE, ...)
```

## Arguments

- model:

  A statistical model with a numeric response. Predictions are obtained
  on the scale of the response with
  [`insight::get_predicted()`](https://easystats.github.io/insight/reference/get_predicted.html).

- method:

  Character. Either `"variance"` (default) or `"correlation"`. See
  'Details'.

- ...:

  Currently not used.

- verbose:

  Toggle warnings and messages.

## Value

A list of class `r2_generic` with the element `R2`.

## Details

With `method = "variance"`, R2 is `1 - Var(y - y_hat) / Var(y)`, where
`y` is the observed response and `y_hat` the predicted value. This
version can be negative if the predictions are worse than the mean of
the response.

With `method = "correlation"`, R2 is the squared Pearson correlation
between `y` and `y_hat`. This version is never negative and ignores
differences in location and scale between predictions and observations.

For linear models with an intercept, both methods equal the usual R2.

## See also

[`r2()`](https://easystats.github.io/performance/reference/r2.md),
[`r2_efron()`](https://easystats.github.io/performance/reference/r2_efron.md)

## Examples

``` r
data <- mtcars
data$M <- model.matrix(~ 1 + hp, data = data)
m1 <- lm(mpg ~ 1 + hp, data = data)
m2 <- lm(mpg ~ 0 + M, data = data) # same model, no intercept term

r2(m1)
#> # R2 for Linear Regression
#>        R2: 0.602
#>   adj. R2: 0.589
r2(m2)
#> # R2 for Linear Regression
#>        R2: 0.968
#>   adj. R2: 0.966

r2_prediction(m1)
#> # R2 for Prediction-based Regression
#>   prediction R2: 0.602
r2_prediction(m2)
#> # R2 for Prediction-based Regression
#>   prediction R2: 0.602
r2_prediction(m2, method = "correlation")
#> # R2 for Prediction-based Regression
#>   prediction R2: 0.602
```
