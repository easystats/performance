# Accuracy of predictions from model fit

This function calculates the predictive accuracy of linear or logistic
regression models.

## Usage

``` r
performance_accuracy(
  model,
  method = "cv",
  k = 5,
  n = 1000,
  ci = 0.95,
  verbose = TRUE,
  metric = NULL
)
```

## Arguments

- model:

  A linear or logistic regression model. A mixed-effects model is also
  accepted.

- method:

  Character string, indicating whether cross-validation
  (`method = "cv"`) or bootstrapping (`method = "boot"`) is used to
  compute the accuracy values.

- k:

  The number of folds for the k-fold cross-validation.

- n:

  Number of bootstrap-samples.

- ci:

  The level of the confidence interval.

- verbose:

  Toggle warnings.

- metric:

  Score for linear models. `"correlation"` uses Pearson correlation, and
  `"r2"` uses held-out R2 with `method = "cv"`. The default (`NULL`)
  selects Pearson correlation for linear models and AUC for logistic
  models.

## Value

A list containing the mean score (`Accuracy`), its standard deviation
across resamples (`SE`), the interval level and empirical limits (`CI`,
`CI_low`, `CI_high`), and the score used (`Method`).

## Details

With `metric = "r2"`, each cross-validation fold uses the sum of squared
prediction errors and the sum of squared deviations from the observed
response mean in the test fold. The score is one minus the ratio of
these sums, so negative held-out R2 is possible. Summaries use folds
with finite scores. Folds with constant responses have undefined R2.

## See also

[`performance_cv()`](https://easystats.github.io/performance/reference/performance_cv.md)
for R2 computed from pooled fold predictions.

## Examples

``` r
model <- lm(mpg ~ wt + cyl, data = mtcars)
performance_accuracy(model)
#> # Accuracy of Model Predictions
#> 
#> Accuracy (95% CI): 90.64% [86.07%, 96.97%]
#> Method: Correlation between observed and predicted
performance_accuracy(model, metric = "r2")
#> # Accuracy of Model Predictions
#> 
#> Accuracy (95% CI): 64.80% [50.35%, 83.28%]
#> Method: Cross-validated R2

model <- glm(vs ~ wt + mpg, data = mtcars, family = "binomial")
performance_accuracy(model)
#> # Accuracy of Model Predictions
#> 
#> Accuracy (95% CI): 79.83% [62.92%, 100.00%]
#> Method: Area under Curve
```
