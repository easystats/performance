# Check model for (non-)normality of residuals.

Check model for (non-)normality of residuals.

## Usage

``` r
check_normality(x, ...)

# S3 method for class 'merMod'
check_normality(x, effects = "fixed", ...)
```

## Arguments

- x:

  A model object.

- ...:

  Currently not used.

- effects:

  Should normality for residuals (`"fixed"`) or random effects
  (`"random"`) be tested? Only applies to mixed-effects models and to
  ANOVAs from package *afex* with within-subjects factors. For the
  latter, the random deviations are the residuals of the error strata of
  the underlying [`aov()`](https://rdrr.io/r/stats/aov.html) fit, which
  requires `include_aov = TRUE` when fitting the model. Each stratum
  (like `id`, `id:phase`) is tested separately. May be abbreviated.

## Value

The p-value of the test statistics. A p-value \< 0.05 indicates a
significant deviation from normal distribution. When a test is
performed, the `statistic` attribute contains the test statistic for
each p-value. For regression models (with `effects = "fixed"`), the `qq`
attribute contains the data for the Q-Q plot, the same data that
[`check_model()`](https://easystats.github.io/performance/reference/check_model.md)
uses with `residual_type = "normal"`: the sorted residuals (`y`) and
their theoretical quantiles (`x`). Its `qq_type` attribute is `"normal"`
for signed residuals against normal quantiles, or `"halfnormal"` for
absolute deviance residuals against half-normal quantiles.

## Details

`check_normality()` calls
[`stats::shapiro.test`](https://rdrr.io/r/stats/shapiro.test.html) and
checks the standardized residuals (or studentized residuals for mixed
models) for normal distribution. Note that this formal test almost
always yields significant results for the distribution of residuals and
visual inspection (e.g. Q-Q plots) are preferable. For generalized
linear models, no formal statistical test is carried out. Rather,
there's only a [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
method for GLMs. For Gaussian models, the Q-Q plot data are signed
residuals against normal quantiles. For other families, they are the
absolute values of the (standardized, where available) deviance
residuals against half-normal quantiles (in line with changes in
`plot.lm()` for R 4.3+).

## Note

For mixed-effects models, studentized residuals, and *not* standardized
residuals, are used for the test. There is also a
[`plot()`-method](https://easystats.github.io/see/articles/performance.html)
implemented in the [**see**-package](https://easystats.github.io/see/).

## See also

[`see::plot.see_check_normality()`](https://easystats.github.io/see/reference/plot.see_check_normality.html)
for options to customize the plot.

## Examples

``` r
m <<- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
check_normality(m)
#> OK: residuals appear as normally distributed (p = 0.230).
#> 

# plot results
x <- check_normality(m)
plot(x)


# \donttest{
# QQ-plot
plot(check_normality(m), type = "qq")


# PP-plot
plot(check_normality(m), type = "pp")

# }
```
