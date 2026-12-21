# Level-specific R2 for two-level mixed models

Computes the proportional reduction in variance at level 1 (within
groups) and level 2 (between groups) of a linear mixed model with one
grouping factor, relative to the null (intercept-only) model. Two
measures are returned: the R2 of Snijders and Bosker (1994) and the
proportional reduction of variance (PRV) of Raudenbush and Bryk (2002).

## Usage

``` r
r2_multilevel(model, null_model = NULL, ...)
```

## Arguments

- model:

  A linear mixed model with one grouping factor.

- null_model:

  Optional, the null model (random intercept only, no fixed effects
  predictors). If `NULL`, the null model is fitted by updating `model`
  with the formula `response ~ 1 + (1 | group)`. This works for models
  that [`update()`](https://rdrr.io/r/stats/update.html) accepts a
  `formula` for, such as *lme4* and *glmmTMB* models.

- ...:

  Currently not used.

## Value

A data frame with one row per level and the columns `Level`,
`R2_Snijders_Bosker`, and `PRV_Raudenbush_Bryk`.

## Details

With residual variance \\(\sigma^2\\), random intercept variance
\\(\tau^2\\), and the harmonic mean of the group sizes \\(B\\), the
measures are, where subscript \\(f\\) denotes the fitted and \\(0\\) the
null model:

- Snijders-Bosker, level 1: \\(1 - (\sigma^2_f + \tau^2_f) /
  (\sigma^2_0 + \tau^2_0)\\)

- Snijders-Bosker, level 2: \\(1 - (\sigma^2_f / B + \tau^2_f) /
  (\sigma^2_0 / B + \tau^2_0)\\)

- Raudenbush-Bryk, level 1: \\(1 - \sigma^2_f / \sigma^2_0\\)

- Raudenbush-Bryk, level 2: \\(1 - \tau^2_f / \tau^2_0\\)

The Snijders-Bosker measures are derived for random intercept models.
Both measures can be negative when predictors increase the estimated
variance component. For models with random slopes, \\(\tau^2\\) is the
random intercept variance, which depends on the centering (zero point)
of the predictors with random slopes; therefore, the level 2 measures
should be interpreted with caution when those predictors are not
meaningfully centered (e.g., group-mean or grand-mean centered).

## References

- Raudenbush, S. W., and Bryk, A. S. (2002). Hierarchical Linear Models:
  Applications and Data Analysis Methods (2nd ed.). Sage.

- Snijders, T. A. B., and Bosker, R. J. (1994). Modeled variance in
  two-level models. Sociological Methods and Research, 22(3), 342-363.
  [doi:10.1177/0049124194022003004](https://doi.org/10.1177/0049124194022003004)

## See also

[`r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.md),
[`r2()`](https://easystats.github.io/performance/reference/r2.md)

## Examples

``` r
model <- lme4::lmer(Sepal.Length ~ Petal.Length + (1 | Species), data = iris)
r2_multilevel(model)
#>               Level R2_Snijders_Bosker PRV_Raudenbush_Bryk
#> 1  Level 1 (within)         -0.4307038           0.5687593
#> 2 Level 2 (between)         -0.8413347          -0.8532580
```
