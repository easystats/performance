# Test random effects of mixed models

Tests each random effects term of a mixed model with a likelihood ratio
test against the model without this term, similar to
[`lmerTest::ranova()`](https://rdrr.io/pkg/lmerTest/man/ranova.html). A
term is tested with all its random slopes and correlations.

## Usage

``` r
test_random(x, ...)
```

## Arguments

- x:

  A mixed model of class `lmerMod`, `glmerMod` (**lme4**) or `glmmTMB`
  (**glmmTMB**). Only the conditional model of `glmmTMB` models is
  tested.

- ...:

  Currently not used.

## Value

A data frame with class `test_random` and one row per random effects
term. Columns are the term (`Term`), the log-likelihoods of the full
model and the model without the term (`LogLik_full`, `LogLik_reduced`),
the test statistic (`Chi2`), the degrees of freedom (`df`), the p-value
of the chi-squared test (`p`), and the p-value that accounts for the
null variance being on the boundary of the parameter space
(`p_boundary`).

## Details

Each term is removed from the model, and the reduced model is refitted.
The reduced model keeps the fixed effects and all other random effects
terms of the full model. If the removed term is the only random effects
term, the reduced model is a linear or generalized linear model without
random effects. For **lme4** models, this model uses the response, the
fixed effects, the weights and the offset of the full model. For
negative binomial models from
[`lme4::glmer.nb()`](https://rdrr.io/pkg/lme4/man/glmer.nb.html), the
reduced models estimate the dispersion parameter (theta) again. Models
with a fixed theta, such as
`glmer(..., family = MASS::negative.binomial(theta = 2))`, keep theta
fixed in all reduced models. Mixed models fitted by REML are refitted by
maximum likelihood.

For instance, the full model from the examples below is
`diameter ~ 1 + (1 | plate) + (1 | sample)`. In the output,

- the `(1 | plate)` row compares the full model with
  `diameter ~ 1 + (1 | sample)`. The likelihood-ratio statistic is
  105.00 with 1 degree of freedom.

- The `(1 | sample)` row compares the full model with
  `diameter ~ 1 + (1 | plate)`. The likelihood-ratio statistic is 279.44
  with 1 degree of freedom.

Both boundary-adjusted p-values are below .001. Each result supports
retaining the tested term, conditional on the other term and the model
assumptions. A large p-value by itself would leave the case for dropping
a term inconclusive.

Nested terms, such as `(1 | a/b)`, are split into `(1 | b:a)` and
`(1 | a)`, and each part is tested separately. Double-bar terms of
**lme4** models are split as well: `(x || g)` gives `(1 | g)` and
`(0 + x | g)`. Terms with a covariance structure, such as `diag(x | g)`,
keep this structure in the reduced models and are tested as a whole.
**glmmTMB** fits `(x || g)` as `diag(x | g)`, so this term is tested as
a whole. Smooth terms of **glmmTMB** models, such as `s(x)`, are not
tested and stay in all reduced models.

The reduced models must use the same observations as the full model.
`test_random()` stops with an error if missing values in a grouping
variable change the number of observations.

Under the null hypothesis, a variance is zero and lies on the boundary
of the parameter space. The likelihood ratio statistic then follows a
mixture of chi-squared distributions, and the standard chi-squared test
is conservative (*Self and Liang 1987*; *Stram and Lee 1994*). If a term
has a single variance parameter (`df = 1`), `p_boundary` is half of `p`,
which is the p-value of the 50:50 mixture of chi-squared distributions
with 0 and 1 degrees of freedom. For terms with several parameters
(random slopes with correlations), the mixture weights depend on the
model, and `p_boundary` is equal to `p`, which is an upper bound.

Tests for the variance of random effects have low power for few grouping
levels. Models that are not fitted by maximum likelihood or that do not
converge can give unreliable results. See
[`check_singularity()`](https://easystats.github.io/performance/reference/check_singularity.md)
to check for boundary fits of the full model.

## References

- Self, S. G., & Liang, K. Y. (1987). Asymptotic properties of maximum
  likelihood estimators and likelihood ratio tests under nonstandard
  conditions. Journal of the American Statistical Association, 82(398),
  605-610.
  [doi:10.1080/01621459.1987.10478472](https://doi.org/10.1080/01621459.1987.10478472)

- Stram, D. O., & Lee, J. W. (1994). Variance components testing in the
  longitudinal mixed effects model. Biometrics, 50(4), 1171-1177.
  [doi:10.2307/2533455](https://doi.org/10.2307/2533455)

## Examples

``` r
data(sleepstudy, package = "lme4")
m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
test_random(m)
#> # Tests of random effects
#> 
#> Term          | Chi2(1) |      p | p_boundary
#> ---------------------------------------------
#> (1 | Subject) | 106.214 | < .001 |  3.309e-25
#> 
#> Likelihood ratio tests against the model without the term.
#> `p_boundary` accounts for the null variance being on the boundary.

data(Penicillin, package = "lme4")
m <- lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), data = Penicillin)
test_random(m)
#> # Tests of random effects
#> 
#> Term         | Chi2(1) |      p | p_boundary
#> --------------------------------------------
#> (1 | plate)  | 105.002 | < .001 |  6.101e-25
#> (1 | sample) | 279.441 | < .001 |  4.970e-63
#> 
#> Likelihood ratio tests against the model without the term.
#> `p_boundary` accounts for the null variance being on the boundary.
```
