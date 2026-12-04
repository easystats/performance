# R2 (Omega-squared) from Xu

Calculates the response-variance form of the R2 proposed by Xu for
linear and linear mixed models.

## Usage

``` r
r2_xu(model)
```

## Arguments

- model:

  A linear (mixed) model.

## Value

The R2 value.

## Details

`r2_xu()` returns one minus the ratio of the sample variance of
residuals from the supplied fit to the sample variance of the response.
It computes both sample variances without observation weights.

This corresponds to \\(\Omega_0^2\\) in Xu (2003, equation 6). The
response variance equals the residual variance of an unweighted linear
model with only a fixed intercept fitted to the same response.

## References

Xu, R. (2003). Measuring explained variation in linear mixed effects
models. Statistics in Medicine, 22(22), 3527–3541.
[doi:10.1002/sim.1572](https://doi.org/10.1002/sim.1572)

## Examples

``` r
model <- lm(Sepal.Length ~ Petal.Length + Species, data = iris)
r2_xu(model)
#>   Xu's R2 
#> 0.8367238 
```
