# Fit the non-structured nowcasting GAM

Fits a negative binomial GAM with 'mgcv' on non-structured data and
samples the predictive trajectories for the unreported cases. Data has
to be in the delay-triangle format. Usually called internally by
[`nowcasting_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_mgcv.md).

## Uso

``` r
nowcasting_no_age_mgcv(dataset, fit = c("gam", "bam", "bam_discrete"))
```

## Argumentos

- dataset:

  data pre-formatted into delays by week for each case, delay-triangle
  format

- fit:

  How the negative binomial GAM is fitted:

  - `"gam"` (default):
    [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), the original
    fit.

  - `"bam"`: [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) with
    `method = "fREML"`, a faster fit for large data. On the
    age-structured model it was about 7 times faster than `"gam"` on the
    example data, with nowcasts within about 1%.

  - `"bam_discrete"`:
    [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html) with
    `discrete = TRUE`, which discretises the covariates. It was over 40
    times faster than `"gam"` on the age-structured model. With
    `method.group.gam = "by"` the nowcasts matched `"gam"` closely; with
    `"fs"` the estimates for the most recent weeks were up to about 8%
    lower on the example data.

## Valor

A list with element 'sample', the predictive trajectories from the
negative binomial GAM.
