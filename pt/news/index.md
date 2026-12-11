# Changelog

## nowcaster 1.1.0

### Bug fixes

- `trim.data` now works in
  [`nowcasting_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_mgcv.md)
  and
  [`nowcasting_inla()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_inla.md):
  any value above 0 used to stop with “Can’t extract columns past the
  end”. It was also silently reset to 0 when `silent = TRUE`.
- [`nowcasting_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_mgcv.md)
  now works with `Dmax` below 9 (it used to fail inside `mgcv`): the
  smooths use 10 basis functions as before, or fewer when the data have
  fewer distinct weeks or delays. Too short windows give an informative
  error.
- Age classes now have readable labels, e.g. “0-9”, …, “90+” for
  `bins_age = "10 years"`, instead of 1, 2, … (`fx_etaria`). The class
  number is still in `fx_etaria.num`. Estimates are unchanged.
- [`nowcasting_inla()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_inla.md)
  with `age_col`, `zero_inflated = TRUE` and `trajectories = TRUE`
  silently fitted the model without zero inflation. The zero-inflated
  model is now used whenever `zero_inflated = TRUE`.
- `stringr` is no longer needed: numeric `bins_age` used to require it
  although it was only a suggested package.
- The warning “Using default, trimming out 0 days of data” is gone. A
  message now reports trimming only when data is trimmed, in weeks. Age
  classes are reported in one message instead of a warning.

### Improvements

- Quieter output.
  [`nowcasting_inla()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_inla.md)
  no longer prints a warning or message for every argument left at its
  default (six warnings on a default call), and neither function prints
  “Joining with `by = ...`”.
  [`slope.estimate.quant()`](https://covid19br.github.io/nowcaster/pt/reference/slope.estimate.quant.md)
  no longer warns when `end.week` is left at its default. The remaining
  messages report choices made for the user: the age classes used, and
  how many weeks were trimmed. Set `silent = TRUE` to turn them off;
  `silent` is no longer deprecated.
- [`nowcasting_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_mgcv.md)
  checks its inputs again (missing data set or columns, `K < 0`, unknown
  `method.group.gam`), with the same messages as
  [`nowcasting_inla()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_inla.md).
- [`slope.estimate.quant()`](https://covid19br.github.io/nowcaster/pt/reference/slope.estimate.quant.md)
  gives an informative error when ‘lme4’ is missing.
- [`nowcasting_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_mgcv.md)
  gains an argument `fit` to choose how the GAM is fitted: `"gam"`
  (default, [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) as
  before), `"bam"`
  ([`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html), about 7 times
  faster on the age-structured example with nowcasts within about 1%) or
  `"bam_discrete"` (`mgcv::bam(discrete = TRUE)`, over 40 times faster;
  with `method.group.gam = "fs"` the most recent weeks can differ more).
  The same argument is available in
  [`nowcasting_no_age_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_no_age_mgcv.md)
  and
  [`nowcasting_age_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_age_mgcv.md).
- [`nowcasting_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_mgcv.md)
  and
  [`nowcasting_inla()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_inla.md)
  are much faster at building the predictive trajectories: the 1,000
  sampled delay triangles are now aggregated at once, as a matrix,
  instead of one at a time. On the `sragBH` example,
  [`nowcasting_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_mgcv.md)
  went from about 13 seconds to under 1 second. Results are identical
  for the same random seed. For the age-structured model the run time is
  now dominated by the model fit itself.
- Model-fitting functions are now named after the workhorse function
  that uses them:
  [`nowcasting_no_age()`](https://covid19br.github.io/nowcaster/pt/reference/nowcaster-deprecated.md)
  is now
  [`nowcasting_no_age_inla()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_no_age_inla.md)
  and
  [`nowcasting_age()`](https://covid19br.github.io/nowcaster/pt/reference/nowcaster-deprecated.md)
  is now
  [`nowcasting_age_inla()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_age_inla.md),
  matching
  [`nowcasting_no_age_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_no_age_mgcv.md)
  and
  [`nowcasting_age_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_age_mgcv.md).
  The old names still work but are deprecated. Functions shared by both
  workhorse functions
  ([`nowcasting.summary()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting.summary.md),
  [`slope.estimate.quant()`](https://covid19br.github.io/nowcaster/pt/reference/slope.estimate.quant.md))
  keep names without suffix.
- The ‘INLA’ functions now stop with an informative message when ‘INLA’
  is not installed.
- New article comparing
  [`nowcasting_inla()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_inla.md)
  and
  [`nowcasting_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_mgcv.md)
  on the same examples, and a Portuguese version of the website.

## nowcaster 1.0.1

Lançamento CRAN: 2026-11-13

First release on CRAN.

### Nowcasting

- [`nowcasting_mgcv()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_mgcv.md)
  fits the nowcasting model as a negative binomial GAM with ‘mgcv’, for
  non-structured data and for data structured by age (`age_col`,
  `bins_age`, `method.group.gam`).
- [`nowcasting_inla()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting_inla.md)
  fits the Bayesian version of the model with ‘INLA’ (suggested,
  installed from the INLA repository), with options for zero-inflated
  data (`zero_inflated`), the latent time model (`timeREmodel`) and
  model-fit output (`INLAoutput`, `WAIC`, `DIC`).
- Both functions can forecast `K` weeks ahead and return the predictive
  trajectories (`trajectories = TRUE`).

### Other functions and data

- [`nowcasting.summary()`](https://covid19br.github.io/nowcaster/pt/reference/nowcasting.summary.md)
  summarises predictive trajectories into medians and 50% / 95%
  intervals.
- [`slope.estimate.quant()`](https://covid19br.github.io/nowcaster/pt/reference/slope.estimate.quant.md)
  estimates the slope of the nowcasted curve.
- `sragBH`: anonymised SARI records from Belo Horizonte, Brazil.
