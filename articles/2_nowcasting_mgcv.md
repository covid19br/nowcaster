# Nowcasting with mgcv

## TL;DR

This is a longer article explaining the workings and the choices behind
the GAM nowcasting model and its advantages and limitations.

## Why `nowcasting_mgcv()`

[`nowcasting_mgcv()`](https://covid19br.github.io/nowcaster/reference/nowcasting_mgcv.md)
fits the same nowcasting model as
[`nowcasting_inla()`](https://covid19br.github.io/nowcaster/reference/nowcasting_inla.md),
a negative binomial model for the delay triangle with smooth effects for
time and delay, but as a generalised additive model (GAM) with
[`mgcv`](https://CRAN.R-project.org/package=mgcv) instead of `INLA`.
`mgcv` is on CRAN and is installed together with `nowcaster`, so this
function works out of the box, which makes it a good choice when `INLA`
cannot be installed or when a fast estimate is needed.

## The model

Let Y\_{t,d} be the number of cases with onset in week t that were
reported with a delay of d weeks. The model is

Y\_{t,d} \sim \text{NegBinom}(\lambda\_{t,d}, \phi), \qquad
\log(\lambda\_{t,d}) = \alpha + f_1(t) + f_2(d),

where f_1 and f_2 are penalised thin plate regression splines and \phi
is the dispersion parameter, all estimated by
[`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html). The cells of the
delay triangle that are not observed yet (t + d beyond the present week)
are then predicted. The uncertainty is propagated by sampling 1,000 sets
of coefficients from their approximate posterior distribution and, for
each set, sampling the unobserved counts from the negative binomial
distribution. Summing the observed and sampled counts over the delays
gives 1,000 trajectories of the epidemic curve, which are summarised by
their median and 50% and 95% intervals.

## Non-structured nowcasting

We use the SARI data from Belo Horizonte shipped with the package. The
function needs the data set and the names of the onset and report date
columns.

``` r

library(nowcaster)
library(dplyr)
library(ggplot2)

data(sragBH)
```

``` r

now_mgcv <- nowcasting_mgcv(dataset = sragBH,
                            date_onset = DT_SIN_PRI,
                            date_report = DT_DIGITA,
                            data.by.week = TRUE)
names(now_mgcv)
```

    #> [1] "total" "data"

``` r

head(now_mgcv$total)
```

    #> # A tibble: 6 × 7
    #>    Time dt_event   Median    LI    LS   LIb   LSb
    #>   <int> <date>      <dbl> <dbl> <dbl> <dbl> <dbl>
    #> 1    17 2021-12-19    625  621   633    623  627 
    #> 2    18 2021-12-26    695  687   707.   692  698 
    #> 3    19 2022-01-02    812  801   829    807  817 
    #> 4    20 2022-01-09    887  870   910.   881  893 
    #> 5    21 2022-01-16    817  800.  845    810  825.
    #> 6    22 2022-01-23    629  608   661    622  639

`total` holds the estimate for each week of onset (`dt_event`): the
`Median`, the 50% interval (`LIb`, `LSb`) and the 95% interval (`LI`,
`LS`). With `data.by.week = TRUE`, `data` holds the delay triangle used
to fit the model, from which we get the curve as observed at the time of
the last record:

``` r

observed <- now_mgcv$data |>
  group_by(dt_event) |>
  summarise(observed = sum(Y, na.rm = TRUE))

ggplot(now_mgcv$total, aes(x = dt_event)) +
  geom_ribbon(aes(ymin = LI, ymax = LS), fill = "grey70", alpha = 0.5) +
  geom_ribbon(aes(ymin = LIb, ymax = LSb), fill = "grey50", alpha = 0.5) +
  geom_line(aes(y = Median, colour = "Nowcasting")) +
  geom_line(data = observed, aes(y = observed, colour = "Observed")) +
  scale_colour_manual(values = c(Nowcasting = "black", Observed = "grey50"),
                      name = "") +
  scale_x_date(date_breaks = "2 weeks", date_labels = "%V/%y") +
  labs(x = "Week of onset of symptoms", y = "Number of cases") +
  theme_bw() +
  theme(legend.position = "bottom", axis.text.x = element_text(angle = 90))
```

![](2_nowcasting_mgcv_files/figure-html/observed-1.png)

## Controlling the estimation window

Three arguments, all in weeks, control which part of the data enters the
model:

- `Dmax`: the maximum delay considered (default 15). Cases reported
  later than `Dmax` weeks after onset are discarded.
- `wdw`: the length of the window, counted back from the last onset
  week, used to fit the model (default 30).
- `trim.data`: the number of most recent weeks to drop before fitting
  (default 0).

A shorter window makes the fit faster and more local:

``` r

now_short <- nowcasting_mgcv(dataset = sragBH,
                             date_onset = DT_SIN_PRI,
                             date_report = DT_DIGITA,
                             Dmax = 10,
                             wdw = 20)
tail(now_short$total)
```

    #> # A tibble: 6 × 7
    #>    Time dt_event   Median    LI    LS   LIb   LSb
    #>   <int> <date>      <dbl> <dbl> <dbl> <dbl> <dbl>
    #> 1    16 2022-02-20    355  322   398.  342    370
    #> 2    17 2022-02-27    344  302   402.  329    361
    #> 3    18 2022-03-06    368  312.  433   348.   389
    #> 4    19 2022-03-13    343  278.  429.  319.   371
    #> 5    20 2022-03-20    320  226   435.  284    360
    #> 6    21 2022-03-27    267  146   471.  217.   325

Keep `Dmax` at 9 weeks or more: the smooth for the delay uses 10 basis
functions and needs at least as many distinct delays.

## Structured nowcasting, by age

Delays differ between age groups, so the model can be fitted with one
smooth for time and one for delay per age class. Pass the age column to
`age_col` and choose the age classes with `bins_age` (`"SI-PNI"`,
`"10 years"`, `"5 years"` or a vector of break points).

`method.group.gam` selects how the smooths are shared between age
classes:

- `"fs"` (default): a factor smooth, `s(Time, age_class, bs = "fs")`,
  where the curves of the age classes share one smoothing parameter;
- `"by"`: one independent smooth per age class,
  `s(Time, by = age_class)`, plus an intercept per age class.

``` r

now_age <- nowcasting_mgcv(dataset = sragBH,
                           date_onset = DT_SIN_PRI,
                           date_report = DT_DIGITA,
                           age_col = Idade,
                           bins_age = "10 years",
                           method.group.gam = "fs")
names(now_age)
```

    #> [1] "total" "age"

``` r

head(now_age$age)
```

    #> # A tibble: 6 × 9
    #>    Time dt_event   fx_etaria fx_etaria.num Median    LI    LS   LIb   LSb
    #>   <int> <date>     <fct>             <dbl>  <dbl> <dbl> <dbl> <dbl> <dbl>
    #> 1    17 2021-12-19 0-9                   1    123   122   126   122   124
    #> 2    17 2021-12-19 10-19                 2     15    15    17    15    15
    #> 3    17 2021-12-19 20-29                 3     20    20    22    20    20
    #> 4    17 2021-12-19 30-39                 4     30    30    31    30    30
    #> 5    17 2021-12-19 40-49                 5     29    29    31    29    30
    #> 6    17 2021-12-19 50-59                 6     68    68    70    68    68

The element `age` has the estimate for each age class, while `total`
sums the trajectories over the age classes. The column `fx_etaria` holds
the age class (here “0-9” to “90+”) and `fx_etaria.num` its number, in
increasing order of age:

``` r

now_age$age |>
  ggplot(aes(x = dt_event, y = Median)) +
  geom_ribbon(aes(ymin = LI, ymax = LS), fill = "grey70", alpha = 0.6) +
  geom_line() +
  facet_wrap(~fx_etaria, scales = "free_y") +
  labs(x = "Week of onset of symptoms", y = "Number of cases") +
  theme_bw()
```

![](2_nowcasting_mgcv_files/figure-html/age-plot-1.png)

## Faster fits with `bam()`

The structured model has many more smooth terms, and
[`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) can take close to
a minute on these data. The argument `fit` chooses how the model is
fitted:

- `"gam"` (default):
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), as above.
- `"bam"`: [`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html),
  designed for large data sets. It was about 7 times faster here, with
  nowcasts within about 1% of `"gam"`.
- `"bam_discrete"`: `mgcv::bam(discrete = TRUE)`, which also discretises
  the covariates. It was over 40 times faster, but with the factor
  smooth (`method.group.gam = "fs"`) the estimates for the most recent
  weeks were up to about 8% lower than with `"gam"`, still inside its
  95% intervals.

``` r

now_age_bam <- nowcasting_mgcv(dataset = sragBH,
                               date_onset = DT_SIN_PRI,
                               date_report = DT_DIGITA,
                               age_col = Idade,
                               bins_age = "10 years",
                               fit = "bam")

now_age_bam_discrete <- nowcasting_mgcv(dataset = sragBH,
                                        date_onset = DT_SIN_PRI,
                                        date_report = DT_DIGITA,
                                        age_col = Idade,
                                        bins_age = "10 years",
                                        fit = "bam_discrete")

tibble(dt_event = now_age$total$dt_event,
       gam = now_age$total$Median,
       bam = now_age_bam$total$Median,
       bam_discrete = now_age_bam_discrete$total$Median) |>
  tail(4)
```

    #> # A tibble: 4 × 4
    #>   dt_event     gam   bam bam_discrete
    #>   <date>     <dbl> <dbl>        <dbl>
    #> 1 2022-03-06   343   343          341
    #> 2 2022-03-13   313   313          307
    #> 3 2022-03-20   302   303          289
    #> 4 2022-03-27   264   265          241

The three fits agree on the earlier weeks and differ most in the last
ones, where the nowcast relies most on the model.

## Forecasting

Setting `K` to a positive number adds `K` weeks beyond the last onset
week to the delay triangle, so the model also forecasts cases that have
not started yet. Here we cut the data on 4 July 2020, as if we were
nowcasting at that date, and forecast two weeks ahead:

``` r

srag_2020 <- sragBH |>
  filter(DT_DIGITA <= as.Date("2020-07-04"))

now_forecast <- nowcasting_mgcv(dataset = srag_2020,
                                date_onset = DT_SIN_PRI,
                                date_report = DT_DIGITA,
                                K = 2)
tail(now_forecast$total, 4)
```

    #> # A tibble: 4 × 7
    #>    Time dt_event   Median    LI    LS   LIb   LSb
    #>   <int> <date>      <dbl> <dbl> <dbl> <dbl> <dbl>
    #> 1    25 2020-06-14  1114   802. 1609.  980. 1257.
    #> 2    26 2020-06-21  1100.  520  2270.  852. 1422.
    #> 3    27 2020-06-28  1200.  401. 3559.  814. 1777.
    #> 4    28 2020-07-05  1317   331. 5485.  791. 2152

Because the data set holds every case reported up to 2022, we can
compare the estimate with what was eventually observed:

``` r

eventually_observed <- sragBH |>
  mutate(dt_event = DT_SIN_PRI - as.numeric(format(DT_SIN_PRI, "%w"))) |>
  count(dt_event, name = "observed") |>
  filter(dt_event >= min(now_forecast$total$dt_event),
         dt_event <= max(now_forecast$total$dt_event))

now_forecast$total |>
  mutate(part = ifelse(Time > max(Time) - 2, "Forecasting", "Nowcasting")) |>
  ggplot(aes(x = dt_event)) +
  geom_ribbon(aes(ymin = LI, ymax = LS, fill = part), alpha = 0.3) +
  geom_line(aes(y = Median, colour = part)) +
  geom_line(data = eventually_observed,
            aes(y = observed, colour = "Eventually observed")) +
  scale_colour_manual(values = c(Nowcasting = "black", Forecasting = "orange",
                                 `Eventually observed` = "red"), name = "") +
  scale_fill_manual(values = c(Nowcasting = "grey50", Forecasting = "orange"),
                    guide = "none") +
  scale_x_date(date_breaks = "2 weeks", date_labels = "%V/%y") +
  labs(x = "Week of onset of symptoms", y = "Number of cases") +
  theme_bw() +
  theme(legend.position = "bottom", axis.text.x = element_text(angle = 90))
```

![](2_nowcasting_mgcv_files/figure-html/forecast-plot-1.png)

The last two weeks are the forecast. Their intervals are much wider, as
no case with onset in those weeks had been observed at the time.

## Trajectories and trend

With `trajectories = TRUE` the function also returns the 1,000 sampled
trajectories. They can be summarised in other ways, for instance to
classify the trend of the curve in the last weeks with
[`slope.estimate.quant()`](https://covid19br.github.io/nowcaster/reference/slope.estimate.quant.md)
(which needs the `lme4` package). It fits a line to each trajectory over
the last `window` weeks and returns `1` if the curve is increasing,
`0.5` if probably increasing, `0` if stable or uncertain, `-0.5` if
probably decreasing and `-1` if decreasing:

``` r

now_traj <- nowcasting_mgcv(dataset = srag_2020,
                            date_onset = DT_SIN_PRI,
                            date_report = DT_DIGITA,
                            trajectories = TRUE)
head(now_traj$trajectories)
```

    #> # A tibble: 6 × 4
    #>   sample  Time dt_event       Y
    #>   <chr>  <int> <date>     <dbl>
    #> 1 1         12 2020-03-15   340
    #> 2 1         13 2020-03-22   351
    #> 3 1         14 2020-03-29   297
    #> 4 1         15 2020-04-05   254
    #> 5 1         16 2020-04-12   277
    #> 6 1         17 2020-04-19   295

``` r

slope.estimate.quant(trajectories = now_traj$trajectories, window = 3)
```

    #> [1] 0

## See also

- [Get
  Started](https://covid19br.github.io/nowcaster/articles/nowcaster.html),
  the same analysis with
  [`nowcasting_inla()`](https://covid19br.github.io/nowcaster/reference/nowcasting_inla.md).
- [Nowcasting with
  INLA](https://covid19br.github.io/nowcaster/articles/1_nowcasting_inla.html),
  for the details of the age-structured model.
- [nowcasting_inla() or
  nowcasting_mgcv()](https://covid19br.github.io/nowcaster/articles/5_inla_vs_mgcv.html),
  the same examples run with both functions side by side.
