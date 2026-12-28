# Wild Bootstrap Critical Values (Phillips & Shi 2020)

`radf_wb_ps_cv` generates critical values for the recursive unit root
tests with the wild bootstrap of Phillips & Shi (2020). The scheme fits
a null AR model to the whole sample and builds each bootstrap series
from its residuals, each drawn at a random date and multiplied by a
standard normal draw. `radf_wb_ps_distr` computes the distribution.
Unlike the multiplier bootstrap of Harvey et al. (2016) in
[`radf_wb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md),
this version supports a training-window boundary (`tb`), which is what
[`monitor`](https://kvasilopoulos.github.io/exuber/reference/monitor.md)
uses it for.

## Usage

``` r
radf_wb_ps_cv(
  data,
  minw = NULL,
  nboot = 500L,
  adflag = 0,
  type = c("fixed", "aic", "bic"),
  tb = NULL,
  seed = NULL
)

radf_wb_ps_distr(
  data,
  minw = NULL,
  nboot = 500L,
  adflag = 0,
  type = c("fixed", "aic", "bic"),
  tb = NULL,
  seed = NULL
)
```

## Arguments

- data:

  A univariate or multivariate numeric time series object, a numeric
  vector or matrix, or a data.frame. A column may have leading or
  trailing `NA` values, which describes an unbalanced panel in which
  series enter or exit the sample at different times. Those periods are
  filled with `NA` in `badf` and `bsadf` and excluded from the `adf`,
  `sadf` and `gsadf` of that series. Interior `NA` values (a gap in the
  middle of a series) are not supported. When any series is padded in
  this way, the panel statistics (`bsadf_panel` and `gsadf_panel`) are
  not available, and the function returns `NA` for them with a warning.

- minw:

  A positive integer. The minimum window size (default = \\(0.01 +
  1.8/\sqrt{T})T\\, where T denotes the sample size).

- nboot:

  A positive integer. Number of bootstraps (default = 500L).

- adflag:

  A non-negative integer. The lag of the null AR model that generates
  the bootstrap series when type is "fixed", or its maximum when type is
  "aic" or "bic". The bootstrap statistics are always computed with
  `adflag` lags, so the critical values go with
  `radf(data, lag = adflag)`.

- type:

  Character. "fixed" for fixed lag, "aic" or "bic" for automatic lag
  selection according to the criterion.

- tb:

  A positive integer. The simulated sample size. The residuals are still
  drawn from the fit to the whole sample.

- seed:

  An object specifying if and how the random number generator (rng)
  should be initialized. It is either NULL or an integer, which is
  passed to `set.seed` before the simulation. If you set it, the value
  is saved as the "seed" attribute of the returned value. The default,
  NULL, leaves the state of the rng unchanged and returns .Random.seed
  as the "seed" attribute. Results are reproducible across the parallel
  and the non-parallel option when you use the same seed.

## Value

For `radf_wb_ps_cv`, a list with the critical values for the ADF, BADF,
BSADF and GSADF tests. For `radf_wb_ps_distr`, a list with the ADF, SADF
and GSADF distributions.

## Details

Because the residuals are drawn at random dates, the bootstrap shocks
have the same variance in every period, and the critical values do not
adapt to volatility that shifts during the sample. When volatility
rises, the tests reject too often. In a sample of 200 observations of a
random walk whose volatility triples half-way through, the SADF test at
the 5% level rejected 35% of the time with these critical values and 8%
with those of
[`radf_wb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md).
Use
[`radf_wb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md)
when volatility may shift.

## Settings of the authors

Phillips & Shi (2020, Section 5) use the default minimum window of
exuber, 999 bootstrap draws and series that cover the minimum window
plus a monitoring period of 24 months. They choose the lag by BIC with a
maximum of 6, separately in every subsample. That selection is not
available here. The closest call is
`radf_wb_ps_cv(y, nboot = 999, adflag = 6, type = "bic", tb = minw + 24 - 1)`,
where `minw = psy_minw(y)`. The criterion then chooses the order of the
null model only, and the bootstrap statistics have 6 lags. As in the
paper (eq. 19), the null model is fitted with an intercept and the
bootstrap series are built without it.

## References

Phillips, P. C., & Shi, S. (2020). Real time monitoring of asset
markets: Bubbles and crises. In Handbook of Statistics (Vol. 42, pp.
61-80). Elsevier.

Phillips, P. C. B., Shi, S., & Yu, J. (2015). Testing for Multiple
Bubbles: Historical Episodes of Exuberance and Collapse in the S&P 500.
International Economic Review, 56(4), 1043-1078.
[doi:10.1111/iere.12132](https://doi.org/10.1111/iere.12132)

## See also

[`radf_wb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md)
for the Harvey et al. (2016) wild bootstrap,
[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
for Monte Carlo critical values and
[`radf_sb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
for sieve bootstrap critical values.

Other critical values:
[`radf_common_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md),
[`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md),
[`radf_recovery_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery_cv.md),
[`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md),
[`radf_sbz_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_cv.md),
[`radf_sign_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_cv.md),
[`radf_sign_dm_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md),
[`radf_tt_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md),
[`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md)

## Examples

``` r
# \donttest{
# Default minimum window
wb <- radf_wb_ps_cv(sim_data)

tidy(wb)
#> # A tibble: 15 × 5
#>    id    sig        adf  sadf gsadf
#>    <fct> <fct>    <dbl> <dbl> <dbl>
#>  1 psy1  90    -0.596    1.31  2.12
#>  2 psy2  90    -0.455    1.45  2.48
#>  3 evans 90    -0.394    1.52  2.77
#>  4 div   90    -0.305    1.06  2.18
#>  5 blan  90    -0.395    1.38  2.39
#>  6 psy1  95    -0.266    1.79  2.54
#>  7 psy2  95    -0.134    1.81  2.82
#>  8 evans 95     0.0240   1.99  3.22
#>  9 div   95    -0.00257  1.36  2.71
#> 10 blan  95    -0.0385   2.03  2.88
#> 11 psy1  99     0.416    2.58  3.59
#> 12 psy2  99     0.526    3.06  4.08
#> 13 evans 99     0.875    2.87  5.63
#> 14 div   99     0.559    2.69  3.82
#> 15 blan  99     0.567    3.06  4.14

# Change the minimum window and the number of bootstraps
wb2 <- radf_wb_ps_cv(sim_data, nboot = 600, minw = 20)

tidy(wb2)
#> # A tibble: 15 × 5
#>    id    sig       adf  sadf gsadf
#>    <fct> <fct>   <dbl> <dbl> <dbl>
#>  1 psy1  90    -0.263   1.19  2.11
#>  2 psy2  90    -0.453   1.43  2.25
#>  3 evans 90    -0.335   1.33  2.68
#>  4 div   90    -0.453   1.01  1.88
#>  5 blan  90    -0.324   1.47  2.33
#>  6 psy1  95     0.153   1.48  2.43
#>  7 psy2  95    -0.131   1.93  2.83
#>  8 evans 95    -0.0833  1.76  3.33
#>  9 div   95    -0.163   1.45  2.26
#> 10 blan  95     0.0301  2.00  2.93
#> 11 psy1  99     0.610   2.19  3.85
#> 12 psy2  99     0.507   3.23  4.17
#> 13 evans 99     0.423   2.95  4.75
#> 14 div   99     0.492   2.23  3.54
#> 15 blan  99     0.862   2.77  3.91

# Simulate distribution
wdist <- radf_wb_ps_distr(sim_data)

autoplot(wdist)


# Apply the critical values to actual data
rsim_data <- radf(sim_data, minw = 20)
autoplot(rsim_data, cv = wb2)

# }
```
