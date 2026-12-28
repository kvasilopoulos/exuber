# Panel Sieve Bootstrap Critical Values

`radf_sb_cv` computes critical values for the panel recursive unit root
test with the sieve bootstrap procedure of Pavlidis et al. (2016).
`radf_sb_distr` computes the distribution.

## Usage

``` r
radf_sb_cv(
  data,
  minw = NULL,
  lag = 0L,
  nboot = 500L,
  type = c("fixed", "aic", "bic"),
  max_lag = 8L,
  seed = NULL,
  extra_lag = 1L,
  center = TRUE,
  drift = TRUE
)

radf_sb_distr(
  data,
  minw = NULL,
  lag = 0L,
  nboot = 500L,
  type = c("fixed", "aic", "bic"),
  max_lag = 8L,
  seed = NULL,
  extra_lag = 1L,
  center = TRUE,
  drift = TRUE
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

- lag:

  A non-negative integer. The lag length of the Augmented Dickey-Fuller
  regression (default = 0L).

- nboot:

  A positive integer. Number of bootstraps (default = 500L).

- type:

  Lag-order selection. `"fixed"` (default) uses `lag` as given, as in
  the single-`lag` behavior of
  [`radf`](https://kvasilopoulos.github.io/exuber/reference/radf.md).
  `"aic"` and `"bic"` select the lag automatically for each series with
  `lag_select()` (internal), and the function takes the maximum across
  the panel because the rest of it assumes one common lag order. This is
  the fix of Pedersen & Schütte (2020) for the size distortion that a
  fixed lag causes under autocorrelated innovations.

- max_lag:

  Maximum lag order to search over when `type` is `"aic"` or `"bic"`. It
  is ignored when `type = "fixed"`.

- seed:

  An object specifying if and how the random number generator (rng)
  should be initialized. It is either NULL or an integer, which is
  passed to `set.seed` before the simulation. If you set it, the value
  is saved as the "seed" attribute of the returned value. The default,
  NULL, leaves the state of the rng unchanged and returns .Random.seed
  as the "seed" attribute. Results are reproducible across the parallel
  and the non-parallel option when you use the same seed.

- extra_lag:

  Number of lagged differences that the bootstrap series have in
  addition to `lag` (default = 1). Pavlidis et al. (2016) use 0.

- center:

  logical. Whether to subtract the mean of each resample of residuals
  (default `TRUE`). Pavlidis et al. (2016) do not. See the section on
  differences from the paper.

- drift:

  logical. Whether the bootstrap series keep the drift of the data, that
  is the intercept estimated from the differences (default `TRUE`), as
  in Pavlidis et al. (2016). Pedersen & Schütte (2020) leave it out, and
  the test then rejects too often when the data drift: with a drift of
  0.2 per period, their version rejects for 38% of panels of 5 random
  walks at the 5% level.

## Value

For `radf_sb_cv`, a list with the critical values for the panel BSADF
and panel GSADF test statistics. For `radf_sb_distr`, a numeric vector
with the distribution of the panel GSADF statistic.

## Differences from the paper

The default departs from Appendix B of Pavlidis et al. (2016) in two
places. A note says so the first time you call the function in an R
session. Use `extra_lag = 0, center = FALSE` for the bootstrap of the
paper.

- Each resample of residuals is centered. Without centering, every
  bootstrap path gets a random drift on top of the estimated one, the
  critical values are too high and the test misses bubbles. For a panel
  of 5 random walks the test at the 5% level rejects 1.3% of the time
  without centering and 4.3% with it.

- The bootstrap series have `lag + 1` lagged differences where the paper
  has `lag`. The extra lag protects against a `lag` that is too short.
  When the differences follow an AR(1) with coefficient 0.3 and
  `lag = 0`, the paper's version rejects 20% of the time at the 5% level
  and the default 3.2%.

These rates are for 100 observations and 400 simulated data sets. The
power against a bubble is the same or slightly higher with the default:
82.5% against 81.5% with `lag = 0`, and 50.0% against 45.2% with
`lag = 1` and autocorrelated differences.

## Settings of the authors

Pavlidis et al. (2016) use a minimum window of 36 observations and
report results for 4 lags. Their number of bootstrap draws is not
stated. The call is
`radf_sb_cv(data, minw = 36, lag = 4, extra_lag = 0, center = FALSE)`,
used with `radf(data, minw = 36, lag = 4)`. Pedersen & Schütte (2020)
study single series. They use the default minimum window of exuber,
choose the lag by BIC with a maximum of `floor(8 * (n / 100)^0.25)`, and
draw 899 bootstrap samples. The closest call is
`radf_sb_cv(y, type = "bic", max_lag = floor(8 * (n / 100)^0.25), nboot = 899, extra_lag = 0, center = FALSE, drift = FALSE)`.
Their residuals come from a regression that includes the lagged level,
which is not available.

## References

Pavlidis, E., Yusupova, A., Paya, I., Peel, D., Martínez-García, E.,
Mack, A., & Grossman, V. (2016). Episodes of exuberance in housing
markets: In search of the smoking gun. The Journal of Real Estate
Finance and Economics, 53(4), 419-449.
[doi:10.1007/s11146-015-9531-2](https://doi.org/10.1007/s11146-015-9531-2)

Pedersen, T. Q., & Schütte, E. C. M. (2020). Testing for explosive
bubbles in the presence of autocorrelated innovations. Journal of
Empirical Finance, 58, 207-225.

## See also

[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
for Monte Carlo critical values and
[`radf_wb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md)
for wild Bootstrap critical values

Other critical values:
[`radf_common_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md),
[`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md),
[`radf_recovery_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery_cv.md),
[`radf_sbz_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_cv.md),
[`radf_sign_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_cv.md),
[`radf_sign_dm_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md),
[`radf_tt_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md),
[`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md),
[`radf_wb_ps_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md)

## Examples

``` r
# \donttest{

rsim_data <- radf(sim_data, lag = 1)

# Critical values should have the same lag length as \code{radf()}
sb <- radf_sb_cv(sim_data, lag = 1)

tidy(sb)
#> # A tibble: 3 × 3
#>   id    sig   gsadf_panel
#>   <fct> <fct>       <dbl>
#> 1 panel 90          0.346
#> 2 panel 95          0.454
#> 3 panel 99          0.673

summary(rsim_data, cv = sb)
#> 
#> ── Summary (minw = 19, lag = 1) ─────────────── Sieve Bootstrap (nboot = 500) ──
#> 
#> panel :
#> # A tibble: 1 × 5
#>   stat        tstat  `90`  `95`  `99`
#>   <fct>       <dbl> <dbl> <dbl> <dbl>
#> 1 gsadf_panel  1.89 0.346 0.454 0.673
#> 

autoplot(rsim_data, cv = sb)


# Simulate distribution
sdist <- radf_sb_distr(sim_data, lag = 1, nboot = 1000)

autoplot(sdist)


# Automatic BIC lag selection instead of a fixed lag
sb_bic <- radf_sb_cv(sim_data, type = "bic")
# }
```
