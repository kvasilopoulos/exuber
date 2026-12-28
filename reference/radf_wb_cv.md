# Wild Bootstrap Critical Values

`radf_wb_cv` generates critical values for the recursive unit root tests
with the wild bootstrap of Harvey et al. (2016), which is asymptotically
robust to non-stationary volatility. `radf_wb_distr` computes the
distribution.

## Usage

``` r
radf_wb_cv(
  data,
  minw = NULL,
  nboot = 500L,
  dist_rad = FALSE,
  dist_skew = FALSE,
  seed = NULL
)

radf_wb_distr(
  data,
  minw = NULL,
  nboot = 500L,
  dist_rad = FALSE,
  dist_skew = FALSE,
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

- dist_rad:

  Logical. If TRUE then the Rademacher distribution will be used.

- dist_skew:

  Logical. If TRUE, use the fixed right-skewed multiplier distribution
  of Hafner (2020), and only that part of the paper, instead of the
  default standard normal or (`dist_rad = TRUE`) Rademacher one. It is
  appropriate when the return distribution of the series is itself
  clearly right-skewed, as for the cryptocurrency returns in the
  application of that paper. At most one of `dist_rad` and `dist_skew`
  may be `TRUE`.

- seed:

  An object specifying if and how the random number generator (rng)
  should be initialized. It is either NULL or an integer, which is
  passed to `set.seed` before the simulation. If you set it, the value
  is saved as the "seed" attribute of the returned value. The default,
  NULL, leaves the state of the rng unchanged and returns .Random.seed
  as the "seed" attribute. Results are reproducible across the parallel
  and the non-parallel option when you use the same seed.

## Value

For `radf_wb_cv`, a list with the critical values for the ADF, BADF,
BSADF and GSADF tests. For `radf_wb_distr`, a list with the ADF, SADF
and GSADF distributions.

## Details

The function applies a wild bootstrap re-sampling scheme to construct
the bootstrap analogue of the test of Phillips et al. (2015). The
bootstrap test is asymptotically robust to non-stationary volatility.

## Settings of the authors

Harvey et al. (2016, Section 6) use a minimum window of 10 percent of
the sample, 499 bootstrap draws, normal multipliers and no lags. They
study the SADF statistic only. The call is
`radf_wb_cv(y, minw = floor(0.1 * n), nboot = 499)`, used with
`radf(y, minw = floor(0.1 * n))`. Their application uses 9999 draws and
up to 6 lags, chosen by BIC, in the observed statistic. The default
minimum window of exuber is
[`psy_minw`](https://kvasilopoulos.github.io/exuber/reference/psy_minw.md),
the rule of Phillips et al. (2015), as for all its tests. The Rademacher
option is not in the paper. Hafner (2020) also uses a window of 10
percent, with 5000 draws. The closest call is
`radf_wb_cv(y, minw = floor(0.1 * n), nboot = 5000, dist_skew = TRUE)`.
That paper resamples the residuals of an autoregression with an
intercept and computes the statistic with the same lags. Here
`dist_skew` changes the multiplier only and applies it to the first
differences, and the rest of the procedure is not available.

## References

Harvey, D. I., Leybourne, S. J., Sollis, R., & Taylor, A. M. R. (2016).
Tests for explosive financial bubbles in the presence of non-stationary
volatility. Journal of Empirical Finance, 38(Part B), 548-574.

Phillips, P. C. B., Shi, S., & Yu, J. (2015). Testing for Multiple
Bubbles: Historical Episodes of Exuberance and Collapse in the S&P 500.
International Economic Review, 56(4), 1043-1078.
[doi:10.1111/iere.12132](https://doi.org/10.1111/iere.12132)

Hafner, C. M. (2020). Testing for bubbles in cryptocurrencies with
time-varying volatility. Journal of Financial Econometrics, 18(2),
233-249.

## See also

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
[`radf_wb_ps_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md)

## Examples

``` r
# \donttest{
# Volatility triples half-way through the sample. This is the case of
# non-stationary volatility that the wild bootstrap is built for, and plain
# radf_mc_cv() over-rejects here
y <- sim_psy1(n = 200, seed = 1, e = sim_vol_break(199))
# Default minimum window
wb <- radf_wb_cv(y)

tidy(wb)
#> # A tibble: 3 × 5
#>   id      sig       adf  sadf gsadf
#>   <fct>   <fct>   <dbl> <dbl> <dbl>
#> 1 series1 90    -0.279   3.92  4.30
#> 2 series1 95     0.0527  4.69  5.40
#> 3 series1 99     0.732   6.90  8.01

# Change the minimum window and the number of bootstraps
wb2 <- radf_wb_cv(y, nboot = 600, minw = 20)

tidy(wb2)
#> # A tibble: 3 × 5
#>   id      sig       adf  sadf gsadf
#>   <fct>   <fct>   <dbl> <dbl> <dbl>
#> 1 series1 90    -0.234   4.24  4.67
#> 2 series1 95     0.0160  5.12  5.63
#> 3 series1 99     0.927   7.27  7.53

# Simulate distribution
wdist <- radf_wb_distr(y)

autoplot(wdist)


# Apply the critical values to actual data
rsim_data <- radf(y, minw = 20)
autoplot(rsim_data, cv = wb2)

# }
```
