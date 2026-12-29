# Kernel-Purged Heteroskedasticity-Robust PSY Test

`radf_kp` implements the heteroskedasticity-robust PSY test of Harvey,
Leybourne, Taylor & Zu (2024), which needs no bootstrap. It "purges"
unconditional heteroskedasticity by dividing each first difference of
the series by a kernel spot-volatility estimate (eq. 4-5) and cumulating
the result. It then runs the recursive Dickey-Fuller test on the purged
series, with an intercept (\\PSY\_\sigma\\ in the paper, the default) or
without one (\\PSY^\*\_\sigma\\).

## Usage

``` r
radf_kp(
  data,
  minw = NULL,
  kernel = c("gaussian", "uniform"),
  h = NULL,
  intercept = TRUE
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

- kernel:

  Kernel for the spot-volatility estimator, `"gaussian"` (default, as in
  the paper) or `"uniform"`.

- h:

  Bandwidth for the spot-volatility estimator. The default is
  `0.1 * T^(-0.25)`, the setting of the paper (Table I, Section 6).

- intercept:

  Logical. If `TRUE` (default), each window regression has an intercept
  and the statistic is \\PSY\_\sigma\\. If `FALSE`, it has none and the
  statistic is \\PSY^\*\_\sigma\\.

## Value

A `radf_obj` with the same structure as the output of
[`radf`](https://kvasilopoulos.github.io/exuber/reference/radf.md), so
[`summary()`](https://rdrr.io/r/base/summary.html),
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) and the other
methods apply directly. With an intercept it is the output of
[`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md) on
the purged series, which has one observation fewer than the data.
Without an intercept the purged series starts at zero and has the length
and index of the data.

## Details

The paper proves (Theorem 2 and Remark 3.2) that the null limiting
distribution of each purged statistic is the one the same statistic has
for a random walk with constant volatility. With an intercept that is
the standard GSADF null, so
[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
applies directly to the result. Without an intercept it is the null of
the no-intercept regression, and
[`radf_kp_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_cv.md)
simulates it.

The purge makes a constant in the data irrelevant, so the intercept is
not needed for the test to be valid. Neither version dominates the other
in power, which depends on the bubble and on the volatility path. The
authors therefore recommend the union of the two, which
[`radf_kp_union`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_union.md)
computes.

## Note

The function returns a `radf_obj`, so the full
[`summary()`](https://rdrr.io/r/base/summary.html),
[`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
`tidy` and `autoplot` pipeline works exactly as it does for plain
[`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
(see
[`vignette("naming-and-analysis", package = "exuber")`](https://kvasilopoulos.github.io/exuber/articles/naming-and-analysis.md)).

## Settings of the authors

Harvey, Leybourne, Taylor & Zu (2024) use a minimum window of 10 percent
of the sample, a Gaussian kernel with `h = 0.1 * T^(-0.25)` and no lags.
The call is `radf_kp(y, minw = floor(0.1 * n))`. The default minimum
window of exuber is
[`psy_minw`](https://kvasilopoulos.github.io/exuber/reference/psy_minw.md),
as for all its tests. The authors compare the statistic with
finite-sample critical values simulated for the purged statistic. For
`gsadf` at the 0.05 level they are 1.828 for 100 observations, 1.789 for
200 and 1.935 for 400 with an intercept, and 4.158, 3.595 and 3.446
without one (Table I). The values of
[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
and
[`radf_kp_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_cv.md)
come from random walks that are not purged. They are the same in the
limit and higher in samples of this size, so the test is conservative
with them. For 300 observations and the default window we simulated
1.897 for the purged statistic with an intercept and 2.169 for the
ordinary one. Without an intercept, at 200 observations and a window of
20, we simulated 3.537 for the purged statistic and 3.748 for the one on
random walks.
[`radf_kp_union`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_union.md)
simulates purged random walks and reproduces the values of Table I.

## Status

**\[experimental\]**

## References

Harvey, D. I., Leybourne, S. J., Taylor, A. M. R., & Zu, Y. (2024). A
new heteroskedasticity-robust test for explosive bubbles. Journal of
Time Series Analysis.
[doi:10.1111/jtsa.12784](https://doi.org/10.1111/jtsa.12784)

## See also

[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
and
[`radf_kp_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_cv.md)
for the critical values of this test,
[`radf_kp_union`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_union.md)
for the union of the two versions,
[`radf_wb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md)
for a bootstrap-based alternative, and
[`radf_tt`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md)
for another alternative that needs no bootstrap.

Other volatility-robust tests:
[`cusum_test()`](https://kvasilopoulos.github.io/exuber/reference/cusum_test.md),
[`radf_kp_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_cv.md),
[`radf_kp_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_union.md),
[`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md),
[`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md),
[`radf_sign()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md),
[`radf_sign_dm()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm.md),
[`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md),
[`ssu_test()`](https://kvasilopoulos.github.io/exuber/reference/ssu_test.md)

## Examples

``` r
# \donttest{
# Volatility triples half-way through the sample. This is the case of
# non-stationary volatility that this test is built for, and plain radf()
# over-rejects here
y <- sim_psy1(n = 200, seed = 1, e = sim_vol_break(199))
res <- radf_kp(y, minw = 20)
print(res)
#> 
#> ── radf (minw = 20, lag = 0) ───────────────────────────────────────────────────
#> 
#>        id     adf   sadf  gsadf
#>   series1  -1.715  1.503  2.633
#> 
#>   gsadf_panel
#>         2.633
#> 

# radf_mc_cv() applies unmodified (see Details)
cv <- radf_mc_cv(n = attr(res, "n"), minw = 20)
summary(res, cv = cv)
#> 
#> ── Summary (minw = 20, lag = 0) ─────────────────── Monte Carlo (nrep = 1000) ──
#> 
#> series1 :
#> # A tibble: 3 × 5
#>   stat  tstat   `90`    `95`  `99`
#>   <fct> <dbl>  <dbl>   <dbl> <dbl>
#> 1 adf   -1.72 -0.426 -0.0758 0.500
#> 2 sadf   1.50  1.09   1.41   1.88 
#> 3 gsadf  2.63  1.96   2.16   2.69 
#> 
autoplot(res, cv = cv)


# The version without an intercept and its critical values
res0 <- radf_kp(y, minw = 20, intercept = FALSE)
cv0 <- radf_kp_cv(n = attr(res0, "n"), minw = 20, intercept = FALSE)
summary(res0, cv = cv0)
#> 
#> ── Summary (minw = 20, lag = 0) ───────────── Kernel-Purged MC (nboot = 2000) ──
#> 
#> series1 :
#> # A tibble: 3 × 5
#>   stat  tstat  `90`  `95`  `99`
#>   <fct> <dbl> <dbl> <dbl> <dbl>
#> 1 adf   0.272 0.778  1.23  1.97
#> 2 sadf  3.13  2.33   2.67  3.28
#> 3 gsadf 7.41  3.32   3.69  4.68
#> 
# }
```
