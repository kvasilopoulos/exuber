# Recursively Demeaned Sign-Based Bubble Test (s-bar-PWY / s-bar-PSY)

`radf_sign_dm` computes the second sign-based analogue of the recursive
right-tailed unit root test of Harvey, Leybourne & Zu (2020), which the
paper denotes \\\bar{s}PWY\\/\\\bar{s}PSY\\. The construction is the
same as in
[`radf_sign`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md),
but it is built on a recursively (expanding-window) demeaned
cumulated-sign series,
`Ctilde_t = sum_{i=2}^{t} (sign(diff(y)_i) - mean(sign(diff(y)_{2:i})))`,
and not on the raw cumulated sign that `radf_sign` uses.

## Usage

``` r
radf_sign_dm(data, minw = NULL)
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

## Value

An object of class `radf_sign_dm_obj`/`radf_obj`. It is the same
`adf`/`badf`/`sadf`/`bsadf`/`gsadf` list as for
[`radf`](https://kvasilopoulos.github.io/exuber/reference/radf.md), and
it pairs with
[`radf_sign_dm_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md).

## Details

Harvey, Leybourne, Tatlow & Zu (2025) show that this statistic shares
the asymptotic level-shift robustness of
[`radf_sign`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md)
(see the `Level-shift robustness` section of that function). It does not
need Assumption 2 of the underlying HLZ (2020) theory, that the median
of the innovations is zero, which is a strictly weaker requirement than
the one
[`radf_sign`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md)
needs for its own invariance result. Their finite-sample simulations
also find that the recursive demeaning tends to reduce the size
distortion under level shifts further than `radf_sign` does, although
both are asymptotically robust to level shifts under the same condition.

## Note

The test needs the critical values from
[`radf_sign_dm_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md),
and
[`radf_sign_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_cv.md)
does not apply, because it is calibrated to the non-demeaned
[`radf_sign`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md)
statistic. The statistic is pivotal like `radf_sign`, so no bootstrap is
needed for each dataset.

The result carries the `radf_obj` class. Since 2026-08-18 the full
[`summary()`](https://rdrr.io/r/base/summary.html),
[`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
`tidy` and `autoplot` pipeline works, with the same fix as for
[`radf_sign`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md):
[`radf_sign_dm_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md)
now also computes `badf_cv` and `bsadf_cv`, and not only the three
scalar critical values. See
[`vignette("naming-and-analysis", package = "exuber")`](https://kvasilopoulos.github.io/exuber/articles/naming-and-analysis.md).

## Settings of the authors

Harvey, Leybourne & Zu (2020) and Harvey, Leybourne, Tatlow & Zu (2025)
use a minimum window of 10 percent of the sample. The call is
`radf_sign_dm(y, minw = floor(0.1 * n))` with
`radf_sign_dm_cv(n, minw = floor(0.1 * n))`. The default minimum window
of exuber is
[`psy_minw`](https://kvasilopoulos.github.io/exuber/reference/psy_minw.md),
as for all its tests. The corrections for serial correlation and the
treatment of unchanged prices are as described in
[`radf_sign`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md).

## Status

**\[experimental\]**

## References

Harvey, D. I., Leybourne, S. J., & Zu, Y. (2020). Sign-based unit root
tests for explosive financial bubbles in the presence of
deterministically time-varying volatility. Econometric Theory, 36(1),
122-169.

Harvey, D. I., Leybourne, S. J., Tatlow, D., & Zu, Y. (2025). Unit root
tests for explosive financial bubbles in the presence of deterministic
level shifts. Oxford Bulletin of Economics and Statistics, 87(5),
879-901. [doi:10.1111/obes.12668](https://doi.org/10.1111/obes.12668)

## See also

[`radf_sign_dm_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md)
for critical values, and
[`radf_sign`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md)
for the non-demeaned sign-based analogue.

Other volatility-robust tests:
[`cusum_test()`](https://kvasilopoulos.github.io/exuber/reference/cusum_test.md),
[`radf_kp()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md),
[`radf_kp_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_cv.md),
[`radf_kp_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_union.md),
[`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md),
[`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md),
[`radf_sign()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md),
[`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md),
[`ssu_test()`](https://kvasilopoulos.github.io/exuber/reference/ssu_test.md)

## Examples

``` r
# \donttest{
# Volatility triples half-way through the sample. This is the case of
# non-stationary volatility that this test is built for, and plain radf()
# over-rejects here
y <- sim_psy1(n = 200, seed = 1, e = sim_vol_break(199))
res <- radf_sign_dm(y, minw = 20)
print(res)
#> 
#> ── radf_sign_dm (minw = 20) ────────────────────────────────────────────────────
#> 
#>    series       adf   sadf  gsadf
#>   series1  -0.03298  2.492  6.081
#> 

cv <- radf_sign_dm_cv(n = 200, minw = 20)
summary(res, cv = cv)
#> 
#> ── Summary (minw = 20, lag = 0) ───── Sign-Based MC (demeaned) (nboot = 2000) ──
#> 
#> series1 :
#> # A tibble: 3 × 5
#>   stat    tstat  `90`  `95`  `99`
#>   <fct>   <dbl> <dbl> <dbl> <dbl>
#> 1 adf   -0.0330 0.888  1.28  1.98
#> 2 sadf   2.49   2.51   2.89  3.52
#> 3 gsadf  6.08   3.40   3.80  4.59
#> 
tidy(res, cv = cv)
#> # A tibble: 1 × 4
#>   id          adf  sadf gsadf
#>   <fct>     <dbl> <dbl> <dbl>
#> 1 series1 -0.0330  2.49  6.08
datestamp(res, cv = cv)
#> 
#> ── Datestamp (min_duration = 0) ──────────────────── Sign-Based MC (demeaned) ──
#> 
#> series1 :
#>   Start Peak End Duration   Signal Ongoing
#> 1    91  103 115       24 positive   FALSE
#> 2   156  157 158        2 negative   FALSE
#> 3   159  160 161        2 negative   FALSE
#> 
autoplot(res, cv = cv)

# }
```
