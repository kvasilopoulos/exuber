# Critical Values for the Kernel-Purged PSY Test

`radf_kp_cv` returns Monte Carlo critical values for
[`radf_kp`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md).
With an intercept they are those of
[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md).
Without one they are the quantiles of the no-intercept recursive
Dickey-Fuller statistic on a Gaussian random walk that starts at zero,
which by Theorem 2 of Harvey, Leybourne, Taylor & Zu (2024) is the null
limit of \\PSY^\*\_\sigma\\.

## Usage

``` r
radf_kp_cv(n, minw = NULL, nrep = 2000L, intercept = TRUE, seed = NULL)
```

## Arguments

- n:

  Number of observations, `attr(x, "n")` of the result of
  [`radf_kp`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md)
  called with the same `intercept`.

- minw:

  Minimum window. The default is
  [`psy_minw`](https://kvasilopoulos.github.io/exuber/reference/psy_minw.md).

- nrep:

  Number of Monte Carlo replications.

- intercept:

  Logical, as in
  [`radf_kp`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md).

- seed:

  Seed for the random number generator.

## Value

A `radf_cv` object that
[`summary()`](https://rdrr.io/r/base/summary.html),
[`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
accept.

## Details

The random walks are not purged, so in samples of a few hundred
observations the values are higher than those of the purged statistic
and the test is conservative (see
[`radf_kp`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md)).
[`radf_kp_union`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_union.md)
simulates purged random walks.

## Status

**\[experimental\]**

## References

Harvey, D. I., Leybourne, S. J., Taylor, A. M. R., & Zu, Y. (2024). A
new heteroskedasticity-robust test for explosive bubbles. Journal of
Time Series Analysis.
[doi:10.1111/jtsa.12784](https://doi.org/10.1111/jtsa.12784)

## See also

[`radf_kp`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md),
[`radf_kp_union`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_union.md)

Other volatility-robust tests:
[`cusum_test()`](https://kvasilopoulos.github.io/exuber/reference/cusum_test.md),
[`radf_kp()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md),
[`radf_kp_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_union.md),
[`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md),
[`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md),
[`radf_sign()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md),
[`radf_sign_dm()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm.md),
[`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md),
[`ssu_test()`](https://kvasilopoulos.github.io/exuber/reference/ssu_test.md)

## Examples

``` r
cv <- radf_kp_cv(100, nrep = 200, intercept = FALSE, seed = 1)
tidy(cv)
#> # A tibble: 3 × 4
#>   sig     adf  sadf gsadf
#>   <fct> <dbl> <dbl> <dbl>
#> 1 90    0.807  2.28  2.92
#> 2 95    1.19   2.58  3.17
#> 3 99    1.78   3.40  4.23
```
