# Common-Bubble Detection via PCA + PSY

`radf_common` tests for a bubble that is common to a panel of series
(Chen, Phillips & Shi, 2023). It extracts the first principal component
of the panel and runs the ordinary
[`radf`](https://kvasilopoulos.github.io/exuber/reference/radf.md) test
on it. The output is an ordinary `radf_obj`, so every downstream method
([`tidy()`](https://generics.r-lib.org/reference/tidy.html),
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html),
[`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
and so on) works on it without further effort.

## Usage

``` r
radf_common(data, minw = NULL, r = 1)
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

- r:

  Number of principal components to extract (default 1, which the paper
  recommends as "sufficient... for the purpose of bubble
  identification"). Only the first is used for detection. The others are
  returned for inspection in the `"prcomp"` attribute.

## Value

A `radf_obj` (see
[`radf`](https://kvasilopoulos.github.io/exuber/reference/radf.md))
computed on the first principal component of the panel, with the fitted
`prcomp` object attached as an attribute (`attr(x, "prcomp")`).

## Details

The critical values depend on what the series have in common when there
is no bubble. In the null model of the paper one I(1) factor drives the
whole panel, and Theorem 4.3 states that the limit of the statistic is
then that of the standard PSY statistic, which is what
[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
simulates. The null model of
[`radf_common_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md)
is a panel of independent random walks. The first principal component
then picks up movements that the series share by chance, and the
critical values grow with the panel width `N`. At `N = 100` they are
more than double those of
[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md).
We recommend
[`radf_common_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md)
when the series may be unrelated, because the values of
[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
are then much too low. For a panel that is known to share a stochastic
trend
[`radf_common_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md)
is conservative.

## Note

The function returns the output of
[`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
computed on the extracted factor, and
[`radf_common_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md)
computes the full time-varying boundary alongside the scalar critical
values. The full [`summary()`](https://rdrr.io/r/base/summary.html),
[`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
`tidy` and `autoplot` pipeline therefore works (see
[`vignette("naming-and-analysis", package = "exuber")`](https://kvasilopoulos.github.io/exuber/articles/naming-and-analysis.md)).

## Settings of the authors

Chen, Phillips & Shi (2023) use the default minimum window of exuber in
their application (21 of 123 months). Their settings differ from the
defaults in three places.

- They extract the factor without removing the mean of each series. The
  call is `radf(X %*% eigen(crossprod(X))$vectors[, 1])` for a matrix
  `X`.

- They choose the lag by BIC with at most four. That is not available,
  and this function has no `lag` argument. A fixed lag is possible with
  `radf(f, lag = 1)`, where `f` is `attr(x, "prcomp")$x[, 1]` for a
  result `x` of this function.

- Their critical values come from the bootstrap of Phillips & Shi (2020)
  on the factor, with 5000 replications and the size controlled over 12
  months. The call is
  `radf_wb_ps_cv(f, nboot = 5000, tb = psy_minw(n) + 11)`. The bootstrap
  series of the authors also contain the estimated intercept, which
  [`radf_wb_ps_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md)
  leaves out.

These settings are taken from the working paper (Cowles Foundation
Discussion Paper 2251).

## Status

**\[experimental\]**

## References

Chen, Y., Phillips, P. C. B., & Shi, S. (2023). Common Bubble Detection
in Large Dimensional Financial Systems. Journal of Financial
Econometrics, 21(4), 989-1063.

## See also

[`radf`](https://kvasilopoulos.github.io/exuber/reference/radf.md) for
the underlying test, which is unmodified, and
[`radf_common_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md)
for its critical values, which are specific to the panel width.

Other multivariate:
[`cobubble_test()`](https://kvasilopoulos.github.io/exuber/reference/cobubble_test.md),
[`contagion_reg()`](https://kvasilopoulos.github.io/exuber/reference/contagion_reg.md)

## Examples

``` r
# \donttest{
# A panel of 5 series driven by one shared latent bubble factor
x <- sim_common(n_series = 5, n = 100, seed = 123)
res <- radf_common(x, minw = 20)
print(res)
#> 
#> ── radf (minw = 20, lag = 0) ───────────────────────────────────────────────────
#> 
#>        id     adf  sadf  gsadf
#>   series1  -2.577  5.78  5.922
#> 
#>   gsadf_panel
#>         5.922
#> 

# radf_common_cv() is needed here and radf_mc_cv() does not apply (see Details)
cv <- radf_common_cv(n = 100, N = ncol(x), minw = 20)
summary(res, cv = cv)
#> 
#> ── Summary (minw = 20, lag = 0) ─────────────────── Monte Carlo (nrep = 1000) ──
#> 
#> series1 :
#> # A tibble: 3 × 5
#>   stat  tstat  `90`  `95`  `99`
#>   <fct> <dbl> <dbl> <dbl> <dbl>
#> 1 adf   -2.58 0.421 0.757  1.42
#> 2 sadf   5.78 1.89  2.19   2.70
#> 3 gsadf  5.92 2.30  2.60   3.17
#> 

# The result is an ordinary radf_obj, so autoplot() and datestamp() work directly
autoplot(res, cv = cv)

datestamp(res, cv = cv)
#> 
#> ── Datestamp (min_duration = 0) ───────────────────────────────── Monte Carlo ──
#> 
#> series1 :
#>   Start Peak End Duration   Signal Ongoing
#> 1    45   55  56       11 positive   FALSE
#> 
# }
```
