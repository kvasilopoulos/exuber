# Union-of-Rejections Kernel-Purged PSY Test

`radf_kp_union` computes the union-of-rejections test \\UPSY\_\sigma\\
of Harvey, Leybourne, Taylor & Zu (2024, Section 5), which the authors
recommend. It rejects the null hypothesis of a unit root when either the
kernel-purged statistic with an intercept (\\PSY\_\sigma\\) or the one
without (\\PSY^\*\_\sigma\\) is large, with a common scaling that keeps
the size of the combined test at the chosen level. In the simulations of
the paper its power is within 0.04 of the better of the two statistics
in every setting.

## Usage

``` r
radf_kp_union(
  data,
  minw = NULL,
  kernel = c("gaussian", "uniform"),
  h = NULL,
  nrep = 2000L,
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

- kernel:

  Kernel for the spot-volatility estimator, `"gaussian"` (default, as in
  the paper) or `"uniform"`.

- h:

  Bandwidth for the spot-volatility estimator. The default is
  `0.1 * T^(-0.25)`, the setting of the paper (Table I, Section 6).

- nrep:

  Number of Monte Carlo replications.

- seed:

  Seed for the random number generator.

## Value

A list of class `radf_kp_union_obj` with the statistics of each series
(`psy`, `psy_star`, `upsy`), their critical values at the 0.10, 0.05 and
0.01 levels (`psy_cv`, `psy_star_cv`, `upsy_cv`), which are the same for
every series of the same length, and their Monte Carlo p-values
(`p_psy`, `p_psy_star`, `p_upsy`).

## Details

The union statistic is \$\$UPSY\_\sigma = \max\left(\frac{cv^\*}{cv}
PSY\_\sigma, PSY^\*\_\sigma\right),\$\$ where \\cv\\ and \\cv^\*\\ are
the 0.05-level critical values of the two statistics. The function
simulates all three null distributions from the same Gaussian random
walks, each purged as the data are, and returns the statistics with
their critical values and p-values.

The paper writes the scaling as the inverse ratio applied to
\\PSY^\*\_\sigma\\, which puts the union on the scale of
\\PSY\_\sigma\\. Both give the same decision. We use the scale of
\\PSY^\*\_\sigma\\ because Table I of the paper reports the critical
values of the union on that scale.

## Note

The function returns its own class and not `radf_obj`, so it does not
work with [`summary()`](https://rdrr.io/r/base/summary.html),
[`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
and `tidy`. It has its own
[`print()`](https://rdrr.io/r/base/print.html) and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
methods.

## Settings of the authors

Harvey, Leybourne, Taylor & Zu (2024) use a minimum window of 10 percent
of the sample, a Gaussian kernel with `h = 0.1 * T^(-0.25)`, no lags and
2000 replications. The call is
`radf_kp_union(y, minw = floor(0.1 * n))`. The default minimum window of
exuber is
[`psy_minw`](https://kvasilopoulos.github.io/exuber/reference/psy_minw.md),
as for all its tests. The paper scales with the ratio of critical values
at the level of the test. The function always uses the ratio at the 0.05
level. In the limit the ratio is 1.588, 1.574 and 1.552 at the 0.10,
0.05 and 0.01 levels (Table I), so the choice matters little. The paper
writes the scaling with asymptotic critical values, while its
finite-sample critical values of the union match the ratio of the
finite-sample ones, and the function uses those. With 2000 replications
and the settings of the authors it gives 3.801 and 3.616 at the 0.05
level for 200 and 400 observations, against 3.804 and 3.598 in Table I.

We checked the size at the 0.05 level on 1000 random walks of 200
observations for each of the eight volatility paths of the paper,
logistic shifts by a factor of 1/6, 1/3, 3 or 6 at 40 or 80 percent of
the sample. The union rejected between 5.4 and 6.2 percent of them,
\\PSY\_\sigma\\ between 5.0 and 6.3 percent and \\PSY^\*\_\sigma\\
between 4.8 and 5.2 percent. With an abrupt tripling of the volatility
at mid-sample the union and \\PSY\_\sigma\\ rejected 7.2 percent and
\\PSY^\*\_\sigma\\ 4.8 percent.

## Status

**\[experimental\]**

## References

Harvey, D. I., Leybourne, S. J., Taylor, A. M. R., & Zu, Y. (2024). A
new heteroskedasticity-robust test for explosive bubbles. Journal of
Time Series Analysis.
[doi:10.1111/jtsa.12784](https://doi.org/10.1111/jtsa.12784)

## See also

[`radf_kp`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md)
and
[`radf_kp_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_cv.md)
for each statistic on its own, with the
[`summary()`](https://rdrr.io/r/base/summary.html) and
[`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
pipeline.

Other volatility-robust tests:
[`cusum_test()`](https://kvasilopoulos.github.io/exuber/reference/cusum_test.md),
[`radf_kp()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md),
[`radf_kp_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_cv.md),
[`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md),
[`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md),
[`radf_sign()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md),
[`radf_sign_dm()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm.md),
[`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md),
[`ssu_test()`](https://kvasilopoulos.github.io/exuber/reference/ssu_test.md)

## Examples

``` r
# \donttest{
y <- sim_psy1(n = 200, seed = 1, e = sim_vol_break(199))
res <- radf_kp_union(y, minw = 20, nrep = 500, seed = 1)
print(res)
#> 
#> ── radf_kp_union (minw = 20, nrep = 500) ───────────────────────────────────────
#> 
#>    series    PSY  PSY_star   UPSY  p_PSY  p_PSY_star  p_UPSY
#>   series1  2.633     7.405  7.405      0           0       0
#> 
#> Critical values:
#>            90%   95%   99%
#> PSY      1.647 1.786 2.087
#> PSY_star 3.221 3.434 4.222
#> UPSY     3.402 3.716 4.424
#> 
autoplot(res)

# }
```
