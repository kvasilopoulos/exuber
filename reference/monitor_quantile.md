# QPWY/QPSY Recursive Quantile Monitoring (Wu, Shi & Wu 2025)

`monitor_quantile` implements the QPWY and QPSY real-time monitoring
strategies of Wu, Shi & Wu (2025). They are quantile-regression (QR)
analogues of the recursive ADF t-statistics of PWY and PSY, and they
test at a chosen conditional quantile `tau`, in contrast to the single
full-sample test in
[`quantile_test`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md).
`type = "qpwy"` uses the expanding window `[1, r]`, which has the shape
of `badf` in
[`radf`](https://kvasilopoulos.github.io/exuber/reference/radf.md).
`type = "qpsy"` also takes the supremum over every window start, which
has the shape of `bsadf`.

## Usage

``` r
monitor_quantile(
  data,
  tau = 0.5,
  minw = NULL,
  nrep = 500L,
  sig_lvl = 95,
  seed = NULL,
  type = c("qpwy", "qpsy"),
  boundary = c("asymptotic", "bootstrap")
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

- tau:

  Quantile to test at, in `(0, 1)`. It is fixed, in contrast to the
  `"optimal"` grid search in
  [`quantile_test`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md),
  because eq. 25 of WSW takes `tau` as a given parameter of the
  monitoring statistic and does not reselect it at each recursion point.

- minw:

  A positive integer. The minimum window size (default = \\(0.01 +
  1.8/\sqrt{T})T\\, where T denotes the sample size).

- nrep:

  Number of replications for the boundary: Monte Carlo draws of the
  limit with `boundary = "asymptotic"`, bootstrap resamples with
  `boundary = "bootstrap"`.

- sig_lvl:

  Significance level, one of `90`, `95`, `99`.

- seed:

  Optional seed for the Monte Carlo draws.

- type:

  `"qpwy"` (expanding window) or `"qpsy"` (also the supremum over window
  starts).

- boundary:

  `"asymptotic"` (simulated limit, the default) or `"bootstrap"`
  (Algorithm 1 of Wu, Shi & Wu 2025).

## Value

An object of class `monitor_quantile_obj`: a list with the statistic
path `stat`, the flat `boundary`, the estimated `delta` (reported for
both boundaries, used only by the asymptotic one), and `alarm` and
`alarm_date` (the first breach, `NA` if there is none).

## Details

The point statistic needs genuine QR fits, because there is no
closed-form recursive update as there is for OLS. QPWY needs `O(T)` fits
and QPSY needs `O(T^2)`, so QPSY takes seconds for each series at
`n = 200` and the time grows quadratically.

The boundary is a single **flat** value and not one value for each `r`.
It is the quantile of the supremum of each null path, constructed like
the `sadf_cv` of
[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md),
which controls the first-crossing false-alarm rate. `boundary` chooses
how the null paths are generated.

With `boundary = "asymptotic"` (the default) the function simulates the
limiting null distribution
`delta * Q_{r1,r2} + sqrt(1 - delta^2) * Z_{r1,r2}` in each call. Here
`delta` is a correlation coefficient estimated from the data (as in
[`quantile_test`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md)),
`Q` is the Dickey-Fuller t functional and `Z` is its counterpart driven
by an independent Brownian motion. Both are simulated for every window,
so no QR fits are needed and the boundary is cheap.

With `boundary = "bootstrap"` the function applies Algorithm 1 of Wu,
Shi & Wu (2025) to the whole path. It resamples the centered first
differences of the series with replacement, cumulates them into a null
random walk and recomputes the QPWY or QPSY path on it, `nrep` times.
The boundary is the quantile of the `nrep` path maxima. It follows the
finite-sample distribution of the statistic in the data at hand, so it
removes most of the size distortion of the asymptotic boundary described
below. Each replicate costs a full statistic path, which is `O(T)` QR
fits for QPWY and `O(T^2)` for QPSY. The fits and the replicates run in
C++ on `getOption("exuber.ncores")` threads. The paper also discards the
first 100 draws of each resample. We omit this step because the
statistic has an intercept, so it does not depend on the level of the
series, and the draws are i.i.d., so the retained values already have
the same distribution.

## Note

The function simulates the critical value (the boundary) internally in
each call, with an unexported helper, `quantile_boundary_sim`. There is
currently no reusable exported cv counterpart for this function. This
gap is tracked separately and is not addressed here.

The function returns its own class and not `radf_obj`, so it does not
work with [`summary()`](https://rdrr.io/r/base/summary.html),
`\link{datestamp}` and `tidy`. It has its own
[`print()`](https://rdrr.io/r/base/print.html) and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
methods instead. [`print()`](https://rdrr.io/r/base/print.html) shows
the statistic, the boundary and delta. See
[`vignette("naming-and-analysis", package = "exuber")`](https://kvasilopoulos.github.io/exuber/articles/naming-and-analysis.md)
for which functions fit the shared pipeline and which do not.

## Caveats

The asymptotic boundary is well sized near the median in finite samples,
with a false-alarm rate of 3.5 to 5.0% at a nominal 5% (Gaussian and
\\t_3\\ innovations, `tau = 0.5`). Away from the median the small early
windows make both statistics oversized, and QPSY badly so even with
Gaussian innovations. The false-alarm rate of QPSY is 37.5% at
`tau = 0.9` (Gaussian). With \\t_3\\ innovations it is 24% at
`tau = 0.8` and 47% at `tau = 0.9` (`n = 100`). With \\t_3\\ innovations
the rate for QPWY is 6.5 to 9% at `tau = 0.2` and `0.8` and 13.5% at
`tau = 0.9` (`n = 150`). Wu, Shi & Wu advise against extreme quantiles
in small samples and use bootstrap critical values for monitoring, which
is what `boundary = "bootstrap"` provides. With it the false-alarm rate
was between 2.5 and 6.7% in every case above (`n = 100` for QPWY,
`n = 60` for QPSY, `nrep = 199` and `99`), including QPSY at `tau = 0.8`
and `0.9`. The bootstrap boundary of one series is noisy for QPSY with
heavy tails at extreme quantiles, so keep the default `nrep` or more
there. Tied values, such as those of a rounded index, can give the
regression on a window several solutions. quantreg then warns that the
solution may be nonunique, and this function can pick a different one,
which changes the statistic of that window. On series rounded to one
decimal this happened in under 1% of windows. For `type = "qpsy"` with
`tau` away from 0.5 and the asymptotic boundary, the function emits a
short pointer as a message, once per R session (see
[`suppressMessages`](https://rdrr.io/r/base/message.html)), and stores
it as `attr(x, "caveat")`. The numbers for both boundaries are in
docs/alternative-paradigms.md.

## Settings of the authors

Wu, Shi & Wu (2025) monitor at the quantile selected by their eq. 33 and
use bootstrap critical values, with 199 replications in the simulations
and 999 in the application. For one series the closest call is
`monitor_quantile(y, tau = quantile_test(y)$tau, boundary = "bootstrap", nrep = 199)`,
and `type = "qpsy"` gives their second statistic. The minimum window of
their simulations is the default. In the application it is 24 months.

Three parts of their procedure are not available. They compute a new
critical value at every date from the data up to that date, whereas
exuber has one boundary for the whole path. They estimate the density
with an Epanechnikov kernel, and exuber uses a Gaussian one. In the
application they choose the lag by BIC at every date, and exuber has no
lags.

The default is `tau = 0.5` because the asymptotic boundary is accurate
there. For `type = "qpwy"` with 100 Gaussian observations the
false-alarm rate at the 5% level is 3.0% with either boundary.

## Status

**\[experimental\]**

## References

Wu, R., Shi, S., & Wu, J. (2025). Quantile analysis for financial bubble
detection and surveillance. Journal of Time Series Analysis, 46(5),
908-931.

## See also

[`quantile_test`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md)
for the static, full-sample version of this test, and
[`monitor`](https://kvasilopoulos.github.io/exuber/reference/monitor.md)
for the monitoring alternative based on OLS.

Other monitoring:
[`monitor()`](https://kvasilopoulos.github.io/exuber/reference/monitor.md),
[`monitor_cusum()`](https://kvasilopoulos.github.io/exuber/reference/monitor_cusum.md),
[`monitor_lbi()`](https://kvasilopoulos.github.io/exuber/reference/monitor_lbi.md)

## Examples

``` r
# \donttest{
# Heavy-tailed (t3) innovations, explosive from t = 150 to the sample end
y <- sim_psy1(n = 200, te = 150, tf = 200, seed = 7,
  e = sim_innov(199, dist = "t", df = 3))
res <- monitor_quantile(y, tau = 0.5, nrep = 100, seed = 1)
print(res)
#> 
#> ── monitor_quantile (QPWY, n = 200, minw = 27, tau = 0.5, sig_lvl = 95%, asympto
#> 
#>    series  alarm  alarm_date  delta  boundary
#>   series1    164         164  0.623     1.636
#> 
autoplot(res)


# Monitoring an upper quantile is typically more powerful for right-tailed
# bubbles, but see the Caveats section on extreme quantiles
autoplot(monitor_quantile(y, tau = 0.8, nrep = 100, seed = 1))


# QPSY: supremum over window starts too (O(n^2) QR fits, slower)
monitor_quantile(y[101:200], tau = 0.5, nrep = 100, seed = 1, type = "qpsy")
#> 
#> ── monitor_quantile (QPSY, n = 100, minw = 19, tau = 0.5, sig_lvl = 95%, asympto
#> 
#>    series  alarm  alarm_date  delta  boundary
#>   series1     53          53  0.754     2.062
#> 

# Bootstrap boundary (Algorithm 1 of Wu, Shi & Wu): one full statistic path per
# replicate, so keep nrep small in a first run
monitor_quantile(y, tau = 0.8, nrep = 49, seed = 1, boundary = "bootstrap")
#> 
#> ── monitor_quantile (QPWY, n = 200, minw = 27, tau = 0.8, sig_lvl = 95%, bootstr
#> 
#>    series  alarm  alarm_date  delta  boundary
#>   series1    161         161  0.831     1.883
#> 
# }
```
