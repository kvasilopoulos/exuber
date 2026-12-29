# Sequential LBI Monitoring for an Unknown Bubble Start Date (Breitung & Diegel 2025)

`monitor_lbi` implements the sequential extension of the locally best
invariant statistic of
[`lbi_test`](https://kvasilopoulos.github.io/exuber/reference/lbi_test.md).
It monitors a series in real time when the start date of the bubble is
unknown. After a training window `[1, T*]` that is assumed free of
exuberance, it compares the exponentially weighted partial sum of the
post-training first differences with a boundary and flags the first
monitoring date at which the boundary is breached.

## Usage

``` r
monitor_lbi(
  data,
  r_star = 0.5,
  c_bar = 2.1,
  sig_lvl = 95,
  boundary = c("weighted", "constant"),
  drift = FALSE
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

- r_star:

  The end of the training window: a fraction in `(0, 1)` of the sample
  (default `0.5`), or an integer number of observations if `>= 1`.

- c_bar:

  Exponential up-weighting parameter for later monitoring observations,
  which are more likely to be bubble-like (their eq. 12), `>= 0`. The
  default `2.1` is the value of the authors for real-time monitoring,
  and the weighted boundary has critical values for this value only. `0`
  is the flat-weight "mCUSUM" variant, which weights every monitoring
  date equally. Its weighted boundary is constant, so both choices of
  `boundary` then give the same result. Any other value needs
  `boundary = "constant"`, whose critical values are the same for every
  `c_bar`.

- sig_lvl:

  Significance level on the 0 to 100 scale used throughout the package,
  one of `90`, `95`, `97.5`, `99` or `99.5`. Table 1 of Breitung &
  Diegel tabulates only these.

- boundary:

  `"weighted"` (default) for a boundary proportional to the weights, or
  `"constant"` for a flat one.

- drift:

  Whether the series may have a linear trend, that is a random walk with
  drift under the null hypothesis. With `TRUE` the detector cumulates
  the recursive residuals of the first differences: each difference
  minus the mean of all earlier ones, scaled to unit variance. The
  variance is then the one around the mean of the training window. The
  boundary does not change. The default is `FALSE`.

## Value

An object of class `monitor_lbi_obj`: a list with the statistic path in
the monitoring region (`stat`), the `boundary` (one value for each
monitoring date, or a single number if it is constant), the length of
the training window `T_star`, and `alarm` and `alarm_date` (the first
breach, `NA` if there is none).

## Details

Their eq. 15 shows that this partial sum, normalized by the fixed length
of the monitoring horizon, converges to a standard Brownian motion on
`[0, 1]` under the null. The normalization is not `sqrt(t)`, which
differs from the Chu-Stinchcombe-White-style boundary of
[`monitor_cusum`](https://kvasilopoulos.github.io/exuber/reference/monitor_cusum.md).
One critical value therefore controls the probability of a false alarm
over the whole monitoring window.

With `boundary = "weighted"`, the default, the boundary is proportional
to the weights, so it is low at the start of the monitoring period and
rises with them. With `boundary = "constant"` it is one number. In the
retrospective comparison of the paper this constant-boundary detector
("mCUSUM" at `c_bar = 0`, "wCUSUM" at `c_bar > 0`) is more powerful than
the classical CUSUM test with a time-varying boundary.

## Note

The critical values are a table lookup and need no simulation when you
call the function. Those of the constant boundary are in Table 1 of
Breitung & Diegel (2025). For the weighted boundary they publish the
value of the 5% level, 1.25. We simulated the values of the other
levels: 1.10, 1.37, 1.52 and 1.63 for `sig_lvl` 90, 97.5, 99 and 99.5.

The function returns its own class and not `radf_obj`, so it does not
work with [`summary()`](https://rdrr.io/r/base/summary.html),
`\link{datestamp}` and `tidy`. It has its own
[`print()`](https://rdrr.io/r/base/print.html) and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
methods instead. [`print()`](https://rdrr.io/r/base/print.html) shows
the boundary and the alarm. See
[`vignette("naming-and-analysis", package = "exuber")`](https://kvasilopoulos.github.io/exuber/articles/naming-and-analysis.md)
for which functions fit the shared pipeline and which do not.

## Settings of the authors

Breitung & Diegel (2025) use two detectors for real-time monitoring
(their Section 4.2). One has the weights of `c_bar = 2.1` and a boundary
that is proportional to the weights, with a critical value of 1.25 at
the 5% level. This is the default. The other has flat weights and the
constant boundary, 1.95 at the 5% level, which is `c_bar = 0`.

`c_bar = 2` with `boundary = "constant"` is the detector that they
recommend for a retrospective test. Its small early weights delay the
alarm in monitoring. We compared the three on 5000 series of 200
observations with a training window of 100 and a root of 1.03 from
observation 130. By the end of the sample 42% have an alarm with the
default, 41% with flat weights and 44% with the retrospective detector.
In the first 20 periods of the bubble the shares are 13.1%, 8.7% and
0.8%.

For a series with a linear trend the authors remove the mean of the
earlier differences from each difference (Section 4.1 of the working
paper, Breitung & Diegel 2024). Use `drift = TRUE` for this version. In
5000 random walks of 200 observations with a training window of 100, it
raises a false alarm for 4.1\\ drift, 19.8\\ The price is a later alarm.
In the comparison above the share with an alarm in the first 20 periods
of the bubble is 7.1\\ and by the end of the sample it is 40\\

The variance comes from the training window, as in the paper. The
detector is therefore not robust to a change in volatility after the
training window.

## Status

**\[experimental\]**

## References

Breitung, J., & Diegel, M. (2025). Sequential detector statistics for
speculative bubbles. Journal of Time Series Analysis, 46(5), 829-845.

Breitung, J., & Diegel, M. (2024). Sequential detector statistics for
speculative bubbles. Working paper, SSRN 5065510.

## See also

[`lbi_test`](https://kvasilopoulos.github.io/exuber/reference/lbi_test.md)
for the static version, which assumes a known bubble window that spans
the full sample.
[`monitor_cusum`](https://kvasilopoulos.github.io/exuber/reference/monitor_cusum.md)
and
[`monitor`](https://kvasilopoulos.github.io/exuber/reference/monitor.md)
are monitoring detectors with a structurally different construction.

Other monitoring:
[`monitor()`](https://kvasilopoulos.github.io/exuber/reference/monitor.md),
[`monitor_cusum()`](https://kvasilopoulos.github.io/exuber/reference/monitor_cusum.md),
[`monitor_quantile()`](https://kvasilopoulos.github.io/exuber/reference/monitor_quantile.md)

## Examples

``` r
# \donttest{
# A martingale training window, explosive from t = 150 to the sample end
y <- sim_psy1(n = 200, te = 150, tf = 200, seed = 7)
res <- monitor_lbi(y, r_star = 100)
print(res) # alarm should fire soon after t = 150
#> 
#> ── monitor_lbi (T* = 100 / 200, c_bar = 2.1, weighted boundary, b_alpha = 1.25) 
#> 
#>    series  alarm  alarm_date
#>   series1    154         154
#> 
autoplot(res)


# Flat weights and a constant boundary
autoplot(monitor_lbi(y, r_star = 100, c_bar = 0))

# }
```
