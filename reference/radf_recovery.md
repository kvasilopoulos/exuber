# Reverse-Regression Dating of Crisis Origination and Market Recovery

`radf_recovery` implements the reverse-regression dating of Phillips &
Shi (2014). It reverses the series and runs the existing bsadf recursion
of [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
on it. It then locates the first up-crossing of the critical-value
boundary of
[`radf_recovery_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery_cv.md),
which is the market recovery date, and the next down-crossing, which is
the crisis (collapse) origination date in the original series. Both are
mapped back to the original time index.

## Usage

``` r
radf_recovery(
  data,
  minw = NULL,
  lag = 0,
  nrep = 1000L,
  sig_lvl = 95,
  seed = NULL,
  min_duration = 0L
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

- nrep:

  Number of Monte Carlo replications for the critical value in
  [`radf_recovery_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery_cv.md).

- sig_lvl:

  Significance level, one of `90`, `95`, `99`.

- seed:

  Optional seed for the Monte Carlo draws.

- min_duration:

  Minimum number of consecutive periods above the boundary for a run to
  count as an episode. The default `0` keeps every run and suits a
  sudden crash. Use `psy_ds(n)` when the collapse lasts several periods.
  See Details.

## Value

An object of class `radf_recovery_obj`: a list with `f_c` and `f_r` (the
estimated dates, `NA` if not identified), `detected` (logical, whether
the series was dated at all) and `censored` (logical, whether `f_c` is
left-censored by the start of the reverse-time sample).

## Details

The function returns two dates for each series. `f_c` is the crisis
origination (collapse-onset) date, a reverse-regression alternative to
the collapse date that
[`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
already dates from the forward test. `f_r` is the market recovery date,
and `f_c <= f_r` always holds by construction, because the down-crossing
is searched only after the up-crossing. If no up-crossing is found,
neither date is identified (`NA`, `detected = FALSE`). If an up-crossing
is found but no later down-crossing occurs before the reverse-time
sample ends, `f_c` is `NA` and `censored = TRUE`, which means that the
crisis origination predates the observed sample.

A series is dated only when the GSADF statistic of the reversed series
exceeds its critical value from
[`radf_recovery_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery_cv.md).
The date-by-date boundary is a pointwise critical value, so a random
walk crosses it somewhere in the sample far more often than the nominal
level (in about a quarter of samples at n = 100 and the 95% level, as
with the forward boundary of
[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)).
Requiring the sample-wide test to reject first brings the
false-detection rate back to the nominal level, in the same way as
[`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
gives no episodes to a series that does not reject.

`min_duration` is the minimum duration \\L_T\\ that Phillips & Shi
(2014, eq. 5-6) take from Phillips, Shi & Yu: a run of exceedances
shorter than `min_duration` periods is treated as noise and skipped, and
the dates come from the first run that lasts long enough. The default
`0` applies the crossing rule of eq. 8-9 literally.
[`psy_ds`](https://kvasilopoulos.github.io/exuber/reference/psy_minw.md)
gives the usual choice, \\\log(T)\\ rounded.

Which value to use depends on the crash. In reverse time a crash is the
run of exceedances, so a sudden crash gives a short run, and a minimum
duration skips it. In 2000 simulated series of 200 observations with a
sudden crash, `psy_ds(n)` lowers the share of series that are dated from
88% to 5%. Keep `0` for such a crash, as the authors advise. When the
collapse lasts a tenth of the sample, `psy_ds(n)` dates 91% of the
series, against 92%, and lowers the mean absolute error of `f_c` from
13.8 to 7.4 observations.

## Note

The function returns its own class and not `radf_obj`, so it does not
work with [`summary()`](https://rdrr.io/r/base/summary.html),
`\link{datestamp}` and `tidy`. It has its own
[`print()`](https://rdrr.io/r/base/print.html) and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
methods instead. [`print()`](https://rdrr.io/r/base/print.html) shows
the origination and recovery dates. See
[`vignette("naming-and-analysis", package = "exuber")`](https://kvasilopoulos.github.io/exuber/articles/naming-and-analysis.md)
for which functions fit the shared pipeline and which do not.

## Caveats

**\[experimental\]**

**Validation status (2026-12-29).** On synthetic collapse-then-recovery
data (n = 100, 40 series) the recovery date `f_r` has a bias of a few
observations, in line with the Monte Carlo study of the paper. With
`min_duration = 0` the crisis origination date `f_c` is biased late, by
13 observations on average. A short run of exceedances caused by noise
in the recovery segment counts as the first up-crossing, and the down
crossing that ends it then falls inside the recovery period. With
`min_duration = psy_ds(n)` the mean bias of `f_c` is under two
observations and its mean absolute error falls from 19 to 7, close to
that of `f_r`. This gain does not carry over to sudden crashes, see
Details. The function emits a short pointer to this section as a message
the first time it is called with `min_duration = 0` in an R session (use
[`suppressMessages`](https://rdrr.io/r/base/message.html) to silence it)
and stores it as `attr(x, "caveat")` on the returned object. See
docs/dating-and-root-inference.md for the full numbers.

## Settings of the authors

Phillips & Shi (2014) apply the crossing rule to every series. The
condition that the GSADF statistic of the reversed series rejects is
ours, and it cannot be switched off. Without it the rule dates 26.5% of
random walks at the 5% level (n = 100), and with it 4.5%.

In their simulations the authors use a minimum window of 24 observations
for a sample of 100, no lags and critical values from 2000 replications.
The call is `radf_recovery(y, minw = 24, nrep = 2000)`. The default
window is
[`psy_minw`](https://kvasilopoulos.github.io/exuber/reference/psy_minw.md),
which is 19 for 100 observations, and the default of 1000 replications
saves time. In their application they also ask for a minimum duration of
one year (`min_duration = 12` with monthly data) and select up to 4 lags
by BIC, which is not available.

## References

Phillips, P. C. B., & Shi, S. (2014). Financial Bubble Implosion and
Reverse Regression. Cowles Foundation Discussion Paper No. 1967, Yale
University. Published in Econometric Theory.

## See also

[`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
for the forward, non-reversed dating of origination and collapse that
this function complements.

Other dating:
[`dating_hls()`](https://kvasilopoulos.github.io/exuber/reference/dating_hls.md),
[`dating_hlw()`](https://kvasilopoulos.github.io/exuber/reference/dating_hlw.md),
[`dating_knp()`](https://kvasilopoulos.github.io/exuber/reference/dating_knp.md),
[`dating_pdc()`](https://kvasilopoulos.github.io/exuber/reference/dating_pdc.md),
[`rootstamp()`](https://kvasilopoulos.github.io/exuber/reference/rootstamp.md)

## Examples

``` r
# \donttest{
# The expansion, bubble, collapse and recovery process of sim_ps1()
y <- sim_ps1(n = 100, seed = 1)
res <- radf_recovery(y, minw = 15, nrep = 200, seed = 1, min_duration = psy_ds(y))
print(res)
#> 
#> ── radf_recovery (n = 100, minw = 15, level = 95%) ─────────────────────────────
#> 
#>    series  f_c  f_r  detected  censored
#>   series1   57   67      TRUE     FALSE
#> 

# Plot the series with the estimated collapse (f_c) and recovery (f_r) points
autoplot(res)

# }
```
