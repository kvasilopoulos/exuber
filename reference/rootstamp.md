# Confidence Interval and Doubling Time for an Explosive Root

Fits the AR(1) regression \\y_t = \rho y\_{t-1} + \epsilon_t\\ (the
model of Phillips & Magdalinos 2007), or with `intercept = TRUE` the
regression \\y_t = \mu + \rho y\_{t-1} + \epsilon_t\\ of Guo, Sun & Wang
(2019), and reports \\\hat\rho\\ together with a confidence interval and
the implied **doubling time** \\\log(2)/\log(\hat\rho)\\, which is the
number of periods the series needs to double in magnitude at the
estimated growth rate.

## Usage

``` r
rootstamp(object, ...)

# Default S3 method
rootstamp(
  object,
  sig_lvl = 95,
  type = c("normal", "cauchy"),
  intercept = FALSE,
  ...
)

# S3 method for class 'radf_obj'
rootstamp(
  object,
  ds,
  sig_lvl = 95,
  type = c("normal", "cauchy"),
  intercept = FALSE,
  ...
)
```

## Arguments

- object:

  For the default method, a numeric vector with the sub-sample to fit,
  already sliced to the episode of interest. For the `radf_obj` method,
  the `radf_obj` on which `ds` was computed.

- ...:

  Further arguments passed to methods.

- sig_lvl:

  Confidence level of the interval on the 0 to 100 scale used throughout
  the package (default `95`). Any value in `[50, 100)` is allowed.

- type:

  `"normal"` (default) for the normal-t interval, or `"cauchy"` for the
  fixed-root Cauchy interval of Phillips & Magdalinos.

- intercept:

  logical. Whether the regression has an intercept (default `FALSE`).
  Use `TRUE` when the episode may have a drift, as Guo, Sun &
  Wang (2019) recommend. It works with `type = "normal"` only.

- ds:

  (`radf_obj` method only) A
  [`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  result computed on `object`. Root inference on a very short episode is
  statistically meaningless. Set `min_duration` in that
  [`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  call to exclude episodes that are too short for reliable root
  inference, because this method does not decide what counts as too
  short.

## Value

The default method returns a `rootstamp_est` object, which is a list
with `rho`, `mu` (the intercept, 0 without one), `se`, `t_stat`, `n`,
`rho_ci`, `doubling_time` and `doubling_time_ci` and has its own
[`print()`](https://rdrr.io/r/base/print.html) method.

The `radf_obj` method returns a `rootstamp_episodes` object, which is a
named list with one element for each series in `ds`. Each element is a
data frame with one row for each datestamped episode and the columns
`Start`, `End`, `rho`, `rho_lower`, `rho_upper`, `doubling_time`,
`doubling_time_lower` and `doubling_time_upper`. The object has its own
[`print()`](https://rdrr.io/r/base/print.html) method. The panel
sieve-bootstrap case has a `ds` entry named `"panel"` that corresponds
to no single series, and it is dropped with a warning.

## Details

The t-statistic for \\\hat\rho\\ from this regression is asymptotically
**standard normal** under i.i.d. errors when the episode has no drift
(Guo, Sun & Wang 2019, Section 2). An ordinary-looking Wald interval,
\\\hat\rho \pm z\_{\alpha/2}\cdot se(\hat\rho)\\, is therefore
asymptotically valid here even though \\\hat\rho \> 1\\. The interval
has the same form as a classical normal-theory interval, but the
justification is different: it rests on the limit theory for a
moderately explosive root and not on the classical stationary theorem.

`type = "cauchy"` instead uses the fixed-root result of Phillips &
Magdalinos (2007, their eq. 27, which restates White 1958). For an
explosive root that does not drift,
\\\frac{\rho^n}{\rho^2-1}(\hat\rho-\rho)\\ converges to a standard
Cauchy variate. We replace the unknown \\\rho\\ in the normalization
with \\\hat\rho\\, as is usual for this kind of self-normalized pivot,
and obtain \\\hat\rho \pm q\_{\alpha/2}\cdot
(\hat\rho^2-1)/\hat\rho^n\\, where \\q\_{\alpha/2}\\ is a
standard-Cauchy quantile. This interval assumes a *fixed* explosive
root, with no drift and no unknown localizing rate. The default
`"normal"` type also covers a root that approaches one as the sample
grows, but it needs the absence of a drift too.

There are two methods, for two different starting points:

- **Default**: `object` is a numeric vector, the sub-sample to fit. It
  can be an episode that you sliced out by hand or by position from a
  [`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  result (`y[from:to]`). The method fits the sub-sample once and returns
  one confidence interval.

- **`radf_obj`**: `object` is the `radf_obj` on which a
  [`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  result `ds` was computed. The method runs the default method once for
  each datestamped episode of each series and slices the data of
  `object` itself, so no manual loop is needed.

## Note

Neither method returns the `radf_obj` class. Even the `radf_obj` method,
which dispatches on that class for its *input*, returns its own
`rootstamp_episodes` class. `rootstamp()` therefore does not work with
[`summary()`](https://rdrr.io/r/base/summary.html), `\link{datestamp}`,
`tidy` and `autoplot`. See
[`vignette("naming-and-analysis", package = "exuber")`](https://kvasilopoulos.github.io/exuber/articles/naming-and-analysis.md)
for which functions fit that pipeline and which do not.

## Settings of the authors

Guo, Sun & Wang recommend the t-statistic from a regression *with* an
intercept, \\y_t = \mu + \rho y\_{t-1} + \epsilon_t\\, which is normal
with or without a drift. Set `intercept = TRUE` for it. The default
omits the intercept because the series then grows by a constant factor,
which is what the doubling time measures. The cost is a wrong size when
the episode has a drift. In their simulations (100 observations, 5%
level) the test without an intercept rejects the true root in 5% of
samples with no drift and in 28% to 97% of samples with one. The test
with an intercept rejects it in 5% to 6% of them. With an intercept the
doubling time is that of the distance of the series from its fixed point
\\\mu/(1-\rho)\\. For serially correlated errors the authors use a
long-run variance and Student's t quantiles, and this is not available.

The authors end the sample at the highest point of the episode. The
`radf_obj` method uses all dates from `Start` to `End`, and `End` is the
first date back below the critical value. After an abrupt crash it is
the crash itself, which lowers \\\hat\rho\\. For the authors' choice,
pass the observations from `Start` to `Peak` to the default method.
`type = "cauchy"` gives the interval of Phillips & Magdalinos (2007).

## Status

**\[experimental\]**

## References

Guo, G., Sun, Y., & Wang, S. (2019). Testing for moderate explosiveness.
The Econometrics Journal, 22(3), 279-303.

Phillips, P. C. B., & Magdalinos, T. (2007). Limit theory for moderate
deviations from a unit root. Journal of Econometrics, 136(1), 115-130.

## See also

Other dating:
[`dating_hls()`](https://kvasilopoulos.github.io/exuber/reference/dating_hls.md),
[`dating_hlw()`](https://kvasilopoulos.github.io/exuber/reference/dating_hlw.md),
[`dating_knp()`](https://kvasilopoulos.github.io/exuber/reference/dating_knp.md),
[`dating_pdc()`](https://kvasilopoulos.github.io/exuber/reference/dating_pdc.md),
[`radf_recovery()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md)

## Examples

``` r
# The martingale-to-explosive process of sim_psy1(), explosive through the sample end
y <- sim_psy1(n = 100, te = 60, tf = 100, seed = 2026)

r <- radf(y, minw = 20)
cv <- radf_mc_cv(length(y), minw = 20, nrep = 300, seed = 4)
ds <- datestamp(r, cv = cv, min_duration = 3)

# default method: one episode, sliced by hand
ep <- y[ds[["series1"]]$Start[1]:ds[["series1"]]$End[1]]
fit <- rootstamp(ep) # recovers the DGP's explosive AR coefficient
fit
#> 
#> ── rootstamp (n = 22, sig_lvl = 95%, type = normal) ────────────────────────────
#> 
#>     rho        se  t_stat  rho_lower  rho_upper  doubling_time  dt_lower
#>   1.059  0.005279   11.17      1.049      1.069           12.1     10.34
#>   dt_upper
#>       14.6
#> 
rootstamp(ep, type = "cauchy")
#> 
#> ── rootstamp (n = 22, sig_lvl = 95%, type = cauchy) ────────────────────────────
#> 
#>     rho        se  t_stat  rho_lower  rho_upper  doubling_time  dt_lower
#>   1.059  0.005279   11.17     0.6216      1.496           12.1      1.72
#>   dt_upper
#>     -1.458
#> 

# Plot the episode with the fitted explosive-root path overlaid
autoplot(fit)



# radf_obj method: every datestamped episode at once
res_all <- rootstamp(r, ds)
res_all
#> 
#> ── rootstamp (sig_lvl = 95%, type = normal) ────────────────────────────────────
#> 
#> series1 :
#>   Start End   rho rho_lower rho_upper doubling_time doubling_time_lower
#> 1    78 100 1.059     1.049     1.069          12.1               10.34
#>   doubling_time_upper
#> 1                14.6
#> 
#> 

# Plot the estimated rho (with its CI) for every episode
autoplot(res_all)
```
