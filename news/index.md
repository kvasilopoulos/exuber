# Changelog

## exuber (development version)

- `sim_div(log = TRUE)` now returns the exponential of the simulated log
  dividends, and the price computed from it. It used the log dividends
  as if they were dividends. The default variance of the shocks is now
  0.016, the value in West (1988, p. 53), where it was 0.16 by mistake.
  With 0.16 dividends grow faster than the default `r = 0.05`, so every
  price was negative. The first dividend is now 1.3 times one period of
  drift. The function stops with an error when `r` is not above the
  growth rate, because the price is then infinite. Results with
  `log = FALSE` do not change.
- [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  no longer loses precision when the level of the series is large
  against its changes, such as a price index in the millions. Adding 1e7
  to a random walk of 200 observations used to move the statistics by up
  to about 0.01 with zero to two lags, and now moves them by less than
  1e-7. For other series only the last digits change.
- With `options(exuber.global_seed)` set, a function that calls other
  simulations now sets the seed once, when it starts. Each nested call
  used to reset the generator to the global seed, so the calls drew the
  same numbers. `sim_coexplosive(phi_x = 1, phi_z = 1, sigma_y = 0)`
  returned `y` equal to `2 * x`, because its two series `x` and `z` were
  the same path. With the global seed set,
  [`sim_coexplosive()`](https://kvasilopoulos.github.io/exuber/reference/sim_coexplosive.md)
  with `phi_z` other than 0 now gives different series.
  [`sim_common()`](https://kvasilopoulos.github.io/exuber/reference/sim_common.md)
  gives the same ones as before.
- [`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md),
  [`radf_sbz_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_cv.md),
  [`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md),
  [`radf_kp()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md),
  `dating_pdc(type = "wls")` and `monitor_cusum(type = "kernel")` now
  stop with an error when the kernel estimate of the variance is 0 at
  some date. That happens when the series does not change over a whole
  kernel window, such as a run of unchanged prices, and the statistics
  would divide by zero. On 131 observations with 12 equal values in the
  middle and the uniform kernel,
  [`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md)
  returned `NaN` for `adf` and `-Inf` for the last `bsadf` values, and
  [`radf_kp()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md)
  read the `NaN` of the purged series as padding and used only the first
  62 observations. `monitor_cusum(type = "kernel")` returned `NaN` for
  every date after such a run, with either kernel, so it could not raise
  an alarm there.
- [`radf_common_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md)
  now builds the critical values of the `bsadf` sequence as Phillips,
  Shi & Yu (2015, eq. 7-8) and
  [`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
  do: the value at each date is that of the SADF statistic for the
  observations up to that date. It used the GSADF statistic of those
  observations, which is larger by about 0.35 at the 95% level for 5
  series and 0.24 for 20, so
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  found fewer episodes. On panels of 5 independent random walks of 100
  observations, 5.3% now have a run of `psy_ds(n)` dates above the 95%
  values, against 1.7% before, and 2.4% against 0.9% when the GSADF
  statistic must also reject, as
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  requires by default
  (`docs/replication/multivariate/radf_common_bsadf_cv.R`). Dates found
  with these critical values can change.
- [`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md)
  now scales `supBZ` with the ratio of the critical values at the level
  of the test, as Harvey, Leybourne & Zu (2019, Section 2.3) do. It used
  the ratio at the 0.05 level for all three levels. `U` and `p_U` are
  now matrices with one column for each level, like `U_cv`, and
  [`print()`](https://rdrr.io/r/base/print.html) has an argument
  `sig_lvl` (default 95). Results at the 0.05 level do not change. On
  random walks of 150 observations the ratio averages 0.512, 0.575 and
  0.671 at the 0.10, 0.05 and 0.01 levels, and the union rejects 8.1%,
  3.6% and 0.5% of 1000 of them.
- [`radf_kp()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md)
  has a new argument `intercept`. With `intercept = FALSE` the window
  regressions on the purged series have no intercept, which is the
  second statistic of Harvey, Leybourne, Taylor & Zu (2024). The default
  is still `intercept = TRUE`, so results do not change. The new
  [`radf_kp_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_cv.md)
  gives the critical values of either version, and the new
  [`radf_kp_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp_union.md)
  computes the union-of-rejections test of the paper, which the authors
  recommend because neither version dominates the other in power. Its
  critical values come from purged random walks, as in Table I of the
  paper, and reproduce that table: at the 0.05 level they are 3.801 and
  3.616 for 200 and 400 observations, against 3.804 and 3.598. On the
  eight volatility paths of the paper the union rejects between 5.4% and
  6.2% of 1000 random walks of 200 observations at the 5% level.
- [`monitor_lbi()`](https://kvasilopoulos.github.io/exuber/reference/monitor_lbi.md)
  has a new argument `drift` for a series with a linear trend. With
  `drift = TRUE` the detector cumulates the recursive residuals of the
  first differences, each difference minus the mean of all earlier ones,
  as Breitung & Diegel propose in Section 4.1 of their 2024 working
  paper. The boundary does not change. In 5,000 random walks of 200
  observations with a training window of 100, 4.1% raise a false alarm
  at the 5% level whatever their drift, while the default raises one for
  19.8% of walks with a drift of 0.1 and 47.9% with a drift of 0.2. The
  alarm comes later: in the first 20 periods of a bubble 7.1% of series
  have one, against 13.1%. The default is still `drift = FALSE`, so
  results do not change.
- [`monitor_cusum()`](https://kvasilopoulos.github.io/exuber/reference/monitor_cusum.md)
  has a new argument `drift` for a series whose null model is a random
  walk with drift. With `drift = TRUE` the statistic cumulates the
  recursive residuals of the first differences and divides by their
  standard deviation around the mean, as Homm & Breitung (2012) propose,
  and `boundary = "finite"` uses the constants of part ii of their
  Table 8. A linear trend then leaves the statistic unchanged. With 50
  training and 150 monitoring periods and the finite constants at the 5%
  level, 5.3% of random walks raise a false alarm whatever their drift,
  while the default statistic raises one for 29.0% of walks with a drift
  of 0.1 and 95.7% with a drift of 0.3. The default is `drift = FALSE`,
  so results do not change. The option is available for
  `type = "standard"` only.
- When the precomputed store cannot supply the default critical values,
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  and the other functions that take `cv` now simulate them and say so in
  a message. This happens without network access, for n above 4000, for
  lags above 4, and for a combination the store lacks. These calls used
  to stop with an error. The simulation is the one the store uses,
  `radf_mc_cv(n, nrep = 2000, lag = lag)`, with a fixed seed, so the
  values are the same in every session and the random-number stream of
  the caller is left unchanged. The result is kept for the rest of the R
  session. The time grows with the square of n. At n = 2000 the
  simulation takes about 4 minutes on the 2 threads that a
  non-interactive session uses and about 1 minute on 16 threads, and at
  n = 4000 about four times as long.
- Defaults that depart from the paper are now announced. Where a
  published procedure has poor size, the default is a version that we
  measured to be better, the help page gives the reason with the numbers
  under “Differences from the paper”, and a note appears the first time
  the function runs in an R session. New arguments give the published
  version. The defaults of these functions are unchanged.
  - [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
    and
    [`radf_sb_distr()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
    have `extra_lag = 1` and `center = TRUE`: the bootstrap has one lag
    more than the test, and each resample of residuals is centered.
    `extra_lag = 0, center = FALSE` is Appendix B of Pavlidis et
    al. (2016). With `drift = FALSE` the bootstrap series also leave out
    the drift of the data, as in Pedersen & Schütte (2020).
  - [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
    has `require_rejection = TRUE`: a series is dated only when its
    overall statistic rejects the null hypothesis.
    `require_rejection = FALSE, min_duration = psy_ds(n)` dates every
    run of at least `log(n)` periods above the critical values, as
    Phillips, Shi & Yu (2015) do.
- [`rootstamp()`](https://kvasilopoulos.github.io/exuber/reference/rootstamp.md)
  has a new argument `intercept`. With `intercept = TRUE` the regression
  has an intercept, as Guo, Sun & Wang (2019) recommend, and the
  interval keeps its level when the episode has a drift. In a rerun of
  their Table 1 (100 observations, 5% level), the test of the true root
  rejects in 5.3% to 5.7% of samples with an intercept, and without one
  in 5.5% of samples with no drift and up to 97.1% with a drift of one.
  The default is still `intercept = FALSE`, so results do not change.
  The result has a new element `mu`, the fitted intercept.
  `type = "cauchy"` needs `intercept = FALSE`.
- [`monitor_lbi()`](https://kvasilopoulos.github.io/exuber/reference/monitor_lbi.md)
  now uses the rule of Breitung & Diegel (2025) for real-time monitoring
  (their Section 4.2) by default: weights with `c_bar = 2.1` and a
  boundary proportional to the weights. The default used to be flat
  weights with a constant boundary, which is still available with
  `c_bar = 0`. With a bubble that starts 30 periods into the monitoring
  window, 13.1% of series have an alarm in its first 20 periods, against
  8.7% before, and the share of false alarms is about the same (4.2% and
  4.7%). A new argument `boundary` selects `"weighted"` or `"constant"`.
  A call with another positive `c_bar` now needs
  `boundary = "constant"`. The authors publish the critical value of the
  weighted boundary at the 5% level only, and we simulated those of the
  other levels.
- `datestamp(option = "svadf")` now uses the coefficient statistic of
  Sarkar & Wells (2026), for which they set the thresholds. It used to
  compare the t-statistic `badf` with them. The search for the collapse
  starts `log(n)` periods after the origination, as in the paper. The
  lags of
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  no longer enter the statistic. The default `min_duration` of this
  option is now `psy_ds(n)`, about `log(n)` periods, instead of 0,
  because without a minimum duration 38% of random walks of 100
  observations get an episode, against 12% with it. Use
  `min_duration = 0` to see shorter episodes. The dates can change: at
  the same minimum duration the new statistic finds a few more weak
  bubbles, and it also dates more random walks by chance (12% against 8%
  at n = 100).
- `monitor(boundary = "fluc")` now applies the rule of Homm & Breitung
  (2012). An alarm is raised when the statistic exceeds
  `sqrt(b + log(t / T*))`, where `b` is the constant of their Table 7,
  and the statistic is the ADF t-statistic without an intercept, for
  which the table was made. The function used to compare `badf` with `b`
  itself, so it almost never raised an alarm. The returned `stat` and
  `boundary` now cover the monitoring period only.
- The help page and the note of
  [`radf_recovery()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md)
  now say when to set `min_duration`. For a collapse that lasts several
  periods `psy_ds(n)` gives a more accurate crisis date. A sudden crash
  needs the default of 0: in simulated series of 200 observations
  `psy_ds(n)` dates 5% of such crashes, against 88%.
- The replication loops of
  [`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md),
  [`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md),
  [`radf_wb_ps_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md),
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  and their `_distr()` versions run in C++ (exubercore 0.4.0) on
  `getOption("exuber.ncores")` threads. At n = 100 with 2000
  replications on 8 threads,
  [`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
  takes 0.15 s instead of 2.1 s,
  [`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md)
  0.17 s instead of 2.0 s,
  [`radf_wb_ps_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md)
  with one lag 1.1 s instead of 5.8 s, and
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  on three series 3.2 s instead of 16.5 s. Each replication draws from
  its own random-number stream, so a seed gives the same result on any
  number of threads. pyexuber runs the same loops, and given the same
  exubercore seed the two packages return the same numbers. The draws
  differ from those of the R loops, so seeded results from these
  functions change. The distributions do not: we compared each with the
  R loop it replaces by a Kolmogorov–Smirnov test. `exuber.parallel` no
  longer affects these functions.
- [`radf_tt_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md),
  [`radf_sign_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_cv.md)
  and
  [`radf_sign_dm_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md)
  run their replications in C++ (exubercore 0.5.0’s `radf_gls_mc()`) on
  `getOption("exuber.ncores")` threads, and
  [`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md),
  [`radf_sign()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md)
  and
  [`radf_sign_dm()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm.md)
  compute the statistic with exubercore’s `radf_gls()`, which agrees
  with the R version to 4e-12. The R code built the full grid of window
  starts and ends as n x n matrices for every replication. With 2000
  replications on 8 threads,
  [`radf_sign_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_cv.md)
  at n = 800 takes 4.2 s instead of 5.8 minutes and
  [`radf_tt_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md)
  5.1 s instead of 2.9 minutes, and at n = 100 both take 0.1 s instead
  of about 3 s. Seeded critical values change; against the R loops the
  distributions pass a Kolmogorov–Smirnov test.
- [`radf_sbz_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_cv.md),
  [`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md),
  [`radf_common_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md),
  [`quantile_test()`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md)
  and the asymptotic boundary of
  [`monitor_quantile()`](https://kvasilopoulos.github.io/exuber/reference/monitor_quantile.md)
  run their simulations in C++ (exubercore 0.6.0) on
  `getOption("exuber.ncores")` threads, and
  [`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md)
  computes its WLS statistic with exubercore’s `radf_wls()`, which
  agrees with the R version to 1e-14. At n = 400 with the default
  settings on 8 threads,
  [`radf_sbz_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_cv.md)
  takes 0.9 s instead of 7.5 s,
  [`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md)
  0.7 s instead of 8.5 s,
  [`radf_common_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md)
  0.7 s instead of 3.5 s and
  [`quantile_test()`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md)
  0.01 s instead of 1 s. 500 replications of the QPSY boundary take 0.1
  s instead of 18 to 24 s. Seeded results of these functions change.
  Against the R code they replace, the distributions pass a
  Kolmogorov–Smirnov test
  (`docs/replication/core-workflow/radf_sim_cpp_validation.R`).
- [`monitor_quantile()`](https://kvasilopoulos.github.io/exuber/reference/monitor_quantile.md)
  and
  [`quantile_test()`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md)
  compute their quantile-regression statistic in C++ (exubercore 0.7.0’s
  `quantile_stat_path()`), and the bootstrap boundary of
  [`monitor_quantile()`](https://kvasilopoulos.github.io/exuber/reference/monitor_quantile.md)
  runs its replicates there (`quantile_boundary_boot()`), on
  `getOption("exuber.ncores")` threads. Each window’s fit is an exact
  linear quantile regression. It reached the minimum check loss on all
  of about 111,000 windows of bootstrap resamples and rounded series,
  and it gives the statistic of `quantreg::rq.fit(method = "br")` to
  1e-13 wherever the solution is unique. With tied values the solution
  can have several optima (quantreg then warns that it may be
  nonunique), and the two can pick different ones. On series rounded to
  one decimal this happened in under 1% of windows. In medians on 8
  threads, against the R code on 8 workers,
  `monitor_quantile(type = "qpsy")` at n = 400 takes 0.33 s instead of
  34 s, and 499 bootstrap replicates of QPWY at n = 100 take 0.10 s
  instead of 4.2 s. Seeded bootstrap boundaries change. The validation
  scripts of the quantile monitors, which took up to 23 hours on 13
  worker processes, now run in minutes, and their rerun is in
  `docs/alternative-paradigms.md`.
- Nothing in the package runs on worker processes any more, so the
  options `exuber.parallel` and `exuber.show_progress` no longer exist,
  and doFuture, foreach, future and progressr are no longer
  dependencies. quantreg moves to Suggests, because only the tests use
  it. `getOption("exuber.ncores")` sets the number of C++ threads.
- exuber vendors exubercore 0.7.0. With lags,
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  inverts the cross-product matrix of each first window with a Cholesky
  factorisation written in C++ and no longer calls LAPACK, so the C++
  replication loops do not depend on the LAPACK build being safe to call
  from several threads. Statistics agree with the previous version to
  2e-13. The C++ code also keeps every floating-point operation
  separately rounded. On a Linux system whose compiler targets x86-64-v3
  by default (such as Ubuntu 26.04’s amd64v3 variant), GCC would
  otherwise fuse some multiply-adds and not others, and the last digit
  of a seeded critical value could change with
  `getOption("exuber.ncores")`.
- [`radf_recovery_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery_cv.md)
  runs the Monte Carlo loop of
  [`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md).
  Its help used to say that the reverse-regression statistic has a
  different null distribution from the forward one. It has the same one:
  under the null a reversed random walk is a random walk plus a
  constant, and the intercept of every window regression removes the
  constant, so the two statistics agree to 1e-12 path by path. The
  5000-replication comparison behind the old claim was within simulation
  noise. Seeded results change, and so do the validation numbers in
  [`?radf_recovery`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md),
  which were rerun.
- [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  and
  [`radf_sb_distr()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  again include the intercept of the sieve regression in the bootstrap
  process, as Appendix B of Pavlidis et al. (2016) does and every
  release before 2.0.0 did. Version 2.0.0 left it out, which made the
  panel test oversized. The intercept carries the drift of the data into
  the bootstrap paths, and the drift is a nuisance parameter that the
  bootstrap has to reproduce: the null restricts only the autoregressive
  root, and the statistic of
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  is computed on data with that drift. Without it, the panel GSADF test
  at the 5% level rejected 10%, 17% and 24% of panels of 2, 5 and 10
  driftless random walks (n = 100), and 41%, 69% and 92% of the same
  panels with a drift of 0.2 per period. With the intercept the
  rejection rate is between 4.0% and 5.0% in all six cases. The trend
  test added in 2.0.0, which required a drift to leave the bootstrap
  distribution unchanged, checked the wrong property and is replaced by
  one that requires the drift to carry through.
- The lag chosen with `type = "aic"` or `type = "bic"` in
  [`radf_wb_ps_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md),
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  and the bootstrap boundary of
  [`monitor()`](https://kvasilopoulos.github.io/exuber/reference/monitor.md)
  no longer depends on the units of the series. Each candidate lag used
  to be fitted on its own sample, one observation shorter per lag, and
  the criteria compared fits of different lengths. For 60 random walks
  of 120 observations and a maximum of 8 lags, BIC chose lag 8 every
  time once the series were multiplied by 1000, and lag 0 every time
  once they were divided by 1000. Every lag is now fitted on the last
  `n - 1 - max_lag` observations, and BIC chooses lag 0 for 58 of the 60
  walks in all three units. Selected lags, and with them the critical
  values, can change.
- [`radf_kp()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md)
  uses the bandwidth `h` that the user gives it. An operator-precedence
  slip multiplied a user-supplied `h` by T^(-0.25), so at n = 400 a
  bandwidth of 0.05 became 0.011. The default bandwidth, 0.1 T^(-0.25),
  was not affected.
- [`sim_psy1()`](https://kvasilopoulos.github.io/exuber/reference/sim_psy1.md)
  and
  [`sim_psy2()`](https://kvasilopoulos.github.io/exuber/reference/sim_psy2.md)
  round the bubble dates down to whole observations, as their help pages
  define them (`te = [T r_e]`). The collapse used to happen only at
  `t == tf + 1`, so a fractional end date gave no collapse, and after
  its peak the series went on as a random walk. With the default dates
  this affected 95% of sample sizes from 50 to 400 for
  [`sim_psy1()`](https://kvasilopoulos.github.io/exuber/reference/sim_psy1.md)
  and 90% for
  [`sim_psy2()`](https://kvasilopoulos.github.io/exuber/reference/sim_psy2.md).
  For example, the bubble of `sim_psy1(150)` ended at 82.5 and never
  collapsed.
  [`sim_common()`](https://kvasilopoulos.github.io/exuber/reference/sim_common.md)
  and
  [`sim_coexplosive()`](https://kvasilopoulos.github.io/exuber/reference/sim_coexplosive.md)
  call
  [`sim_psy1()`](https://kvasilopoulos.github.io/exuber/reference/sim_psy1.md)
  and are fixed with it. Seeded series change when a date is fractional.
  With whole-number dates, such as the defaults at n = 100 and 200, they
  do not.
- `monitor_cusum(type = "kernel")` now estimates the spot variance as
  Astill et al. (2023) do. The kernel gives no weight to the current
  difference (their Assumption 3), and the bandwidth is chosen at each
  date by cross-validation over the last `h` differences (their eq. 9,
  with `h = 20` as they recommend). It used to be fixed at `h = 20` and
  to include the current difference. On the simulation design of the
  paper (219 training periods, `b_alpha = 0.177`, 2,000 random walks)
  the false-alarm rate by the 22nd monitoring period is now 9.2%, where
  the authors report 10%. The old estimator gave 6.4%, and 2.1% when the
  volatility falls. Detection is the same or slightly higher. The
  training window must now have at least `2 * h` observations, and the
  function stops with an error otherwise. With a shorter window, values
  that are not estimates would enter the statistic and make it depend on
  the units of the data.
- [`sim_blan()`](https://kvasilopoulos.github.io/exuber/reference/sim_blan.md)
  stops with an error when `sigma` or `b0` is not positive. With
  `sigma = 0` the Blanchard process never returned: after a collapse the
  bubble is 0, and the function draws again until the value is positive,
  which zero noise cannot give. With `b0` at or below 0 it failed with
  an unclear error.
- [`dating_hlw()`](https://kvasilopoulos.github.io/exuber/reference/dating_hlw.md)
  passes on errors from
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md).
  It used to catch every error and warning and report no bubbles, so
  critical values that do not fit the data, such as
  `radf_mc_cv(100, minw = 30)` with the default minimum window, gave an
  empty table and no message. A series that does not reject the null
  hypothesis still gets an empty table.
- [`calc_pvalue()`](https://kvasilopoulos.github.io/exuber/reference/calc_pvalue.md)
  builds its default null distribution with the lag of the
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  result. It used to simulate it without lags, so a lagged statistic was
  read against the wrong distribution. At n = 100 with `minw = 19` and
  four lags, the 95% GSADF value is 2.94 with the lags and 1.96 without,
  and in 1000 random walks the test rejected 23.6% at the 5% level. It
  now rejects 4.6%.
  [`calc_pvalue()`](https://kvasilopoulos.github.io/exuber/reference/calc_pvalue.md)
  also checks that `distr` has the sample size and minimum window of
  `x`, as [`summary()`](https://rdrr.io/r/base/summary.html) does.
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html),
  [`tidy_join()`](https://kvasilopoulos.github.io/exuber/reference/tidy_join.md),
  [`augment_join()`](https://kvasilopoulos.github.io/exuber/reference/augment_join.md)
  and
  [`calc_pvalue()`](https://kvasilopoulos.github.io/exuber/reference/calc_pvalue.md)
  now warn when Monte Carlo or Phillips & Shi (2020) bootstrap critical
  values were simulated with a different lag from the statistics.
  Before, only the sieve bootstrap of
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  was checked. The wild bootstrap of
  [`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md)
  has no lags, and Harvey et al. (2016) pair it with a lagged statistic,
  so it is not checked.
- [`radf_wb_ps_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md)
  and
  [`radf_wb_ps_distr()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md)
  now follow the bootstrap of Phillips & Shi (2020) in four places where
  they did not.
  - The bootstrap statistics are computed with `adflag` lags, as Step 3
    of the paper and `radf(lag = adflag)` on the data are. They used to
    be computed without lags whatever `adflag` was, so with
    autocorrelated differences the critical values were far too high.
    For an AR(1) in differences with coefficient 0.6 (n = 201), the 95%
    GSADF critical value was 5.49 against 3.21 with the lags. The
    `badf_cv` and `bsadf_cv` sequences are now `adflag` periods shorter,
    the same length as those of `radf(lag = adflag)`, and the result
    records the lag.
  - Every period of a bootstrap series is drawn. The last change used to
    be left at zero, so every bootstrap path ended flat.
  - With `tb`, the residuals are drawn from the fit to the whole sample,
    as Step 2 says, and no longer from its first `tb - 1 - adflag`
    residuals only.
  - `type = "aic"` and `type = "bic"` work when the selected lag is
    below `adflag`. They used to stop with “non-conformable arguments”.

## exuber 2.0.0

CRAN release: 2026-12-18

This release adds tests, dating procedures and monitoring procedures
from the recent literature on explosive time series. We checked each one
against a published number, either by a formula-exact check, a table
lookup or a direct Monte Carlo reproduction of a theorem in the source
paper. The replication record on the package website
(<https://exuber.kvasilopoulos.com/replication>) lists what was checked
and how.

#### Critical values

- Default critical values now come from a shared precomputed store and
  no longer from the bundled `radf_crit` dataset. The store covers lags
  0 to 4 and every `n` from the smallest the PSY window allows up to
  4000, with 2000 replications each. When you call
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  or
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  on a
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  result, the one `(n, lag)` table it needs is fetched on first use and
  cached on disk (`tools::R_user_dir("exuber", "cache")`). A lagged
  specification therefore no longer requires you to simulate your own
  `cv`. The tables are nested, which means that every `n` of a lag is
  built from the same seeded paths. The values differ from the old
  bundled ones by Monte Carlo noise. The first use of a given `(n, lag)`
  needs network access.
  [`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
  and
  [`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md)
  remain available offline.
- `radf_crit`, the bundled lag-0 table for n \<= 600, is removed
  together with its `print.crit` method and `data-raw/sim-crit.R`. The
  simulation now lives in the sibling `exubercrit` repository.

#### Volatility-robust tests

- [`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md),
  [`radf_sbz_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_cv.md)
  and
  [`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md)
  implement the WLS/kernel-volatility SBZ test of Herwartz & Siedenburg.
  The test is split into a statistic
  ([`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md)),
  its bootstrap critical values
  ([`radf_sbz_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_cv.md),
  with full
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  support) and the union-of-rejections test against the classic `supDF`
  ([`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md)).
  The union test was the original bundled
  [`radf_sbz_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_cv.md)
  and has been renamed. See
  [`vignette("volatility-robust-radf")`](https://kvasilopoulos.github.io/exuber/articles/volatility-robust-radf.md).
- [`radf_kp()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md)
  is a kernel-purge heteroskedasticity test.
- `radf_wb_cv(..., dist_skew = TRUE)` is the skewness-corrected wild
  bootstrap of Hafner (2020).
- [`radf_sign()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md)
  and
  [`radf_sign_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_cv.md)
  implement the sign-based sGSADF of Harvey, Leybourne & Zu (2020),
  which is invariant to volatility and needs no bootstrap.
- [`ssu_test()`](https://kvasilopoulos.github.io/exuber/reference/ssu_test.md)
  implements the stochastic explosive-coefficient tests of Kurozumi &
  Nishi (2025): SSU, and GSSU (`type = "gssu"`, the double recursion
  over window starts). With `union = TRUE` it adds the union of
  rejections of the paper (UR/GUR) with SADF/GSADF. All critical values
  come from Table I of the paper.
- [`cusum_test()`](https://kvasilopoulos.github.io/exuber/reference/cusum_test.md)
  implements the retrospective CUSUM tests of Kurozumi & Nishi (2025)
  (`"cs"`, `"gcs"`) and the two-sided CUSUM-of-squares tests (`"cssq"`,
  `"gcssq"`).
- `datestamp(..., option = "svadf")` implements the SV-ADF
  asymmetric-threshold dating of Sarkar & Wells (2026). We added it as
  an option of
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  and not as a separate `radf_svadf()` function. The paper is published
  in *Frontiers of Mathematical Finance* (2026), but the asymptotic
  theory it relies on is in a companion paper that has not been peer
  reviewed. This caveat is shown the first time the option is used in an
  R session and in the Caveats section of
  [`?datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md).
- [`radf_tt_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md),
  [`radf_sign_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_cv.md)
  and
  [`radf_sign_dm_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md)
  now all compute `badf_cv` and `bsadf_cv`, a time-varying boundary, and
  not only the three scalar critical values. The results of
  [`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md),
  [`radf_sign()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md)
  and
  [`radf_sign_dm()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm.md)
  therefore work with the full
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  pipeline, and no longer only with
  [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html). We found
  the problem first in
  [`radf_tt_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md),
  after a user reported a
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  crash on a
  [`radf_sign()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md)
  result. That report led us to check all three functions of the
  GLS-demeaned family, and the same fix applied to the other two. We
  validated each function in three ways. The last row of `badf_cv` is
  bit-identical to `adf_cv`, which is an exact identity. The empirical
  false-alarm rate is at or below the nominal 5% (`radf_tt` 3.3%,
  `radf_sign` 5.5%, `radf_sign_dm` 3.5%). The detection power on an
  identical synthetic bubble is in the same range as the 16% of the
  established
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  and
  [`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
  baseline: `radf_tt` 18%, `radf_sign` 20% and `radf_sign_dm` 8%. The
  lower power of `radf_sign_dm` is an expected property of the
  sign-based tests, which pay for their invariance to
  heteroskedasticity, and it is not a validation concern. See
  [`vignette("naming-and-analysis")`](https://kvasilopoulos.github.io/exuber/articles/naming-and-analysis.md).

#### Dating and root inference

- [`dating_pdc()`](https://kvasilopoulos.github.io/exuber/reference/dating_pdc.md)
  implements the PDC/KS sequential sample-splitting dating.
  `type = "wls"` adds the correction of Kurozumi & Skrobotov (2023) for
  time-varying volatility.
- [`radf_recovery()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md)
  and
  [`radf_recovery_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery_cv.md)
  implement the reverse-regression dating of crisis origination and
  recovery of Phillips & Shi (2014). A series is dated only when the
  GSADF statistic of the reversed series rejects, which keeps the
  false-detection rate under a random walk at the nominal level (the
  date-by-date boundary alone is crossed by 29% of random walks at n =
  100). `min_duration` sets the minimum duration of Phillips & Shi’s eq.
  5-6. With the default `min_duration = 0` the crisis origination date
  `f_c` is biased late by short noise runs, which is flagged the first
  time the function is called in an R session and in
  [`?radf_recovery`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md);
  `min_duration = psy_ds(n)` removes most of that bias.
- [`dating_hls()`](https://kvasilopoulos.github.io/exuber/reference/dating_hls.md)
  implements the SSR/BIC single-bubble dating of Harvey, Leybourne &
  Sollis (2017).
- [`dating_hlw()`](https://kvasilopoulos.github.io/exuber/reference/dating_hlw.md)
  implements the two-step SSR/BIC multi-bubble wrapper of Harvey,
  Leybourne & Whitehouse (2020), including the run-joining rule of the
  paper for fragmented step-1 detections (`join = 3`; `0` disables it).
- [`dating_knp()`](https://kvasilopoulos.github.io/exuber/reference/dating_knp.md)
  implements the bias-corrected dating of Kejriwal, Nguyen & Perron
  (2025). The `breaks` argument dates several bubbles at once with the
  dynamic programme of the paper, which finds the exact global minimizer
  in `O(breaks * n^2)`.

#### Real-time monitoring

- [`monitor()`](https://kvasilopoulos.github.io/exuber/reference/monitor.md)
  implements the training and monitoring procedure of Phillips &
  Shi (2020) (Family A). It adds the closed-form `SADF` and `GSADF_s0`
  boundaries of Kurozumi (2020) and the FLUC boundary of Homm & Breitung
  (2012).
- [`monitor_cusum()`](https://kvasilopoulos.github.io/exuber/reference/monitor_cusum.md)
  implements the CUSUM monitoring of Homm & Breitung (2012). It adds the
  volatility-robust CUSUMV kernel variant of Astill et al. (2023) and
  the finite-sample boundary of Homm & Breitung.
- [`lbi_test()`](https://kvasilopoulos.github.io/exuber/reference/lbi_test.md)
  and
  [`monitor_lbi()`](https://kvasilopoulos.github.io/exuber/reference/monitor_lbi.md)
  implement the static LBI test of Breitung & Diegel (2025) and its
  sequential mCUSUM/wCUSUM extension.

#### Multivariate and panel tests

- [`radf_common()`](https://kvasilopoulos.github.io/exuber/reference/radf_common.md)
  and
  [`radf_common_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md)
  implement the common-bubble detection of Chen, Phillips & Shi (PCA
  followed by PSY).
- [`cobubble_test()`](https://kvasilopoulos.github.io/exuber/reference/cobubble_test.md)
  implements the co-explosivity test of Evripidou, Harvey, Leybourne &
  Sollis (2022).
- [`contagion_reg()`](https://kvasilopoulos.github.io/exuber/reference/contagion_reg.md)
  implements the bubble contagion regression of Greenaway-McGrevy &
  Phillips (2016), as a minimal subset of the paper.
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws the estimated coefficient together with the rolling AR(1)
  coefficients of the two series, with a reference line at 1.

#### Alternative paradigms

- [`quantile_test()`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md)
  implements the quantile-based global test of Wu, Shi & Wu (2025).
- [`monitor_quantile()`](https://kvasilopoulos.github.io/exuber/reference/monitor_quantile.md)
  implements the recursive quantile monitoring of Wu, Shi & Wu (2025):
  QPWY (expanding window) and QPSY (`type = "qpsy"`, supremum over
  window starts). The default boundary is the asymptotic one. It is well
  sized near the median, but away from the median it is oversized in
  small samples, and QPSY is badly oversized, with a false-alarm rate of
  20% to 47% at a nominal 5% in our checks. A caveat message at call
  time says so. `boundary = "bootstrap"` applies Algorithm 1 of the
  paper to the whole path: it resamples the centered first differences,
  cumulates them and recomputes the QPWY or QPSY path, and it takes the
  quantile of the path maxima. It follows the finite-sample distribution
  of the statistic and brings the false-alarm rate back to about 5% in
  most of our checks, at the cost of one full statistic path for each
  replicate.

#### Plotting

- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  has new default colors. The statistic is near-black, the critical
  value is a gray dashed line, and the dated episodes are shaded red for
  an explosive rise and blue for an explosive fall. Inside each episode
  the statistic is drawn in the same color wherever it is above the
  critical value, and the color switches at the crossing itself. Before
  this release a fall was shaded like a rise. The test statistic is the
  same for a series and its mirror image, so the color is now the only
  mark of the direction. `shade(highlight = FALSE)` drops the colored
  statistic and keeps the bands.
  [`scale_exuber_manual()`](https://kvasilopoulos.github.io/exuber/reference/scale_exuber_manual.md)
  and `shade(fill = , fill_negative = )` restore any other colors.
  `shade(col = , col_negative = )` set the color of the statistic above
  the critical value on its own, and follow `fill` and `fill_negative`
  when they are not set.
- [`shade_exceedance()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md)
  is a new shading option for
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).
  Passed as `shade_opt = shade_exceedance()`, it fills the area between
  the critical value and the statistic within each dated episode, in
  place of the shaded bands of
  [`shade()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md).
  It shows how far the statistic exceeds the critical value and not only
  when. `min_duration` and the rejection gate apply as they do for
  [`shade()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md).
  [`autoplot2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  draws no critical value, so it stops with an error for this option. An
  explosive rise is filled red and a fall blue (`fill`,
  `fill_negative`), as in
  [`shade()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md).
  The fill is the color of the statistic at `opacity = 0.8`. It reads as
  the same red, and the statistic and the gridlines stay visible through
  it.
- The shaded band of each episode runs between the two points where the
  statistic crosses its critical value, found by linear interpolation,
  so it starts and ends where the colored statistic does. Before, it ran
  from the first observation above the critical value to the first one
  back below, up to a period past the crossing. The colored part of the
  series in `display = "series"` and `"both"` uses the same edges. The
  fill of
  [`shade_exceedance()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md)
  meets the statistic at the same interpolated crossings, so it stays
  between the two lines. Before, its edge ran straight from the critical
  value at the last observation below to the statistic at the first one
  above, and spilled outside them. An edge stays on its observation when
  there is no crossing to find: at the start of the sample, or at the
  end of an episode still running.
- The facets of
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  share one y scale (`scales = "free_x"`), so the peaks of the statistic
  compare across series. Pass `scales = "free"` for the earlier
  behavior. Facets that show the series keep free scales, because the
  levels of the series differ.
- [`theme_exuber()`](https://kvasilopoulos.github.io/exuber/reference/scale_exuber_manual.md)
  draws horizontal gridlines only, as solid hairlines, with no panel
  border or axis ticks and smaller bold facet titles.
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  of a
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  result colors rises red and falls blue.
- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  gains a `display` argument. `display = "statistic"` (the default)
  draws the test statistic against its critical value, as before.
  `display = "series"` draws the series itself with its shaded episodes,
  and `display = "both"` draws each series above its statistic on a
  shared time axis. In the series panels the series is colored over each
  episode, red for a rise and blue for a fall.
- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  of a
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  result gains a `style` argument. `style = "range"` (the default) draws
  each episode as a range with end caps, a marker at its peak and its
  length in periods. `style = "bar"` draws plain bars, close to the
  earlier plot. `style = "heatmap"` draws one cell per date inside an
  episode, darker the further the statistic is above its critical value,
  so it shows when the evidence is strongest. `style = "original"` draws
  the plain gray bars of exuber 1.x on
  [`theme_bw()`](https://ggplot2.tidyverse.org/reference/ggtheme.html).
  For the heatmap,
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  now stores that distance in an `exceedance` attribute. An episode
  still running at the end of the sample ends in an arrow, and with
  `nonrejected = TRUE` a series without an episode keeps an empty row
  that says so.
- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  of a
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  result gained `col_peak`, the color of the marker at the `Peak` of
  each episode. The marker is drawn by default, and `col_peak = NULL`
  removes it. A panel result has no `Peak`, so there is no marker there.
  The help page now documents the arguments that `...` passes to the
  bars (`col`, `col_negative`, `col_ongoing`, `col_peak` and
  `linewidth`), where it used to say that `...` was not used.
- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  of a
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  or
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  result gains `labs`, a named list of labels passed to
  [`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html),
  such as `labs = list(title = "...", subtitle = "...", x = "Date")`. It
  adds nothing by default.
  [`theme_exuber()`](https://kvasilopoulos.github.io/exuber/reference/scale_exuber_manual.md)
  hides axis titles, so an axis title appears only when `labs` names it.
  [`theme_exuber()`](https://kvasilopoulos.github.io/exuber/reference/scale_exuber_manual.md)
  now also sets the title in bold near-black and the subtitle and
  caption in gray.
- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  of
  [`monitor()`](https://kvasilopoulos.github.io/exuber/reference/monitor.md),
  [`monitor_cusum()`](https://kvasilopoulos.github.io/exuber/reference/monitor_cusum.md),
  [`monitor_lbi()`](https://kvasilopoulos.github.io/exuber/reference/monitor_lbi.md),
  [`monitor_quantile()`](https://kvasilopoulos.github.io/exuber/reference/monitor_quantile.md)
  and
  [`ssu_test()`](https://kvasilopoulos.github.io/exuber/reference/ssu_test.md)
  draws its vertical lines again: a dotted line at the end of the
  training window and a solid line at the alarm date. They were mapped
  to a linetype the plot had no value for, so ggplot2 dropped them.
- [`autoplot2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  is deprecated in favor of `autoplot(display = "series")`. It still
  works and gives a deprecation warning, because it shipped in 1.0.0.

#### Naming

- Twelve of the functions above were named `radf_*` in earlier
  development snapshots of this unreleased version: `cobubble_test`,
  `contagion_reg`, `monitor_cusum`, `dating_hls`, `dating_hlw`,
  `dating_knp`, `lbi_test`, `monitor_lbi`, `dating_pdc`,
  `monitor_quantile`, `quantile_test` and `ssu_test`. We renamed them
  before release because none of them is a recursive-ADF-based test. We
  kept no deprecated aliases, since the old names never shipped in a
  CRAN release.
- `radf_monitor()` is renamed to
  [`monitor()`](https://kvasilopoulos.github.io/exuber/reference/monitor.md),
  through a brief intermediate `monitor_radf()` that was never released.
  It is the flagship of the real-time monitoring family, alongside
  [`monitor_cusum()`](https://kvasilopoulos.github.io/exuber/reference/monitor_cusum.md),
  [`monitor_lbi()`](https://kvasilopoulos.github.io/exuber/reference/monitor_lbi.md)
  and
  [`monitor_quantile()`](https://kvasilopoulos.github.io/exuber/reference/monitor_quantile.md).
  The name deliberately carries no `radf` or `sadf` token, so that it
  cannot be mistaken for a `radf_*()` variant despite its ADF-family
  internals. See
  [`vignette("naming-and-analysis")`](https://kvasilopoulos.github.io/exuber/articles/naming-and-analysis.md).
- [`exuber_functions()`](https://kvasilopoulos.github.io/exuber/reference/exuber_functions.md)
  is new. It is a queryable registry of the family of every exported
  function (`adf`, `test`, `dating`, `monitor`, `root`, `regression`),
  so that finding the monitoring functions is a function call and does
  not rely on a naming convention.
- [`radf_wb_cv2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  and
  [`radf_wb_distr2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  are renamed to
  [`radf_wb_ps_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md)
  and
  [`radf_wb_ps_distr()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md).
  The `2` suffix meant only that this was the second wild bootstrap
  added. The `_ps` suffix identifies the wild bootstrap of Phillips &
  Shi (2020), which fits a null AR model, resamples the residuals and
  supports a `tb` training-window boundary. It differs from
  [`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md),
  which uses the non-parametric multiplier bootstrap of Harvey et
  al. (2016). The new names match the internal naming in this file
  (`radf_wb_dgp_ps` and `radf_wb_ps`, against `radf_wb_dgp_hlst` and
  `radf_wb_hlst`) and the package-wide pattern
  `radf_<method>_<qualifier>_cv`, as in
  [`radf_sign_dm_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md).
  Unlike the renames above,
  [`radf_wb_cv2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  shipped in the 1.0.0 release (the JSS paper). For that reason
  [`radf_wb_cv2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  and
  [`radf_wb_distr2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  remain as deprecated aliases that warn and forward to the new
  functions ([`.Deprecated()`](https://rdrr.io/r/base/Deprecated.html),
  see `?exuber-deprecated`).

#### Performance

- [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  is about 25 times faster on typical sample sizes (exubercore v0.3.1).
  The recursive grid used to re-form the full residual vector for every
  window, which cost O(n^3) in total. It now keeps running
  cross-products and uses the closed-form `SSR = y'y - b'X'y`, which
  costs O(n^2). At n = 400 the time per path drops from about 140 ms to
  about 6 ms.
  [`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md),
  [`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md),
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md),
  [`monitor()`](https://kvasilopoulos.github.io/exuber/reference/monitor.md),
  [`dating_hlw()`](https://kvasilopoulos.github.io/exuber/reference/dating_hlw.md),
  [`radf_recovery()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md)
  and every other loop over
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  speed up by the same factor. The regression is now parameterized as
  `dy` on `(1, y_{t-1}, dy lags)`, which gives the same t-statistic on
  `beta - 1`. It is also more accurate than before at large `n` with
  large levels: the difference from
  [`lm()`](https://rdrr.io/r/stats/lm.html) is about 3e-11 at n = 2000,
  where the old recursion gave about 2e-8.
- Parallel runs (`options(exuber.parallel = TRUE)`) now reuse one worker
  cluster per session. Before, every call started and stopped a fresh
  [`future::multisession`](https://future.futureverse.org/reference/multisession.html),
  and the start-up time of a few seconds dominated every small
  [`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md)
  or
  [`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md)
  job. `exuber.ncores` sets the size of the cluster, and the cluster is
  stopped when the namespace unloads. `exuber.parallel` now defaults to
  [`interactive()`](https://rdrr.io/r/base/interactive.html). Scripts,
  knitr and `R CMD check` therefore run serially unless they opt in, and
  a batch job no longer pays for worker start-up or leaves worker
  connections open for a handful of replications.
- The panel statistic of
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  used `apply(bsadf, 1, mean)`. The dispatch overhead of that call grows
  with the number of rows. It was 65 times slower than the equivalent
  `rowMeans(bsadf)` at n = 100 and 289 times slower at n = 1000, and it
  was the largest single part of the runtime of
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  at every sample size we tested. We replaced it with `rowMeans(bsadf)`,
  which gives an identical result. `tests/testthat` is unchanged, with
  879 tests passing.

#### API consistency

- The package now uses one significance-level convention. Every function
  that took a `level` argument now takes `sig_lvl` on the 0 to 100 scale
  that
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  already used, where `sig_lvl = 95` means a 5% test or 95% confidence.
  The affected functions were all unreleased, so we added no shims. They
  are
  [`lbi_test()`](https://kvasilopoulos.github.io/exuber/reference/lbi_test.md)
  and
  [`monitor_lbi()`](https://kvasilopoulos.github.io/exuber/reference/monitor_lbi.md)
  (`0.95` becomes `95`, `0.975` becomes `97.5`, and so on),
  [`ssu_test()`](https://kvasilopoulos.github.io/exuber/reference/ssu_test.md),
  [`monitor()`](https://kvasilopoulos.github.io/exuber/reference/monitor.md),
  [`monitor_cusum()`](https://kvasilopoulos.github.io/exuber/reference/monitor_cusum.md),
  [`rootstamp()`](https://kvasilopoulos.github.io/exuber/reference/rootstamp.md)
  (which took a confidence level such as `0.95`),
  [`quantile_test()`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md)
  and
  [`monitor_quantile()`](https://kvasilopoulos.github.io/exuber/reference/monitor_quantile.md)
  (already on the 0 to 100 scale and only renamed), and
  [`cobubble_test()`](https://kvasilopoulos.github.io/exuber/reference/cobubble_test.md)
  (which took a size, `level = 0.05`, and now takes `sig_lvl = 95`). A
  shared `assert_sig_lvl()` makes `sig_lvl = 0.95` an immediate error
  everywhere, so it can no longer produce a wrong quantile silently.
- `monitor(adflag = )` is now `lag`, matching
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md).
  `monitor_cusum(N = )` is now `h`, matching every other
  kernel-bandwidth argument. `cobubble_test(lags = )` is now `lag_grid`,
  so that `lag` and `lags` cannot be confused. This mirrors `tau` and
  `tau_grid` in
  [`quantile_test()`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md).
- [`cobubble_test()`](https://kvasilopoulos.github.io/exuber/reference/cobubble_test.md)
  and
  [`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md)
  now return `cobubble_test_obj` and `radf_sbz_union_obj`, which have
  the `_obj` suffix that every other standalone class already carried.
- [`dating_pdc()`](https://kvasilopoulos.github.io/exuber/reference/dating_pdc.md)
  and
  [`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md)
  have their own [`print()`](https://rdrr.io/r/base/print.html) methods.
  The former fell through to `print.data.frame`, which hid its
  attributes. The latter printed as a plain `radf`.
- `scale_exuber_manual(size_values = )` is deprecated in favor of
  `linewidth_values`, because the `linewidth` aesthetic of ggplot2
  (3.4.0 and later) replaces `size` for lines. The deprecation warning
  that ggplot2 emitted from every
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  call is gone. `autoplot(include_negative = )`, deprecated since 1.0.0,
  is now forwarded to `nonrejected` and no longer ignored.
- [`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md),
  [`radf_tt_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md)
  and
  [`monitor_quantile()`](https://kvasilopoulos.github.io/exuber/reference/monitor_quantile.md)
  carry the same experimental badge as the other new methods. The note
  on every standalone function that it does not plug into `autoplot` was
  wrong, because each has had its own
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  method. The note now says so.

#### Other

- [`rootstamp()`](https://kvasilopoulos.github.io/exuber/reference/rootstamp.md)
  gives a confidence interval and a doubling time for the explosive
  root, using S3 dispatch. The default method fits a single sub-sample,
  and the `radf_obj` method runs every
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  episode at once. It consolidates three separate functions,
  `explosive_root()`, `root_ci()` and `root_ci_datestamp()`, before
  release.
- Every
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  and [`augment()`](https://generics.r-lib.org/reference/augment.html)
  method now has its own help page and no longer shares one with the
  function it plots or tidies
  ([`?autoplot.monitor_cusum_obj`](https://kvasilopoulos.github.io/exuber/reference/autoplot.monitor_cusum_obj.md),
  [`?augment.radf_obj`](https://kvasilopoulos.github.io/exuber/reference/augment.radf_obj.md)
  and so on). The pkgdown reference index is reorganized into
  subsections for each function, so that each function is listed next to
  the methods that consume its output.
- [`sim_vol_break()`](https://kvasilopoulos.github.io/exuber/reference/sim_vol_break.md)
  is new. It generates i.i.d. Gaussian innovations whose standard
  deviation shifts permanently at a chosen break fraction. This is the
  non-stationary volatility process of Cavaliere & Taylor (2007), which
  the volatility-robust tests are built for, and stationary GARCH is
  not.
  [`sim_ps1()`](https://kvasilopoulos.github.io/exuber/reference/sim_ps1.md)
  gained the same `e` argument for injecting innovations that
  [`sim_psy1()`](https://kvasilopoulos.github.io/exuber/reference/sim_psy1.md)
  already had. The `c`, `c1` and `c2` arguments of
  [`sim_psy1()`](https://kvasilopoulos.github.io/exuber/reference/sim_psy1.md)
  and
  [`sim_ps1()`](https://kvasilopoulos.github.io/exuber/reference/sim_ps1.md)
  now accept any positive scalar, as documented, so a fixed explosive
  root can be set directly (`c = 0.04, alpha = 0`).
- Examples and vignettes now demonstrate each method on the data
  generating process it targets and no longer use `sim_data` throughout.
  The volatility-robust tests
  ([`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md),
  [`radf_kp()`](https://kvasilopoulos.github.io/exuber/reference/radf_kp.md),
  [`radf_sign()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md),
  [`radf_sbz()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz.md),
  [`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md),
  `monitor_cusum(type = "kernel")` and `dating_pdc(type = "wls")`) run
  on a volatility break.
  [`cobubble_test()`](https://kvasilopoulos.github.io/exuber/reference/cobubble_test.md)
  and
  [`contagion_reg()`](https://kvasilopoulos.github.io/exuber/reference/contagion_reg.md)
  run on
  [`sim_coexplosive()`](https://kvasilopoulos.github.io/exuber/reference/sim_coexplosive.md),
  [`radf_common()`](https://kvasilopoulos.github.io/exuber/reference/radf_common.md)
  on
  [`sim_common()`](https://kvasilopoulos.github.io/exuber/reference/sim_common.md),
  [`ssu_test()`](https://kvasilopoulos.github.io/exuber/reference/ssu_test.md)
  on a stochastic root, and
  [`quantile_test()`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md)
  and
  [`monitor_quantile()`](https://kvasilopoulos.github.io/exuber/reference/monitor_quantile.md)
  on heavy-tailed innovations. `dating_*()` and
  [`radf_recovery()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md)
  run on
  [`sim_ps1()`](https://kvasilopoulos.github.io/exuber/reference/sim_ps1.md),
  and every monitor runs on a bubble that starts after its training
  window. The vignettes now use the generators of the package in place
  of hand-written `cumsum(rnorm())` processes.

#### Bug fixes

- [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  on a
  [`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md)
  result report dates of the original series.
  [`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md)
  computes its statistic on a time-deformed series, and its `badf` and
  `bsadf` were indexed by position in that deformed sample but read
  against the original dates. When volatility rises during the sample,
  the deformation packs the calm part into a few positions, so episodes
  appeared too early and could carry the wrong `Signal`: on
  `sim_psy1(n = 200, seed = 1, e = sim_vol_break(199))`, with a bubble
  at 80–110, the dates were 21–89 with a negative signal.
  [`radf_tt()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt.md)
  now reports each statistic at the last original observation the
  deformed sample has reached, and
  [`augment_join()`](https://kvasilopoulos.github.io/exuber/reference/augment_join.md)
  reads the boundary of
  [`radf_tt_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md)
  at the matching deformed position, so the same series dates the bubble
  at 94–113 with a positive signal. The scalar `adf`, `sadf` and `gsadf`
  are unchanged. The paths are `NA` until the deformed sample fills the
  minimum window.
- [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  with a panel `cv` from
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  took its dates from the `cv` and not from the
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  result. When the `cv` was built from undated data (a matrix, for
  example) and the
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  result from the same data with dates, the episodes were dated by row
  number, and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  drew them at 1970 on a date axis. The dates now come from the
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  result, as they already did for a single series.
- [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html),
  [`augment()`](https://generics.r-lib.org/reference/augment.html) and
  [`augment_join()`](https://kvasilopoulos.github.io/exuber/reference/augment_join.md)
  no longer fail for a sieve-bootstrap `cv` with `lag > 0`. The
  truncation offset kept a `+ 2` that compensated for the old off-by-one
  in
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  (also fixed in this release), so it over-padded by two rows.
- The panel critical values from
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  and
  [`radf_sb_distr()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  were wrong in every release since 0.1.0. The bootstrap loop overwrote
  the BSADF path of each series instead of summing it, so the panel null
  distribution was the BSADF of the last series divided by the number of
  series, and not the cross-sectional mean. The error is invisible for
  panels of about five series, where the two quantities happen to
  coincide. For narrow panels the test was oversized (8% at a nominal 5%
  for 2 series), and for wide panels it had no power (0% rejection under
  H0 and under the alternative for 10 series). This is fixed, and the
  empirical size is now 6%, 5% and 2.5% for 2, 5 and 10 series. A
  regression test pins the identity that a panel of identical copies has
  the same bootstrap distribution as the single series.
- The bootstrap data of
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  and
  [`radf_sb_distr()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  no longer include the intercept of the sieve regression. Each
  bootstrap path added the estimated intercept to its first differences,
  so a series with a trend produced bootstrap paths with the same drift.
  The null of the test is a unit root without drift, and a drift moves
  the panel GSADF distribution to the right: for three random walks of
  length 80 with a drift of 5 per period, the 95% critical value was
  2.92 where the driftless panel gives 0.58. The intercept is still
  estimated, so the lag coefficients and residuals are unchanged, but it
  no longer enters the bootstrap process. A regression test checks that
  adding a linear trend to the data leaves the bootstrap distribution
  essentially unchanged.
- [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  and
  [`radf_sb_distr()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  silently truncated their output by 2 rows for any `lag >= 1`. This
  covers a fixed `lag` and also `type = "aic"` or `"bic"` whenever the
  selected lag was nonzero, which is the usual case. The indexing
  `initmat[j, lag:1]` in the bootstrap process was one column short of
  the `lag + 1` values that `dy_boot` needs prepended. The drop rule for
  index 0 in R made it correct by accident at `lag = 0` only. It is
  fixed (`initmat[j, (lag + 1):1]`), and `bsadf_panel_cv` and
  `gsadf_panel_cv` now have the documented `nr - minw - lag` rows for
  every lag. A regression test pins the row count across `lag = 0:2`.
- The `sig_lvl` argument of
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  and
  [`autoplot2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  now controls whether a series counts as rejecting the null. Before,
  [`diagnostics.radf_obj()`](https://kvasilopoulos.github.io/exuber/reference/diagnostics.md),
  which decides internally which series get dated or plotted, used the
  95% critical value for that decision whatever `sig_lvl` was. A call
  such as `datestamp(x, cv, sig_lvl = 90)` could therefore stop with
  `"Cannot reject H0 at the 5% significance level"` for a series that
  clearly rejects at the 10% level the caller asked for. `sig_lvl` only
  ever reached the episode threshold curve within a series and never the
  gate that decides which series are eligible.
  [`diagnostics()`](https://kvasilopoulos.github.io/exuber/reference/diagnostics.md)
  gained a `sig_lvl` argument, with a default of 95 so that default
  calls behave as before, and
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  and
  [`autoplot2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  now pass their own `sig_lvl` to it.
- [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  and everything built on it failed with `subscript out of bounds` on a
  named numeric vector, for example a
  [`prcomp()`](https://rdrr.io/r/stats/prcomp.html) score column, which
  is what
  [`radf_common()`](https://kvasilopoulos.github.io/exuber/reference/radf_common.md)
  passes to it. The names leaked into the internal bookkeeping of NA
  edges.
- The range check for the default `cv` said that the store covers
  `n <= 5000`. It covers `n <= 4000` and `lag <= 4`, and the message now
  says so before the function tries the network.
- The `seed` argument of
  [`sim_psy1()`](https://kvasilopoulos.github.io/exuber/reference/sim_psy1.md)
  now also covers a generator passed lazily to `e` or `coef_noise`, for
  example `sim_psy1(n, seed = 1, e = sim_vol_break(n - 1))`. Before,
  those arguments were evaluated before the seed was set.
- The `Signal` column of
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  reported every one-period episode as `"positive"`. It compared the
  series at `Peak` with its value at `Start`, and in a one-period
  episode those are the same observation. `Signal` now compares `Peak`
  with the last observation before the episode starts, so a one-period
  explosive fall is reported as `"negative"`. Longer episodes are
  affected only when the move from that last observation reverses the
  sign of the move from `Start`.
- `datestamp(option = "sadf")`, `autoplot(option = "sadf")` and
  `autoplot2(option = "sadf")` chose which series to date by the GSADF
  test. A series that rejected under SADF alone was left out, and a
  series that rejected under GSADF alone was dated with its `badf`
  sequence. These functions now pass `option` to
  [`diagnostics()`](https://kvasilopoulos.github.io/exuber/reference/diagnostics.md),
  so the SADF test decides. With a panel `cv` from
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md),
  `option = "sadf"` now stops with the same error as
  [`diagnostics()`](https://kvasilopoulos.github.io/exuber/reference/diagnostics.md).
  Before, it fell back to the panel GSADF without saying so.
- The `dummy` attribute of
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  ignored `min_duration`. It marked every period above the critical
  value, including the episodes that `min_duration` removed from the
  table. It now marks exactly the periods of the episodes in the table.
  A series that rejects the null but has no episode long enough keeps
  its column, which is then all zeros.
- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  of a
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  result with no episodes, for example after a `min_duration` that
  removes them all, failed with `object 'id' not found`.
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) now returns
  a table with the usual columns and no rows, and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  draws an empty plot.
- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) of
  [`diagnostics()`](https://kvasilopoulos.github.io/exuber/reference/diagnostics.md)
  with a panel `cv` from
  [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  returned a table with no rows, because a panel result stores no series
  names. It now returns one row with `series = "panel"`.
- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  of a
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  result with a panel `cv` failed with `object 'Signal' not found`. The
  panel table has no `Signal` column, and the plotting code filtered on
  it anyway. It now draws the panel episodes.
- `shade(fill_ongoing = ...)` and
  `autoplot(<ds_radf>, col_ongoing = ...)` dropped the split between
  positive and negative episodes. Every finished episode was drawn
  twice, once with `fill` and once with `fill_negative`. Each finished
  episode is now drawn once, in the color of its `Signal`.
- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  and
  [`autoplot2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  returned an empty plot when `select_series` named only series that do
  not reject the null. They now stop with an error that suggests
  `nonrejected = TRUE`.
- `psy_ds(n, rule = 2)` rounded the share `delta * log(n) / n` to the
  nearest integer, so it returned 0 for every `n` and imposed no minimum
  duration. It now returns the share without rounding. Rule 1 is
  unchanged and is still the value to pass to `min_duration`.
- [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  of a `ts` without a start date, such as `ts(x)`, used the years 1, 2,
  3, … as a `Date` index. It now keeps the plain index 1, 2, 3, …, as
  for a numeric vector.
- [`print()`](https://rdrr.io/r/base/print.html) of
  [`summary()`](https://rdrr.io/r/base/summary.html) with Monte Carlo
  critical values labeled the number of replications `nboot`. It now
  says `nrep`, as [`print()`](https://rdrr.io/r/base/print.html) of the
  critical values does.
- `datestamp(nonrejected = TRUE)` and `autoplot(nonrejected = TRUE)`
  reported and shaded episodes for series that do not reject the null
  hypothesis. Such a series gives no evidence of explosive behaviour
  over the whole sample, so its crossings of the date-by-date critical
  value are most likely chance. These series now keep an empty table, an
  all-zero dummy column and an unshaded plot. With `nonrejected = TRUE`,
  a series that rejects but has no episode left after `min_duration`
  also keeps its (empty) table.

## exuber 1.1.0

CRAN release: 2025-08-31

- Fixed targets not in the package itself nor in the base packages to
  use package anchors, i.e., use

## exuber 1.0.2

CRAN release: 2023-03-22

- [`radf_wb_cv2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  and
  [`radf_wb_distr2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  with `type = "aic"` or `type = "bic"` took the value of the
  information criterion as the lag length, and stopped with the error
  “wrong embedding dimension”. They now use the lag that minimises the
  criterion ([\#25](https://github.com/kvasilopoulos/exuber/issues/25)).
  When `adflag` is 0 there is no lag to choose from, so the functions
  use no lags and print a message that asks for a larger value.
- [`tidy_join()`](https://kvasilopoulos.github.io/exuber/reference/tidy_join.md)
  and
  [`augment_join()`](https://kvasilopoulos.github.io/exuber/reference/augment_join.md)
  declare their many-to-many joins with the `relationship` argument that
  dplyr 1.1.1 introduced.

## exuber 1.0.1

CRAN release: 2023-02-12

Maintenance release to accommodate breaking changes in dplyr 1.1.0.

## exuber 1.0.0

CRAN release: 2022-08-19

This first major release accompanies the publication of an article in
the Journal of Statistical Software:

Vasilopoulos, K., Pavlidis, E., & Martínez-García, E. (2022). exuber:
Recursive Right-Tailed Unit Root Testing with R. Journal of Statistical
Software, 103(1), 1–26. <https://doi.org/10.18637/jss.v103.i10>

#### `augment` method for `radf_obj` and `radf_cv`

- New arg `trunc`

- Fixed inconsistencies among functions.

- Now radf stores the data that are later can be accessed with `mat`+

- Advanced features on datestamping: New columns that indicate:

  - Signal
  - Peak
  - Ongoing
  - Nonrejected

- New datestamping procedure `rev_radf` etc.

- New bootstrap procedure `radf_wb_cv2` and `radf_wb_distr2`

- New coloring convention for plotting `ds` and `obj` classes

### Bug Fixes

- Now autoplot can include periods that have an ongoing bubble

## exuber 0.4.2

CRAN release: 2020-12-18

- Include printing methods for `radf_obj` and `radf_cv`.
- Removed unused class definitions.
- Using `progress` package for progress_bar.

## exuber 0.4.1

CRAN release: 2020-05-12

Maintenance release for compatibility with dplyr v1.0.0.

## exuber 0.4.0

CRAN release: 2020-05-04

### Design

We have the following design in mind for future scalability. If you want
make inference about `radf` models, then the estimation can be achieved
with
[`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
function and return an object of class `radf_obj`, and the critical
values can be achieved with `radf_*_cv()` and return an object of class
`radf_cv`.

### Breaking changes

- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  for `radf` models has been refactored and new features have been added
  for more flexibility and conformity with the {ggplot} mindset.
- Because of the change in `autoplot`,
  [`ggarrange()`](https://kvasilopoulos.github.io/exuber/reference/exuber-defunct.md)
  is now defunct.
- [`fortify()`](https://ggplot2.tidyverse.org/reference/fortify.html)
  methods have been replaced by
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  [`augment()`](https://generics.r-lib.org/reference/augment.html),
  [`tidy_join()`](https://kvasilopoulos.github.io/exuber/reference/tidy_join.md)
  and `glance_join()` methods.
  [`fortify()`](https://ggplot2.tidyverse.org/reference/fortify.html)
  methods are now defunct.
- Also `glance()` is now defunct. The user can use
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) with
  `panel=TRUE` instead.
- Changed the names of:
  - [`mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
    to
    [`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md).
    [`mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
    is now deprecated.
  - `mc_distr()` to
    [`radf_mc_distr()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md).
    `mc_distr()` is now deprecated.
  - [`wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
    to
    [`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md).
    [`wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
    is now deprecated.
  - `wb_distr()` to
    [`radf_wb_distr()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md).
    `wb_distr()` is now deprecated.
  - [`sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
    to
    [`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md).
    [`sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
    is now deprecated.
  - `sb_distr()` to
    [`radf_sb_distr()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md).
    `sb_distr()` is now deprecated.
  - `crit` dataset to `radf_crit`.
  - [`col_names()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
    to
    [`series_names()`](https://kvasilopoulos.github.io/exuber/reference/series_names.md).
    [`col_names()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
    is now deprecated.

### exuberdata

- We created a new package called `exuberdata` that accommodates
  critical values for up to 2000 observations. Critical values can be
  examined with `exuberdata::radf_crit2`. The package is created through
  `drat` R archive Template, and can be easily installed with
  `install.packages('exuberdata', repos = 'https://kvasilopoulos.github.io/drat/', type = 'source')`
  or through `install_exuberdata` wrapper function that is provided in
  `exuber`.

### Improvements

- The package `zoo` has been used as a dependency to import the method
  [`index()`](https://kvasilopoulos.github.io/exuber/reference/index-rd.md).
  We made the decision to remove `zoo` and create a new method
  [`index()`](https://kvasilopoulos.github.io/exuber/reference/index-rd.md)
  internally.

## exuber 0.3.0

CRAN release: 2019-07-15

### Breaking changes

- Changed `opt_bsadf = conservative` for the simulated critical values
  (`crit`), also reduced the size of the `crit` from 700 to 600 due to
  package size restrictions.
- [`sim_dgp1()`](https://kvasilopoulos.github.io/exuber/reference/exuber-defunct.md)
  and
  [`sim_dgp2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-defunct.md)
  have been renamed to
  [`sim_psy1()`](https://kvasilopoulos.github.io/exuber/reference/sim_psy1.md)
  and
  [`sim_psy2()`](https://kvasilopoulos.github.io/exuber/reference/sim_psy2.md)
  to better describe the origination of the dgp.
- [`sim_dgp1()`](https://kvasilopoulos.github.io/exuber/reference/exuber-defunct.md)
  and
  [`sim_dgp2()`](https://kvasilopoulos.github.io/exuber/reference/exuber-defunct.md)
  have been soft-deprecated.
- `autoplot_radf()` arranges automatically multiple graphs, to return to
  previous behavior we included the optional argument `arrange` which is
  set to TRUE by default.

Three new functions have been added to simulate empirical distributions
for:

- `mc_dist()`: Monte Carlo
- `wb_dist()`: Wild Bootstrap
- `sb_dist()`: Sieve Bootstrap

and a function that can calculate the p-values
[`calc_pvalue()`](https://kvasilopoulos.github.io/exuber/reference/calc_pvalue.md)
given the above distributions as argument.

Also methods [`tidy()`](https://generics.r-lib.org/reference/tidy.html)
and
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
have been added to turn the object into a tidy tibble and draw a
particular plot with ggplot2, respectively.

### New features

- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) methods for
  objects of class `radf`, `cv`.
- [`augment()`](https://generics.r-lib.org/reference/augment.html)
  methods for objects of class `radf` and `cv`.
- [`augment_join()`](https://kvasilopoulos.github.io/exuber/reference/augment_join.md)
  to combine object `radf` and `cv` into a single data.frame.
- `glance()` method for objects of class `radf`.

### Improvements

- New printing output for the functions
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`diagnostics()`](https://kvasilopoulos.github.io/exuber/reference/diagnostics.md)
  and
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md).
- New improved progressbar with more succinct printing for
  [`wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
- `seed` argument to functions that are using rng. Also the option to
  declare a global seed for reproducibility with the
  `option(exuber.global_seed = ###)`

### Bug Fixes

- [`sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  and
  [`wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)now
  can parse data that contain a date-column. Similarly, to what
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  is doing.

## exuber 0.2.1.9000

- Website development

## exuber 0.2.1

CRAN release: 2019-03-01

- Changed DESCRIPTION to include `sb_cv` reference.
- Renamed boolean to dummy from `datestamp` and `diagnostics`.
- `datestamp` dummy is now an attribute.

## exuber 0.2.0

CRAN release: 2019-02-04

### Options

Some of the arguments in the functions were included as options, you can
set the package options with
e.g. `options(exuber.show_progress = TRUE)`.

- `parallel` option boolean, allows for parallel in critical values
  computation.
- `ncores` option numeric, sets the number of cores, defaults to max -
  1.
- `show_progress` option boolean, allows you to disable the progress
  bar, defaults to TRUE.

### New features

- Panel estimation in
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
- Added
  [`sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  function: Panel Sieve Bootstrapped critical values
- Default critical values are supplied directly into
  [`summary()`](https://rdrr.io/r/base/summary.html), `diagnostics`,
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  and
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html),
  without having to specify argument cv. The critical values have been
  simulated from
  [`mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/exuber-deprecated.md)
  function and stored as data. Custom critical values should be provided
  by the user with the option `cv`.
- Added
  [`ggarrange()`](https://kvasilopoulos.github.io/exuber/reference/exuber-defunct.md)
  function, that can arrange a list of ggplot objects into a single
  grob.
- Added `fortify` to arrange a data.frame from
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  function.

### Improvements

- Parallel and ncores arguments are now set as options.
- Ability to remove progressbar from package options.
- [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  can parse date from `ts` objects.
- [`report()`](https://kvasilopoulos.github.io/exuber/reference/exuber-defunct.md)
  has been renamed into
  [`summary()`](https://rdrr.io/r/base/summary.html).
- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) has been
  renamed into
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).
- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
  [`report()`](https://kvasilopoulos.github.io/exuber/reference/exuber-defunct.md)
  are soft deprecated.

### Bug Fixes

- Progressbar appears in the beginning of the iteration
- Plotting date now works without having to to include any additional
  plotting option
