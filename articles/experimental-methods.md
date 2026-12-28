# Experimental Methods: radf_recovery() and datestamp(option = 'svadf')

``` r

library(exuber)
```

## What “experimental” means here

Most methods in exuber implement the procedure of a peer-reviewed paper
and pass the package’s standard validation. That validation consists of
a formula-exact check against a brute-force reimplementation, a lookup
against published tables, a Monte Carlo check of size, and a check of
power against a true alternative.
[`radf_recovery()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md)
and `datestamp(option = "svadf")` went through the same validation and
both give useful results, but each has one disclosed gap that keeps it
below the standard. For that reason they print an “Experimental” badge
and emit a caveat message when called. Treat their output as a guide to
where episodes lie, and do not assume it is as well calibrated as the
rest of the package.

## `radf_recovery()`: dating a collapse and a recovery

This function uses the reverse-regression idea of Phillips & Shi (2014).
We reverse the series in time, run the BSADF recursion that
[`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
already computes, and map the crossing dates back to the original time
axis. In the reversed series a collapse followed by a recovery turns the
collapse into an explosive regime and the recovery into the end of that
regime, so the forward machinery run backwards dates both.

``` r

# sim_ps1(): unit root -> explosive (40-60) -> collapse (61-70) -> recovery (71+)
y <- sim_ps1(n = 100, seed = 2)
res <- radf_recovery(y, minw = 15, nrep = 200, seed = 1, min_duration = psy_ds(y))
res
#> 
#> ── radf_recovery (n = 100, minw = 15, level = 95%) ─────────────────────────────
#> 
#>    series  f_c  f_r  detected  censored
#>   series1   57   67      TRUE     FALSE
```

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws the series with vertical lines at the estimated crisis and
recovery dates:

``` r

autoplot(res)
```

![](experimental-methods_files/figure-html/recovery-plot-1.png)

The estimate `f_c` (crisis onset, 57) falls just before the true
collapse start (61). The estimate `f_r` (recovery, 67) falls after it,
inside the collapse regime and before the true recovery date (70). The
two dates come out in the right order by construction, because the
down-crossing search only starts at the up-crossing. A series is dated
only when the GSADF statistic of the reversed series rejects, which
keeps the false-detection rate under a random walk at the nominal level.
The disclosed gap concerns `f_c`. With the default `min_duration = 0`,
short runs of noise in the recovery segment make it late by 14
observations on average in our checks. The minimum duration of Phillips,
Shi & Yu, `psy_ds(y)` (5 periods here), brings that bias under two
observations, which is why the call above sets it (see the Caveats
section of
[`?radf_recovery`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md)).

## `datestamp(option = "svadf")`: theory not yet peer reviewed

This option implements Sarkar & Wells (2026), published in *Frontiers of
Mathematical Finance*. The asymptotic theory the paper relies on is in a
companion paper that is still an arXiv preprint and has not been peer
reviewed. Every other method in the package rests on peer-reviewed
theory, so the evidence behind this one is weaker. Its statistic is the
number of observations times the estimated autoregressive root minus
one, for every expanding window. It is compared with two closed-form
thresholds that depend only on the sample size and come from the applied
methodology of the paper. The rule does not control the share of series
that get an episode by chance: about 12% of random walks of 100
observations do with the default minimum duration of `log(n)` periods,
and 38% without one. It is an option of
[`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
and not a separate function.

``` r

res <- radf(sim_data, lag = 0)
datestamp(res, option = "svadf")
#> 
#> ── Datestamp (min_duration = 5) ──────────────── SV-ADF (Sarkar & Wells 2026) ──
#> 
#> ℹ Experimental. The theory behind Sarkar & Wells (2026) is in a companion paper that has not been peer reviewed. See ?datestamp, Caveats section.
#> 
#> psy1 :
#>   Start Peak End Duration   Signal Ongoing
#> 1    48   50  56        8 positive   FALSE
#> 
#> psy2 :
#>   Start Peak End Duration   Signal Ongoing
#> 1    22   40  41       19 positive   FALSE
#> 
#> div :
#>   Start Peak End Duration   Signal Ongoing
#> 1    20   22  25        5 positive   FALSE
```

The result is an ordinary
[`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
table, so its
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
method shows the episodes as ranges, one row per series:

``` r

autoplot(datestamp(res, option = "svadf"))
```

![](experimental-methods_files/figure-html/svadf-plot-1.png)

`psy1` and `psy2` receive clear origination and collapse dates. `div`
gets a short episode of five periods, the minimum duration, while
`evans` and `blan` get none.

## Using them responsibly

Both methods are worth using.
[`radf_recovery()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md)
dates only a series whose reversed GSADF test rejects, so its
false-detection rate is at the nominal level, and with
`min_duration = psy_ds(n)` its crisis origination date is close to
unbiased in our checks when the collapse lasts several periods. Keep the
default `min_duration = 0` for a sudden crash, which a minimum duration
would skip. The thresholds of `datestamp(option = "svadf")` rest on
theory that has not been peer reviewed, and it dates some random walks
by chance, so it should not be the only basis for a claim about
false-alarm rates or exact calibration. When that matters, prefer
[`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md) and
[`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
or one of the peer-reviewed alternatives in
[`vignette("alternative-tests")`](https://kvasilopoulos.github.io/exuber/articles/alternative-tests.md)
and
[`vignette("dating-methods")`](https://kvasilopoulos.github.io/exuber/articles/dating-methods.md).
Treat these two methods as a second opinion until their caveats are
resolved. The caveats are listed in the replication notes for dating and
volatility-robustness.
