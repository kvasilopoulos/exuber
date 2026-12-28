# Date-stamping periods of mildly explosive behavior

Computes the origination, termination and duration of the episodes in
which a time series shows explosive dynamics.

## Usage

``` r
datestamp(object, cv = NULL, min_duration = NULL, ...)

# S3 method for class 'radf_obj'
datestamp(
  object,
  cv = NULL,
  min_duration = NULL,
  sig_lvl = 95,
  option = c("gsadf", "sadf", "svadf"),
  nonrejected = FALSE,
  require_rejection = TRUE,
  ...
)
```

## Arguments

- object:

  An object of class `obj`.

- cv:

  An object of class `cv`.

- min_duration:

  The minimum duration of an explosive period for it to be reported. The
  default is 0, and `log(n)`
  ([`psy_ds`](https://kvasilopoulos.github.io/exuber/reference/psy_minw.md))
  with `option = "svadf"`. With `option = "svadf"` it applies both to
  the run above the origination threshold and to the run below the
  collapse threshold.

- ...:

  Further arguments passed to methods.

- sig_lvl:

  Significance level, one of 90, 95 or 99. It is ignored when
  `option = "svadf"`.

- option:

  One of `"gsadf"` or `"sadf"`, which date episodes (PWY/PSY) against
  the critical values in `cv`, or `"svadf"`, the SV-ADF
  asymmetric-threshold dating of Sarkar & Wells (2026). The `"svadf"`
  option compares the coefficient statistic \\\tau(\hat\rho - 1)\\ of an
  expanding window of \\\tau\\ observations with two closed-form
  thresholds that depend only on the sample size, `log(tau)/10` for
  origination and `log(tau)/2` for collapse, so it needs no `cv`. It
  computes the statistic from the data in `object`, without lags, and
  takes only the first window from it. See Caveats.

- nonrejected:

  logical. Whether to return a table for every series, also for those
  that do not reject the null hypothesis. A series that does not reject
  has no episodes, so its table is empty: without evidence of explosive
  behaviour over the whole sample, the crossings of the date-by-date
  critical value are taken as chance, unless
  `require_rejection = FALSE`. It is ignored when `option = "svadf"`.

- require_rejection:

  logical. Whether to date a series only when its overall statistic
  (GSADF or SADF) rejects the null hypothesis (default `TRUE`). With
  `FALSE` every run above the critical values is dated, as Phillips, Shi
  & Yu (2015) do together with a minimum duration. It is ignored when
  `option = "svadf"`. See the section on differences from the paper.

## Value

A list of class `ds_radf` with one table for each series that has at
least one episode. With a panel `cv` from
[`radf_sb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
there is a single table named `"panel"`, which has no `Peak` or `Signal`
column. Each row of a table is one episode:

- Start: the first date at which the statistic exceeds its critical
  value (for `"svadf"`, the origination threshold).

- Peak: the date at which the statistic reaches its highest value within
  the episode.

- End: the first date at which the statistic is back below its critical
  value (for `"svadf"`, the collapse date). For an episode that is still
  running at the end of the sample, it is the last date of the sample.

- Duration: the number of periods in the episode, from `Start` up to the
  period before `End`. An ongoing episode counts its last date too.

- Signal: the direction of the explosive move. It is `"positive"` when
  the series is higher at `Peak` than in the period just before `Start`,
  which is an explosive rise, and `"negative"` when it is lower, which
  is an explosive fall. The test statistic is the same for a series and
  its negative, so only `Signal` tells the two apart.

- Ongoing: `TRUE` when the episode is still running at the end of the
  sample.

With `nonrejected = TRUE` each table also has a `Nonrejected` column,
which is `TRUE` for a series that does not reject the null hypothesis.

## Details

`datestamp` also stores a matrix in the attribute `"dummy"`, with one
column for each series that was dated. It is 1 in the periods of the
reported episodes and 0 otherwise, so it follows `min_duration`, and it
is `NA` over the padded region of an uneven panel. You can use it as a
dummy variable for the occurrence of exuberance.

## Differences from the paper

Phillips, Shi & Yu (2015) date every period in which the statistic is
above its critical value for at least `log(n)` periods. The default
first asks that the overall statistic (GSADF or SADF) rejects the null
hypothesis, and has no minimum duration. A note says so the first time
you call the function in an R session. Use
`require_rejection = FALSE, min_duration = psy_ds(n)` for the rule of
the paper. The date-by-date critical values hold the error rate at one
date and not over the whole sample, so some protection is needed: with
neither rule, 39% of random walks of 100 observations get at least one
episode at the 5% level. The default brings this to 5.0% and the rule of
the paper to 4.8%. The default finds more bubbles, 90% against 87% in
the same simulation (3000 series, a root of 1.05 for 20 periods),
because it keeps short episodes.

The other settings agree with the paper: the 5% level, critical values
from 2000 Monte Carlo replications at the length of the sample and, in
[`radf`](https://kvasilopoulos.github.io/exuber/reference/radf.md), no
lags and a minimum window of `0.01 + 1.8 / sqrt(n)` of the sample. The
paper lets the minimum duration depend on the frequency of the data, as
`delta * log(n)`. Use `min_duration = psy_ds(n, delta = )` for a value
of `delta` other than 1.

## Caveats

`option = "svadf"`: **\[experimental\]** Sarkar & Wells (2026) is
published, but the asymptotic theory it relies on is in a companion
paper (arXiv:2512.06823) that has not been peer reviewed, which is a
weaker standard of evidence than for every other source this package
implements. The function emits the same note as a message the first time
you call it with this option in an R session. It detects at most one
origination and collapse pair per series, as the procedure of the paper
does, and it does not find every recurring episode as `"gsadf"` and
`"sadf"` do. The statistic, the two thresholds and the gap of `log(n)`
periods before the search for a collapse are those of the paper.

The rule does not control the share of series that get an episode by
chance. With the default minimum duration of `log(n)` periods, 12% of
random walks of 100 observations and 22% of 300 observations get one.
With `min_duration = 0` the shares are 38% and 46%.

With daily data the paper dates an origination only when the statistic
stays above its threshold for at least two calendar months, and a
collapse only when it stays below its threshold for one month.
`min_duration` applies one length to both, so the two rules together are
not available.

## References

Phillips, P. C. B., Shi, S., & Yu, J. (2015). Testing for Multiple
Bubbles: Historical Episodes of Exuberance and Collapse in the S&P 500.
International Economic Review, 56(4), 1043-1078.
[doi:10.1111/iere.12132](https://doi.org/10.1111/iere.12132)

Sarkar, A., & Wells, M. T. (2026). Is there an AI bubble? Robust
date-stamping for periods of exuberance. Frontiers of Mathematical
Finance, 10, 1-42.
[doi:10.3934/fmf.2026005](https://doi.org/10.3934/fmf.2026005)

## Examples

``` r
rsim_data <- radf(sim_data)

# SV-ADF asymmetric-threshold dating (no critical values needed)
datestamp(rsim_data, option = "svadf")
#> Experimental. The theory behind Sarkar & Wells (2026) is in a companion paper that has not been peer reviewed. See ?datestamp, Caveats section.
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
#> 

# \donttest{
# The default `cv` is fetched from the shared critical-value store
# (network on first use); pass `cv = radf_mc_cv(nrow(sim_data))` to stay offline
ds_data <- datestamp(rsim_data)
ds_data
#> 
#> ── Datestamp (min_duration = 0) ───────────────────────────────── Monte Carlo ──
#> 
#> psy1 :
#>   Start Peak End Duration   Signal Ongoing
#> 1    44   48  56       12 positive   FALSE
#> 
#> psy2 :
#>   Start Peak End Duration   Signal Ongoing
#> 1    23   40  41       18 positive   FALSE
#> 2    62   70  71        9 positive   FALSE
#> 
#> evans :
#>   Start Peak End Duration   Signal Ongoing
#> 1    20   20  21        1 positive   FALSE
#> 2    44   44  45        1 positive   FALSE
#> 3    66   67  68        2 positive   FALSE
#> 
#> blan :
#>   Start Peak End Duration   Signal Ongoing
#> 1    34   36  37        3 positive   FALSE
#> 2    84   86  87        3 positive   FALSE
#> 

# Choose minimum window
datestamp(rsim_data, min_duration = psy_ds(nrow(sim_data)))
#> 
#> ── Datestamp (min_duration = 5) ───────────────────────────────── Monte Carlo ──
#> 
#> psy1 :
#>   Start Peak End Duration   Signal Ongoing
#> 1    44   48  56       12 positive   FALSE
#> 
#> psy2 :
#>   Start Peak End Duration   Signal Ongoing
#> 1    23   40  41       18 positive   FALSE
#> 2    62   70  71        9 positive   FALSE
#> 

autoplot(ds_data)

# }
```
