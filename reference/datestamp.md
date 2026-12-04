# Date-stamping periods of mildly explosive behavior

Computes the origination, termination and duration of the episodes in
which a time series shows explosive dynamics.

## Usage

``` r
datestamp(object, cv = NULL, min_duration = 0L, ...)

# S3 method for class 'radf_obj'
datestamp(
  object,
  cv = NULL,
  min_duration = 0L,
  sig_lvl = 95,
  option = c("gsadf", "sadf", "svadf"),
  nonrejected = FALSE,
  ...
)
```

## Arguments

- object:

  An object of class `obj`.

- cv:

  An object of class `cv`.

- min_duration:

  The minimum duration of an explosive period for it to be reported
  (default = 0). With `option = "svadf"` it applies both to the run
  above the origination threshold and to the run below the collapse
  threshold.

- ...:

  Further arguments passed to methods.

- sig_lvl:

  Significance level, one of 90, 95 or 99. It is ignored when
  `option = "svadf"`.

- option:

  One of `"gsadf"` or `"sadf"`, which date episodes (PWY/PSY) against
  the critical values in `cv`, or `"svadf"`, the SV-ADF
  asymmetric-threshold dating of Sarkar & Wells (2026). The `"svadf"`
  option compares the `badf` sequence of
  [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
  with two closed-form thresholds that depend only on the sample size,
  `log(t)/10` for origination and `log(t)/2` for collapse, so it needs
  no `cv`. See Caveats.

- nonrejected:

  logical. Whether to return a table for every series, also for those
  that do not reject the null hypothesis. A series that does not reject
  has no episodes, so its table is empty: without evidence of explosive
  behaviour over the whole sample, the crossings of the date-by-date
  critical value are taken as chance. It is ignored when
  `option = "svadf"`.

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

## Caveats

`option = "svadf"`: **\[experimental\]** Sarkar & Wells (2026) is
published, but the asymptotic theory it relies on is in a companion
paper (arXiv:2512.06823) that has not been peer reviewed, which is a
weaker standard of evidence than for every other source this package
implements. The function emits the same note as a message the first time
you call it with this option in an R session. It detects at most one
origination and collapse pair per series, as the procedure of the paper
does, and it does not find every recurring episode as `"gsadf"` and
`"sadf"` do. The paper dates an origination only when the statistic
stays above the origination threshold for at least two consecutive
periods. The default `min_duration = 0` does not impose this rule, and
`min_duration = 2` does. The same value also applies to the collapse, so
`min_duration = 2` asks for two periods below the collapse threshold
where the paper asks for one.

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
#> ── Datestamp (min_duration = 0) ──────────────── SV-ADF (Sarkar & Wells 2026) ──
#> 
#> ℹ Experimental. The theory behind Sarkar & Wells (2026) is in a companion paper that has not been peer reviewed. See ?datestamp, Caveats section.
#> 
#> psy1 :
#>   Start Peak End Duration   Signal Ongoing
#> 1    48   48  49        1 positive   FALSE
#> 
#> psy2 :
#>   Start Peak End Duration   Signal Ongoing
#> 1    23   23  24        1 positive   FALSE
#> 
#> evans :
#>   Start Peak End Duration   Signal Ongoing
#> 1    20   20  21        1 positive   FALSE
#> 
#> div :
#>   Start Peak End Duration   Signal Ongoing
#> 1    22   22  23        1 positive   FALSE
#> 
#> blan :
#>   Start Peak End Duration   Signal Ongoing
#> 1    35   36  37        2 positive   FALSE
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
