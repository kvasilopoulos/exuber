# Plotting a `ds_radf` object

Takes a `ds_radf` object, the output of
[`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
and draws one row (lane) for each series with its dated episodes. An
explosive rise (a positive `Signal`) is red and an explosive fall is
blue. An episode that is still running at the end of the sample ends in
an arrow. A series with no episode, kept by
`datestamp(..., nonrejected = TRUE)`, gets an empty lane that says so.

## Usage

``` r
# S3 method for class 'ds_radf'
autoplot(
  object,
  trunc = TRUE,
  style = c("range", "bar", "heatmap", "original"),
  labs = NULL,
  ...
)
```

## Arguments

- object:

  An object of class `ds_radf`. The output of
  [`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)

- trunc:

  Whether to remove the period of the minimum window from the plot
  (default = TRUE).

- style:

  How to draw the episodes. `"range"` (the default) draws each episode
  as a range with end caps, a dot at its peak and its length in periods
  above it when the range is wide enough to hold the number. `"bar"`
  draws each episode as a plain bar with a dot at its peak. `"heatmap"`
  draws one cell for each date inside an episode, colored more strongly
  the further the statistic is above its critical value, so it shows
  when the evidence for explosiveness is strongest. It needs a
  [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  result with critical values, so it does not work with
  `option = "svadf"`. `"original"` is the plot of exuber 1.x: plain gray
  bars on
  [`theme_bw()`](https://ggplot2.tidyverse.org/reference/ggtheme.html),
  the same gray for rises and falls, with no peak, length or arrow.
  `col`, `col_negative` and `col_peak` still apply.

- labs:

  A named list of plot labels, passed to
  [`labs`](https://ggplot2.tidyverse.org/reference/labs.html): `title`,
  `subtitle`, `caption`, `x`, `y` and so on. The default `NULL` adds
  none. Axis titles are hidden by
  [`theme_exuber()`](https://kvasilopoulos.github.io/exuber/reference/scale_exuber_manual.md)
  and appear only for the axes named here.

- ...:

  Further arguments for the episode layer: `col` (the color of the
  episodes with a positive `Signal`, default red), `col_negative`
  (episodes with a negative `Signal`, default blue), `col_ongoing`
  (episodes still running at the end of the sample; by default they keep
  the color of their `Signal`), `col_peak` (the color of the marker at
  the `Peak` of each episode; `NULL` draws no marker, and a panel has no
  `Peak`) and `linewidth` (the thickness of the bars).

## Value

[ggplot](https://ggplot2.tidyverse.org/reference/ggplot.html)

## Examples

``` r
# \donttest{
ds <- datestamp(radf(sim_data_wdate))
#> Using `date` as index variable.
#> Note: `datestamp()` departs from Phillips, Shi & Yu (2015). It dates a series only if the overall test rejects, and by default sets no minimum duration. In our simulations this has the same false-dating rate as their rule and finds more bubbles. Use `require_rejection = FALSE, min_duration = psy_ds(n)` for the published version, and see `?datestamp`.
#> Using precomputed critical values for `cv`.

autoplot(ds)

autoplot(ds, style = "bar")

autoplot(ds, style = "heatmap")

autoplot(ds, style = "original")


# Every series, including those with no episode
autoplot(datestamp(radf(sim_data_wdate), nonrejected = TRUE))
#> Using `date` as index variable.


# Titles and labels; `alpha` names the heatmap legend
autoplot(ds, style = "heatmap", labs = list(
  title = "Dated explosive episodes",
  caption = "95% Monte Carlo critical values",
  alpha = "BSADF minus critical value"
))


# One color for rises and falls, and no peak marker
autoplot(ds, col = "black", col_negative = "black", col_peak = NULL)

# }
```
