# Plotting `radf` models

`autoplot.radf_obj` takes a `radf_obj` and a `radf_cv` and returns a
faceted ggplot object. `shade` is used as an input to `shade_opt`. It
modifies the geom_rect layer that marks the exuberance periods.

## Usage

``` r
# S3 method for class 'radf_obj'
autoplot(
  object,
  cv = NULL,
  sig_lvl = 95,
  option = c("gsadf", "sadf"),
  min_duration = 0L,
  select_series = NULL,
  nonrejected = FALSE,
  shade_opt = shade(),
  trunc = TRUE,
  display = c("statistic", "series", "both"),
  labs = NULL,
  include_negative = "DEPRECATED",
  ...
)

shade(
  fill = "#c93a1b",
  fill_negative = "#3b5b92",
  fill_ongoing = NULL,
  opacity = 0.1,
  highlight = TRUE,
  col = fill,
  col_negative = fill_negative,
  ...
)

shade_exceedance(
  fill = "#c93a1b",
  fill_negative = "#3b5b92",
  opacity = 0.8,
  ...
)
```

## Arguments

- object:

  An object of class `obj`.

- cv:

  An object of class `cv`.

- sig_lvl:

  Significance level. It could be one of 90, 95 or 99.

- option:

  Whether to apply the "gsadf" or the "sadf" methodology (default =
  "gsadf"). Unlike
  [`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md),
  this function does not support `"svadf"`, because that option has no
  critical-value band to shade.

- min_duration:

  The minimum duration of an explosive period for it to be reported. The
  default is 0, and `log(n)`
  ([`psy_ds`](https://kvasilopoulos.github.io/exuber/reference/psy_minw.md))
  with `option = "svadf"`. With `option = "svadf"` it applies both to
  the run above the origination threshold and to the run below the
  collapse threshold.

- select_series:

  A vector of column names or numbers that specifies the series to plot.
  The order of the series does not change the order used in the plot.

- nonrejected:

  If TRUE, plot all series, whether or not they reject the null at the
  level set by `sig_lvl`. A series that does not reject is drawn without
  shading, because
  [`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
  gives it no episodes.

- shade_opt:

  Shading options, typically set using `shade` function.
  `shade_exceedance()` fills the area between the critical value and the
  statistic instead, only within the dated episodes. It needs the
  statistic, so it does not work with `display = "series"`.

- trunc:

  Whether to remove the period of the minimum window from the plot
  (default = TRUE).

- display:

  What to draw for each series. `"statistic"` (the default) draws the
  test statistic against its critical value. `"series"` draws the series
  itself, which is often easier to read for a non-technical audience.
  `"both"` draws the series above its statistic, one column per series.
  Every view shades the same dated episodes, and the series and
  statistic panels each get their own y scale. A panel from
  [`radf_sb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
  has no single series, so it allows only `"statistic"`.

- labs:

  A named list of plot labels, passed to
  [`labs`](https://ggplot2.tidyverse.org/reference/labs.html): `title`,
  `subtitle`, `caption`, `x`, `y` and so on. The default `NULL` adds
  none. Axis titles are hidden by
  [`theme_exuber()`](https://kvasilopoulos.github.io/exuber/reference/scale_exuber_manual.md)
  and appear only for the axes named here.

- include_negative:

  Argument name is deprecated and substituted with `nonrejected`.

- ...:

  Further arguments passed to
  [`ggplot2::facet_wrap`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
  and
  [`ggplot2::geom_rect`](https://ggplot2.tidyverse.org/reference/geom_tile.html)
  for `shade`.

- fill:

  The shade color for the episodes with a positive `Signal`, an
  explosive rise (see
  [`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)).
  The default is red.

- fill_negative:

  The shade color for the episodes with a negative `Signal`, an
  explosive fall. The default is blue, because the test statistic is the
  same for a series and its mirror image and the color is the only mark
  of the direction. A panel has no `Signal`, and all its episodes use
  `fill`.

- fill_ongoing:

  The shade color for the episodes that are still running at the end of
  the sample. When it is `NULL` (the default), those episodes take the
  color of their `Signal`.

- opacity:

  The opacity of the shade color (alpha).

- highlight:

  If TRUE (the default), `autoplot` also draws the statistic in the
  color of its episode wherever it is above the critical value inside a
  dated episode. The color switches at the crossing itself, found by
  linear interpolation between the two observations around it. With
  `display = "series"` or `"both"`, the series is also drawn in that
  color over the whole episode.

- col:

  The color of the statistic above the critical value inside an episode
  with a positive `Signal`, and of the series over that episode. It is
  the same red as `fill` unless you set it.

- col_negative:

  The same for an episode with a negative `Signal`. It follows
  `fill_negative` unless you set it.

## Value

A [ggplot](https://ggplot2.tidyverse.org/reference/ggplot.html)

## Examples

``` r
# \donttest{
rsim_data <- radf(sim_data_wdate)
#> Using `date` as index variable.

autoplot(rsim_data)


# Modify facet_wrap options through ellipsis
autoplot(rsim_data, scales = "free_y", dir = "v")


# Modify the shading options
autoplot(rsim_data, shade_opt = shade(fill = "pink", opacity = 0.5))


# Allow for nonrejected series to be plotted
autoplot(rsim_data, nonrejected = TRUE)


# Fill the area where the statistic exceeds the critical value
autoplot(rsim_data, shade_opt = shade_exceedance())


# Remove the shading completely (2 ways)
autoplot(rsim_data, shade_opt = NULL)

autoplot(rsim_data, shade_opt = shade(opacity = 0))


# Plot only the series with the shading options
autoplot(rsim_data, display = "series")

autoplot(rsim_data, display = "series", trunc = FALSE) # keep the minw period


# The series above its statistic
autoplot(rsim_data, display = "both")


# We will need ggplot2 from here on out
library(ggplot2)

# Change (overwrite) color, size or linetype
autoplot(rsim_data) +
  scale_color_manual(values = c("black", "black")) +
  scale_linewidth_manual(values = c(0.9, 1)) +
  scale_linetype_manual(values = c("solid", "solid"))
#> Scale for colour is already present.
#> Adding another scale for colour, which will replace the existing scale.
#> Scale for linewidth is already present.
#> Adding another scale for linewidth, which will replace the existing scale.
#> Scale for linetype is already present.
#> Adding another scale for linetype, which will replace the existing scale.


# Change names through labeller (first way)
custom_labels <- c("psy1" = "new_name_for_psy1", "psy2" = "new_name_for_psy2")
autoplot(rsim_data, labeller = labeller(.default = label_value, id = as_labeller(custom_labels)))


# Change names through labeller (second way)
custom_labels2 <- series_names(rsim_data)
names(custom_labels2) <- custom_labels2
custom_labels2[c(3, 5)] <- c("Evans", "Blanchard")
autoplot(rsim_data, labeller = labeller(id = custom_labels2))


# Or change names before plotting
series_names(rsim_data) <- LETTERS[1:5]
autoplot(rsim_data)


# Titles and axis labels
autoplot(rsim_data, labs = list(
  title = "Explosive episodes in the simulated series",
  subtitle = "BSADF statistic against its 95% critical value",
  x = "Date"
))


# Change Theme options
autoplot(rsim_data) +
  theme(legend.position = "right")

# }
```
