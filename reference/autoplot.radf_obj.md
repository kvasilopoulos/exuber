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
  include_negative = "DEPRECATED",
  ...
)

# S3 method for class 'radf_obj'
autoplot2(
  object,
  cv = NULL,
  sig_lvl = 95,
  option = c("gsadf", "sadf"),
  min_duration = 0L,
  select_series = NULL,
  nonrejected = FALSE,
  trunc = TRUE,
  shade_opt = shade(),
  ...
)

shade(
  fill = "grey55",
  fill_negative = fill,
  fill_ongoing = NULL,
  opacity = 0.3,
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

  The minimum duration of an explosive period for it to be reported
  (default = 0). With `option = "svadf"` it applies both to the run
  above the origination threshold and to the run below the collapse
  threshold.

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

- trunc:

  Whether to remove the period of the minimum window from the plot
  (default = TRUE).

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

- fill_negative:

  The shade color for the episodes with a negative `Signal`, an
  explosive fall. A panel has no `Signal`, and all its episodes use
  `fill`.

- fill_ongoing:

  The shade color for the episodes that are still running at the end of
  the sample. When it is `NULL` (the default), those episodes take the
  color of their `Signal`.

- opacity:

  The opacity of the shade color (alpha).

## Value

A [ggplot](https://ggplot2.tidyverse.org/reference/ggplot.html)

## Examples

``` r
# \donttest{
rsim_data <- radf(sim_data_wdate)
#> Using `date` as index variable.

autoplot(rsim_data)
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# Modify facet_wrap options through ellipsis
autoplot(rsim_data, scales = "free_y", dir = "v")
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# Modify the shading options
autoplot(rsim_data, shade_opt = shade(fill = "pink", opacity = 0.5))
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# Allow for nonrejected series to be plotted
autoplot(rsim_data, nonrejected = TRUE)
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# Remove the shading completely (2 ways)
autoplot(rsim_data, shade_opt = NULL)
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.
autoplot(rsim_data, shade_opt = shade(opacity = 0))
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# Plot only the series with the shading options
autoplot2(rsim_data)
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.
autoplot2(rsim_data, trunc = FALSE) # keep the minw period
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# We will need ggplot2 from here on out
library(ggplot2)

# Change (overwrite) color, size or linetype
autoplot(rsim_data) +
  scale_color_manual(values = c("black", "black")) +
  scale_linewidth_manual(values = c(0.9, 1)) +
  scale_linetype_manual(values = c("solid", "solid"))
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# Change names through labeller (first way)
custom_labels <- c("psy1" = "new_name_for_psy1", "psy2" = "new_name_for_psy2")
autoplot(rsim_data, labeller = labeller(.default = label_value, id = as_labeller(custom_labels)))
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# Change names through labeller (second way)
custom_labels2 <- series_names(rsim_data)
names(custom_labels2) <- custom_labels2
custom_labels2[c(3, 5)] <- c("Evans", "Blanchard")
autoplot(rsim_data, labeller = labeller(id = custom_labels2))
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# Or change names before plotting
series_names(rsim_data) <- LETTERS[1:5]
autoplot(rsim_data)
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# Change Theme options
autoplot(rsim_data) +
  theme(legend.position = "right")
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.
# }
```
