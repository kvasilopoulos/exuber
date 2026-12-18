# Plotting with exuber

``` r

library(exuber)
library(ggplot2)
```

## One `autoplot()` per object

Every result object in the package has an
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
method. The call is always `autoplot(x)`, and what it draws depends on
the class of `x`. Each method returns an ordinary `ggplot` object, so
anything ggplot2 offers, such as themes, scales, extra layers and
`facet_*()` arguments, can be added on top.

| What you have | What [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html) draws |
|----|----|
| [`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md) result (`radf_obj`) | Test statistic against the critical-value sequence, with one facet per series that rejects the null and the explosive episodes shaded |
| [`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md) result (`ds_radf`) | Only the episodes, one row per series, drawn as ranges, bars or a heatmap. This is the view for many series at once |
| `radf_*_distr()` result (`radf_distr`) | The simulated null distribution of the ADF/SADF/GSADF statistics |
| Any `sim_*()` series | The series itself |
| [`monitor()`](https://kvasilopoulos.github.io/exuber/reference/monitor.md), `monitor_*()` | Monitored statistic against its boundary, with markers for the end of training and for the alarm |
| `dating_*()`, [`radf_recovery()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery.md) | The series with vertical markers at the estimated break dates |
| [`rootstamp()`](https://kvasilopoulos.github.io/exuber/reference/rootstamp.md) | Estimated root and its confidence interval per episode |
| [`lbi_test()`](https://kvasilopoulos.github.io/exuber/reference/lbi_test.md), [`quantile_test()`](https://kvasilopoulos.github.io/exuber/reference/quantile_test.md), [`radf_sbz_union()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_union.md) | Statistic against critical value for each series |

The rest of this page covers the first three rows, which belong to the
[`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
workflow, and shows how to build your own plot from the tidied tables
when the defaults do not fit. The other methods take no options beyond
the object. They are described with their own methods:
[`vignette("monitoring")`](https://kvasilopoulos.github.io/exuber/articles/monitoring.md)
for the monitors and
[`vignette("dating-methods")`](https://kvasilopoulos.github.io/exuber/articles/dating-methods.md)
and
[`vignette("root-inference")`](https://kvasilopoulos.github.io/exuber/articles/root-inference.md)
for dating and root inference.

## The `radf()` plot

We simulate four series, one from each of the classic bubble data
generating processes in the package (see
[`vignette("simulation")`](https://kvasilopoulos.github.io/exuber/articles/simulation.md)),
and estimate them with one lag. The critical values depend on
`(n, lag)`, so we simulate them once and pass them to every call, as in
[`vignette("exuber")`](https://kvasilopoulos.github.io/exuber/articles/exuber.md):

``` r

sims <- data.frame(
  psy1 = sim_psy1(100, seed = 1),
  psy2 = sim_psy2(100, seed = 2),
  evans = sim_evans(100, seed = 3),
  blan = sim_blan(100, seed = 4)
)
est <- radf(sims, lag = 1)
cv <- radf_mc_cv(100, lag = 1, seed = 1)
```

``` r

autoplot(est, cv)
```

![](plotting_files/figure-html/autoplot-basic-1.png)

Only series that reject the null at the 5% level are drawn. The
arguments of
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
itself control what is plotted:

``` r

# Every series, whether or not it rejects
autoplot(est, cv, nonrejected = TRUE)
```

![](plotting_files/figure-html/autoplot-options-1.png)

``` r

# A subset, by name or position; the SADF sequence instead of the BSADF one
autoplot(est, cv, select_series = c("psy1", "evans"), option = "sadf")
```

![](plotting_files/figure-html/autoplot-subset-1.png)

The shading of the explosive episodes is a
[`geom_rect()`](https://ggplot2.tidyverse.org/reference/geom_tile.html)
layer. Inside each episode the statistic is also drawn in color wherever
it is above the critical value. An explosive rise (a positive `Signal`
in
[`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md))
is red and an explosive fall is blue. The statistic is the same for a
series and its mirror image, so the color is the only mark of the
direction. The `shade_opt` argument and the
[`shade()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md)
helper control both layers. `shade(highlight = FALSE)` keeps the bands
and drops the colored statistic, and `shade_opt = NULL` removes both:

``` r

autoplot(est, cv, select_series = "psy2",
         shade_opt = shade(fill = "pink", opacity = 0.3))
```

![](plotting_files/figure-html/autoplot-shade-1.png)

[`shade_exceedance()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md)
replaces the shaded bands with a fill between the critical value and the
statistic, so the plot shows how far the statistic rises above the
critical value during each episode. Like
[`shade()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md),
it fills only the dated episodes and respects `min_duration`:

``` r

autoplot(est, cv, select_series = "psy2", shade_opt = shade_exceedance())
```

![](plotting_files/figure-html/autoplot-exceedance-1.png)

The `display` argument chooses what to draw. `display = "series"` draws
the series itself instead of the statistic, with the same shading, and
colors the series over each episode. This is often easier to read for a
non-technical audience. `display = "both"` puts the series above its
statistic, so the reader sees the price path and the evidence for
explosiveness on one time axis:

``` r

autoplot(est, cv, select_series = "psy2", display = "series")
```

![](plotting_files/figure-html/autoplot-series-1.png)

``` r

autoplot(est, cv, select_series = "psy2", display = "both")
```

![](plotting_files/figure-html/autoplot-both-1.png)

The method for
[`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
objects reduces each series to its episodes:

``` r

datestamp(est, cv) %>%
  autoplot()
```

![](plotting_files/figure-html/autoplot-ds-1.png)

Each episode is a range from its start to its end. The dot marks its
`Peak`, the date at which the statistic is highest, and the number above
it is its length in periods. `style = "bar"` draws plain bars.
`style = "heatmap"` draws one cell per date, darker the further the
statistic is above its critical value, which shows when within an
episode the evidence for explosiveness is strongest.
`style = "original"` keeps the plain gray bars of exuber 1.x:

``` r

ds <- datestamp(est, cv)
autoplot(ds, style = "bar")
```

![](plotting_files/figure-html/autoplot-ds-styles-1.png)

``` r

autoplot(ds, style = "heatmap")
```

![](plotting_files/figure-html/autoplot-ds-styles-2.png)

``` r

autoplot(ds, style = "original")
```

![](plotting_files/figure-html/autoplot-ds-styles-3.png)

### Changing the appearance

Colors, line types and themes are handled by ggplot2.
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
maps the statistic and the critical value to `color`, `size` and
`linetype`, so the ggplot2 `scale_*_manual()` functions can override
them.
[`scale_exuber_manual()`](https://kvasilopoulos.github.io/exuber/reference/scale_exuber_manual.md)
sets all three at once.
[`theme_exuber()`](https://kvasilopoulos.github.io/exuber/reference/scale_exuber_manual.md)
is the default theme of the package, and it is exported so that you can
apply it to your own plots too:

``` r

autoplot(est, cv, select_series = "psy2") +
  scale_exuber_manual(color_values = c("grey40", "black"),
                      linetype_values = c(3, 1)) +
  theme_classic()
```

![](plotting_files/figure-html/autoplot-theme-1.png)

Arguments that
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
does not recognize are passed on to
[`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html),
so `scales = "free_y"`, `ncol` and `labeller` work directly.
[`?autoplot.radf_obj`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md)
has a labeller example that renames the facets.

### Titles and labels

The plots carry no title, subtitle, caption or axis titles by default.
The `labs` argument adds them. It takes a named list, which is passed to
[`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html).
[`theme_exuber()`](https://kvasilopoulos.github.io/exuber/reference/scale_exuber_manual.md)
hides the axis titles, and `labs` shows only the axes it names:

``` r

autoplot(est, cv, select_series = "psy2", labs = list(
  title = "An explosive episode in psy2",
  subtitle = "BSADF statistic against its 95% critical value",
  caption = "Monte Carlo critical values, 1000 replications",
  x = "Observation"
))
```

![](plotting_files/figure-html/autoplot-labs-1.png)

The same argument works for a
[`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
result. In the heatmap, `alpha` names the legend:

``` r

autoplot(datestamp(est, cv), style = "heatmap", labs = list(
  title = "Dated explosive episodes",
  alpha = "BSADF minus critical value"
))
```

![](plotting_files/figure-html/autoplot-ds-labs-1.png)

### All options at a glance

For a
[`radf()`](https://kvasilopoulos.github.io/exuber/reference/radf.md)
result, `autoplot(est, cv, ...)` takes:

| Argument | Values | Effect |
|----|----|----|
| `display` | `"statistic"` (default), `"series"`, `"both"` | Draw the test statistic, the series itself, or the series above its statistic |
| `option` | `"gsadf"` (default), `"sadf"` | Plot the BSADF or the BADF sequence, and date the episodes with it |
| `sig_lvl` | 90, 95 (default), 99 | The critical value drawn and used for dating |
| `select_series` | names or positions | Which series to draw |
| `nonrejected` | `FALSE` (default), `TRUE` | Also draw the series that do not reject |
| `min_duration` | integer, 0 by default | Shade only episodes at least this long |
| `trunc` | `TRUE` (default), `FALSE` | Drop the minimum window at the start of the sample |
| `shade_opt` | [`shade()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md) (default), [`shade_exceedance()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md), `NULL` | Shade the episodes, fill the area above the critical value, or neither |
| `labs` | `NULL` (default), a named list | Title, subtitle, caption and axis labels |
| `...` | [`facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html) arguments | For example `scales`, `ncol` or `labeller` |

[`shade()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md)
itself takes `fill` (rises, red by default), `fill_negative` (falls,
blue), `fill_ongoing` (episodes still running at the end of the sample),
`opacity`, `highlight` (`FALSE` keeps the bands and drops the colored
statistic), and `col` and `col_negative`, the colors of the statistic
above the critical value, which follow `fill` and `fill_negative` unless
you set them.
[`shade_exceedance()`](https://kvasilopoulos.github.io/exuber/reference/autoplot.radf_obj.md)
takes `fill`, `fill_negative` and `opacity`. It fills rises red and
falls blue, in the colors of the statistic at an opacity of 0.8.

For a
[`datestamp()`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)
result, `autoplot(ds, ...)` takes `trunc` and `labs` as above, and:

| Argument | Values | Effect |
|----|----|----|
| `style` | `"range"` (default), `"bar"`, `"heatmap"`, `"original"` | Ranges with end caps, the peak and the length. Plain bars with the peak. One cell per date, darker where the statistic is further above its critical value. Or the gray bars of exuber 1.x |
| `col`, `col_negative` | colors, red and blue by default (gray for `"original"`) | Episodes with a positive or a negative `Signal` |
| `col_ongoing` | `NULL` (default) or a color | Episodes still running at the end of the sample. By default they keep the color of their `Signal` and end in an arrow |
| `col_peak` | near-black (default), a color, or `NULL` | The marker at the `Peak` of each episode. `NULL` drops it. The heatmap and the original style have none |
| `linewidth` | number | Thickness of the ranges and bars |

## Building your own plot

When the default layout does not suit you, skip
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
and start from the table it is built on.
[`augment_join()`](https://kvasilopoulos.github.io/exuber/reference/augment_join.md)
joins the full statistic sequences of a `radf_obj` with the
critical-value sequences of a `radf_cv`. It returns one row per
observation, series, statistic and significance level, which ggplot2 can
use as it is:

``` r

joined <- augment_join(est, cv)
joined
#> # A tibble: 1,920 × 8
#>      key index id     data stat   tstat sig    crit
#>    <int> <dbl> <fct> <dbl> <fct>  <dbl> <fct> <dbl>
#>  1    21    21 psy1   126. badf  -1.05  90    -0.44
#>  2    22    22 psy1   132. badf  -0.630 90    -0.44
#>  3    23    23 psy1   137. badf  -0.289 90    -0.44
#>  4    24    24 psy1   138. badf  -0.350 90    -0.44
#>  5    25    25 psy1   124. badf  -1.41  90    -0.44
#>  6    26    26 psy1   129. badf  -1.23  90    -0.44
#>  7    27    27 psy1   128. badf  -1.28  90    -0.44
#>  8    28    28 psy1   127. badf  -1.36  90    -0.44
#>  9    29    29 psy1   117. badf  -1.68  90    -0.44
#> 10    30    30 psy1   114. badf  -1.77  90    -0.44
#> # ℹ 1,910 more rows
```

``` r

joined %>%
  ggplot(aes(x = index)) +
  geom_line(aes(y = tstat)) +
  geom_line(aes(y = crit), linetype = 2) +
  facet_grid(sig + stat ~ id, scales = "free_y") +
  theme_exuber()
```

![](plotting_files/figure-html/custom-facet-1.png)

[`tidy_join()`](https://kvasilopoulos.github.io/exuber/reference/tidy_join.md)
is the scalar counterpart, with one row per series and statistic, which
is the table that [`summary()`](https://rdrr.io/r/base/summary.html)
prints. Calling
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) or
[`augment()`](https://generics.r-lib.org/reference/augment.html) on
either object alone returns the two halves before they are joined. The
first part of this page describes the full pipeline.

## Distributions

The `radf_*_distr()` functions are the counterparts of the
critical-value functions. They return the whole simulated null
distribution instead of its quantiles, and they have their own
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
method:

``` r

distr <- radf_mc_distr(n = 100, nrep = 1000, seed = 1)
autoplot(distr)
```

![](plotting_files/figure-html/distr-1.png)

As elsewhere, [`tidy()`](https://generics.r-lib.org/reference/tidy.html)
returns the underlying table, so an empirical CDF or any other summary
takes only a few lines of ggplot2:

``` r

distr %>%
  tidy() %>%
  tidyr::pivot_longer(everything(), names_to = "statistic") %>%
  ggplot(aes(value, color = statistic)) +
  stat_ecdf() +
  geom_hline(yintercept = 0.95, linetype = 2) +
  labs(title = "Empirical CDF of the null distributions", y = NULL) +
  theme_exuber()
```

![](plotting_files/figure-html/ecdf-1.png)

## Which to reach for

- For a quick look at which series are explosive and when, use
  `autoplot(est, cv)`. Add `nonrejected = TRUE` to include the series
  that do not reject.
- To show the series itself with the episodes shaded, for a
  non-technical reader, use `autoplot(est, cv, display = "series")`, or
  `display = "both"` to keep the statistic underneath.
- To show only the episodes of many series, use
  `autoplot(datestamp(est, cv))`. Add `style = "heatmap"` to show where
  within each episode the evidence is strongest.
- For a figure in a paper or a report, add a title and axis labels with
  `labs = list(...)`.
- For cosmetic changes, keep
  [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  and add ggplot2 layers, scales or a theme. Use
  [`scale_exuber_manual()`](https://kvasilopoulos.github.io/exuber/reference/scale_exuber_manual.md)
  to style the statistic and the critical value.
- For a different layout altogether, build your own plot from
  `augment_join(est, cv)`.
