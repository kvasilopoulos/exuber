# Plotting a `ds_radf` object

Takes a `ds_radf` object and returns a ggplot2 object with a
[geom_segment](https://ggplot2.tidyverse.org/reference/geom_segment.html)
layer.

## Usage

``` r
# S3 method for class 'ds_radf'
autoplot(object, trunc = TRUE, ...)
```

## Arguments

- object:

  An object of class `ds_radf`. The output of
  [`datestamp`](https://kvasilopoulos.github.io/exuber/reference/datestamp.md)

- trunc:

  Whether to remove the period of the minimum window from the plot
  (default = TRUE).

- ...:

  Further arguments passed to the segment layer: `col` (the colour of
  the episodes with a positive `Signal`, default "grey75"),
  `col_negative` (episodes with a negative `Signal`), `col_ongoing`
  (episodes still running at the end of the sample), `col_peak` (the
  colour of a marker at the `Peak` of each episode; `NULL`, the default,
  draws no marker, and a panel has no `Peak`) and `linewidth` (the
  thickness of the bars, default 3).

## Value

[ggplot](https://ggplot2.tidyverse.org/reference/ggplot.html)

## Examples

``` r
# \donttest{

sim_data_wdate %>%
  radf() %>%
  datestamp() %>%
  autoplot()
#> Using `date` as index variable.
#> Using precomputed critical values for `cv`.


# Change the colour manually
sim_data_wdate %>%
  radf() %>%
  datestamp() %>%
  autoplot() +
  ggplot2::scale_colour_manual(values = rep("black", 4))
#> Using `date` as index variable.


# Mark the peak of each episode
sim_data_wdate %>%
  radf() %>%
  datestamp() %>%
  autoplot(col_peak = "black")
#> Using `date` as index variable.

# }
```
