# Tidy a `ds_radf` object

Summarizes information about `ds_radf` object.

## Usage

``` r
# S3 method for class 'ds_radf'
tidy(x, ...)
```

## Arguments

- x:

  An object of class `ds_radf`.

- ...:

  Further arguments passed to methods. Not used.

## Examples

``` r
# \donttest{
rsim_data <- radf(sim_data)
ds_data <- datestamp(rsim_data)
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.

# One row per detected explosive episode, across all series
tidy(ds_data)
#> Error: object 'ds_data' not found

# Pass the table to ggplot2 if the default layout of autoplot() does not suit you
library(ggplot2)
tidy(ds_data) %>%
  ggplot(aes(y = id)) +
  geom_segment(aes(x = Start, xend = End, yend = id), linewidth = 3)
#> Error: object 'ds_data' not found
# }
```
