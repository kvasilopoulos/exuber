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

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with one row for each dated episode and the columns `id`, `Start`,
`Peak`, `End`, `Duration`, `Signal` and `Ongoing`. A panel result has no
`Peak` or `Signal`. With no episodes the table has these columns and no
rows.

## Examples

``` r
# \donttest{
rsim_data <- radf(sim_data)
ds_data <- datestamp(rsim_data)

# One row per detected explosive episode, across all series
tidy(ds_data)
#> # A tibble: 8 × 7
#>   id    Start  Peak   End Duration Signal   Ongoing
#>   <fct> <dbl> <dbl> <dbl>    <dbl> <chr>    <lgl>  
#> 1 psy1     44    48    56       12 positive FALSE  
#> 2 psy2     23    40    41       18 positive FALSE  
#> 3 psy2     62    70    71        9 positive FALSE  
#> 4 evans    20    20    21        1 positive FALSE  
#> 5 evans    44    44    45        1 positive FALSE  
#> 6 evans    66    67    68        2 positive FALSE  
#> 7 blan     34    36    37        3 positive FALSE  
#> 8 blan     84    86    87        3 positive FALSE  

# Pass the table to ggplot2 if the default layout of autoplot() does not suit you
library(ggplot2)
tidy(ds_data) %>%
  ggplot(aes(y = id)) +
  geom_segment(aes(x = Start, xend = End, yend = id), linewidth = 3)

# }
```
