# Tidy into a joint model

Tidy or augment and then join objects of class `radf_obj` and `radf_cv`.
The `radf_cv` is the object of reference. For example, if you provide
panel critical values, the function returns the panel test statistic.

## Usage

``` r
# S3 method for class 'radf_obj'
tidy_join(x, y = NULL, ...)
```

## Arguments

- x:

  An object of class `radf_obj`.

- y:

  An object of class `radf_cv`. The output will depend on the type of
  critical value.

- ...:

  Further arguments passed to methods. Not used.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
in long format, with one row for each series, statistic and significance
level, holding the test statistic and its critical value. With panel
critical values it holds the panel statistic.

## Details

`tidy_join` also calls `augment_join` when `cv` is of class `sb_cv`.

## Examples

``` r
# \donttest{
rsim_data <- radf(sim_data, minw = 20)
cv <- radf_wb_cv(sim_data, minw = 20)

# One row per series/statistic, statistic and critical value side by side
tidy_join(rsim_data, cv)
#> # A tibble: 45 × 5
#>    id    stat  tstat sig     crit
#>    <fct> <fct> <dbl> <fct>  <dbl>
#>  1 psy1  adf   -2.46 90    -0.547
#>  2 psy1  adf   -2.46 95    -0.336
#>  3 psy1  adf   -2.46 99     0.120
#>  4 psy1  sadf   1.95 90     1.54 
#>  5 psy1  sadf   1.95 95     2.14 
#>  6 psy1  sadf   1.95 99     2.78 
#>  7 psy1  gsadf  5.19 90     2.72 
#>  8 psy1  gsadf  5.19 95     3.18 
#>  9 psy1  gsadf  5.19 99     4.61 
#> 10 psy2  adf   -2.86 90    -0.668
#> # ℹ 35 more rows

# summary() and diagnostics() are themselves built on top of tidy_join()
summary(rsim_data, cv = cv)
#> 
#> ── Summary (minw = 20, lag = 0) ──────────────── Wild Bootstrap (nboot = 500) ──
#> 
#> psy1 :
#> # A tibble: 3 × 5
#>   stat  tstat   `90`   `95`  `99`
#>   <fct> <dbl>  <dbl>  <dbl> <dbl>
#> 1 adf   -2.46 -0.547 -0.336 0.120
#> 2 sadf   1.95  1.54   2.14  2.78 
#> 3 gsadf  5.19  2.72   3.18  4.61 
#> 
#> psy2 :
#> # A tibble: 3 × 5
#>   stat  tstat   `90`   `95`   `99`
#>   <fct> <dbl>  <dbl>  <dbl>  <dbl>
#> 1 adf   -2.86 -0.668 -0.510 -0.112
#> 2 sadf   7.88  3.05   3.68   4.85 
#> 3 gsadf  7.88  4.04   4.60   6.26 
#> 
#> evans :
#> # A tibble: 3 × 5
#>   stat  tstat   `90`   `95`    `99`
#>   <fct> <dbl>  <dbl>  <dbl>   <dbl>
#> 1 adf   -5.83 -0.574 -0.392 -0.0365
#> 2 sadf  -2.73  4.97   7.06   9.82  
#> 3 gsadf  5.47  7.61   9.33  12.7   
#> 
#> div :
#> # A tibble: 3 × 5
#>   stat  tstat   `90`   `95`  `99`
#>   <fct> <dbl>  <dbl>  <dbl> <dbl>
#> 1 adf   -1.95 -0.387 0.0591 0.576
#> 2 sadf   1.11  1.02  1.31   1.73 
#> 3 gsadf  1.11  1.68  1.97   2.61 
#> 
#> blan :
#> # A tibble: 3 × 5
#>   stat  tstat   `90`   `95`  `99`
#>   <fct> <dbl>  <dbl>  <dbl> <dbl>
#> 1 adf   -5.15 -0.343 -0.150 0.274
#> 2 sadf   3.93  3.03   4.47  6.90 
#> 3 gsadf 11.0   5.50   7.47  9.68 
#> 
# }
```
