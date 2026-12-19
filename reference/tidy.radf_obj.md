# Tidy a `radf_obj` object

Summarizes the information in a `radf_obj` object.

## Usage

``` r
# S3 method for class 'radf_obj'
tidy(x, format = c("wide", "long"), panel = FALSE, ...)
```

## Arguments

- x:

  An object of class `radf_obj`.

- format:

  Long or wide format (default = "wide").

- panel:

  If TRUE then returns the panel statistics

- ...:

  Further arguments passed to methods. Not used.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)

## Examples

``` r
# \donttest{
dta <- data.frame(psy1 = sim_psy1(n = 100), psy2 = sim_psy2(n = 100))

rfd <- radf(dta)

# Get the test statistic
tidy(rfd)
#> # A tibble: 2 × 4
#>   id      adf  sadf gsadf
#>   <fct> <dbl> <dbl> <dbl>
#> 1 psy1  -1.38 0.177  1.86
#> 2 psy2  -1.55 4.31   4.31

# Get the test statisticsequences
augment(rfd)
#> # A tibble: 162 × 6
#>      key index id     data   badf  bsadf
#>    <int> <dbl> <chr> <dbl>  <dbl>  <dbl>
#>  1    20    20 psy1   123. -1.92  -1.92 
#>  2    20    20 psy2   102. -2.53  -2.53 
#>  3    21    21 psy1   116. -2.03  -2.03 
#>  4    21    21 psy2   114. -1.68  -1.50 
#>  5    22    22 psy1   123. -2.08  -1.72 
#>  6    22    22 psy2   120. -0.847 -0.734
#>  7    23    23 psy1   114. -2.20  -1.81 
#>  8    23    23 psy2   123. -0.520 -0.472
#>  9    24    24 psy1   113. -2.22  -1.80 
#> 10    24    24 psy2   125. -0.307 -0.124
#> # ℹ 152 more rows

# Get the panel test statistic
tidy(rfd, panel = TRUE)
#> # A tibble: 1 × 1
#>   gsadf_panel
#>         <dbl>
#> 1        1.58
# }
```
