# Tidy a `radf_distr` object

Summarizes the information in a `radf_distr` object.

## Usage

``` r
# S3 method for class 'radf_distr'
tidy(x, ...)
```

## Arguments

- x:

  An object of class `radf_distr`.

- ...:

  Further arguments passed to methods. Not used.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)

## Examples

``` r
# \donttest{
mdist <- radf_mc_distr(n = 100, nrep = 1000)

tidy(mdist)
#> # A tibble: 1,000 × 3
#>       adf   sadf   gsadf
#>     <dbl>  <dbl>   <dbl>
#>  1 -2.18  -0.718  0.380 
#>  2 -2.76  -0.957  0.954 
#>  3 -1.70   1.70   2.16  
#>  4 -0.737  0.630  0.772 
#>  5 -1.38   1.77   1.96  
#>  6 -1.33   0.582  0.935 
#>  7 -2.74  -1.45   1.24  
#>  8 -2.86  -1.89  -0.0522
#>  9 -1.61  -0.494  0.533 
#> 10 -0.793  0.977  1.44  
#> # ℹ 990 more rows

# Plot the resulting statistic distributions
autoplot(mdist)

# }
```
