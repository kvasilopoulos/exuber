# Retrieve/Replace series names

Retrieve or replace the series names of an object.

## Usage

``` r
series_names(x, ...)

series_names(x) <- value

# S3 method for class 'radf_obj'
series_names(x) <- value

# S3 method for class 'wb_cv'
series_names(x) <- value

# S3 method for class 'sb_cv'
series_names(x) <- value
```

## Arguments

- x:

  An object.

- ...:

  Further arguments passed to methods.

- value:

  An ordered vector of the same length as the "index" attribute of x.

## Value

A character vector of series names. The replacement form returns the
modified object.

## Examples

``` r
# \donttest{
rfd <- radf(sim_data)
series_names(rfd)
#> [1] "psy1"  "psy2"  "evans" "div"   "blan" 

# Rename the series, which carries through to the facet labels of tidy() and autoplot()
series_names(rfd) <- c("Bubble A", "Bubble B", "Bubble C", "Bubble D", "Bubble E")
series_names(rfd)
#> [1] "Bubble A" "Bubble B" "Bubble C" "Bubble D" "Bubble E"
tidy(rfd)
#> # A tibble: 5 × 4
#>   id         adf  sadf gsadf
#>   <fct>    <dbl> <dbl> <dbl>
#> 1 Bubble A -2.46  1.95  5.19
#> 2 Bubble B -2.86  7.88  7.88
#> 3 Bubble C -5.83  5.28  5.99
#> 4 Bubble D -1.95  1.11  1.34
#> 5 Bubble E -5.15  3.93 11.0 
autoplot(rfd)
#> Error: Cannot reach the critical-value store (cannot open URL 'https://exuber.up.railway.app/crit2/0/100': HTTP status was '500 Internal Server Error'). Check your network connection and try again.
# }

# Simulate bubble processes
dta <- data.frame(psy1 = sim_psy1(n = 100), psy2 = sim_psy2(n = 100))

rfd <- radf(dta)

series_names(rfd) <- c("OneBubble", "TwoBubbles")
```
