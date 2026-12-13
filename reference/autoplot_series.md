# Create a complete ggplot appropriate to a particular data type

`autoplot_series()` draws the series of an object with its shaded
episodes, in place of the test statistic that
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws. It is the S3 generic that other classes and packages can extend.

## Usage

``` r
autoplot_series(object, ...)
```

## Arguments

- object:

  an object, whose class will determine the behaviour of autoplot_series

- ...:

  other arguments passed to specific methods

## Value

A [`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object, produced by the method.

## See also

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
