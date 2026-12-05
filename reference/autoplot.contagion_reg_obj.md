# Plot method for contagion_reg() output

Draws two panels against the sample fraction \\r\\. The top panel shows
the rolling AR(1) coefficients of the core series and of `y`, which are
the inputs of the regression. The bottom panel shows the estimated
contagion coefficient \\\delta_2(r)\\. Both panels carry a dotted line
at 1, which marks a unit root in the top panel and one-for-one
transmission in the bottom panel, so the level of each curve can be read
against it.

## Usage

``` r
# S3 method for class 'contagion_reg_obj'
autoplot(object, ...)
```

## Arguments

- object:

  An object of class `contagion_reg_obj`, the output of
  [`contagion_reg`](https://kvasilopoulos.github.io/exuber/reference/contagion_reg.md).

- ...:

  Further arguments passed to methods. Not used.

## Value

A [ggplot](https://ggplot2.tidyverse.org/reference/ggplot.html)

## See also

[`contagion_reg`](https://kvasilopoulos.github.io/exuber/reference/contagion_reg.md)
