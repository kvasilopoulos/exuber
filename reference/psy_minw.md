# Helper functions in accordance to PSY(2015)

`psy_minw` and `psy_ds` use the rules of thumb proposed by Phillips et
al. (2015) to compute the minimum window size and the minimum duration
of an episode of exuberance, respectively.

## Usage

``` r
psy_minw(n)

psy_ds(n, rule = 1, delta = 1)
```

## Arguments

- n:

  A positive integer. The sample size.

- rule:

  Rule to compute the minimum duration of an episode (default: rule = 1,
  where T denotes the sample size). Rule 1 corresponds to log(T), while
  rule 2 to log(T)/T.

- delta:

  Frequency-dependent parameter (default; delta = 1). See details.

## Value

`psy_minw`: a single integer, the minimum window length. `psy_ds`: with
`rule = 1`, a single integer, the minimum episode duration in
observations (the value to pass to `min_duration`). With `rule = 2`, the
same minimum as a fraction of the sample.

## Details

For the minimum duration period, `psy_ds` allows the user to choose from
two rules:

\$\$\text{rule}\_1 = \delta \log(n) \quad \text{and} \quad
\text{rule}\_2 = \delta \log(n)/n\$\$

`delta ` depends on the frequency of the data and the minimal duration
condition.

The two rules describe one threshold. Rule 1 counts observations and
rule 2 gives the share of the sample that PSY (2015) write as
\\\hat{r}\_e + \delta \log(T)/T\\. Rule 2 is not rounded, because a
rounded share is 0 for every sample size.

## Settings of the authors

`psy_minw` is the rule that Phillips, Shi & Yu (2015) recommend in
Section 2.3. Their application uses it (90 of 1680 months) and checks
the results with windows of 36, 48 and 60 months. `psy_ds` is their
minimum duration \\\delta \log(T)\\, rounded to a whole number. They let
`delta` depend on the frequency of the data. For a minimum of one year
in a sample of 30 years they give 0.7 for yearly and 5 for monthly data
(footnote 10).

## References

Phillips, P. C. B., Shi, S., & Yu, J. (2015). Testing for Multiple
Bubbles: Historical Episodes of Exuberance and Collapse in the S&P 500.
International Economic Review, 56(4), 1043-1078.
[doi:10.1111/iere.12132](https://doi.org/10.1111/iere.12132)

## Examples

``` r
psy_minw(100)
#> [1] 19
psy_ds(100)
#> [1] 5
```
