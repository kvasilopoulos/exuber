# Monte Carlo Critical Values

`radf_mc_cv` computes Monte Carlo critical values for the recursive unit
root tests. `radf_mc_distr` computes the simulated distribution.

## Usage

``` r
radf_mc_cv(n, minw = NULL, nrep = 1000L, seed = NULL, lag = 0)

radf_mc_distr(n, minw = NULL, nrep = 1000L, seed = NULL, lag = 0)
```

## Arguments

- n:

  A positive integer. The sample size.

- minw:

  A positive integer. The minimum window size (default = \\(0.01 +
  1.8/\sqrt{T})T\\, where T denotes the sample size).

- nrep:

  A positive integer. The number of Monte Carlo simulations.

- seed:

  An object specifying if and how the random number generator (rng)
  should be initialized. It is either NULL or an integer, which is
  passed to `set.seed` before the simulation. If you set it, the value
  is saved as the "seed" attribute of the returned value. The default,
  NULL, leaves the state of the rng unchanged and returns .Random.seed
  as the "seed" attribute. Results are reproducible across the parallel
  and the non-parallel option when you use the same seed.

- lag:

  A non-negative integer. Number of lags in the auxiliary regression, as
  in [`radf`](https://kvasilopoulos.github.io/exuber/reference/radf.md).

## Value

For `radf_mc_cv`, a list with the critical values for the ADF, BADF,
BSADF and GSADF test statistics. For `radf_mc_distr`, a list with the
ADF, SADF and GSADF distributions.

## Settings of the authors

Phillips, Shi & Yu (2015) simulate random walks with standard normal
errors and use 2000 replications (Tables 1 and 8). The critical values
that exuber downloads by default also come from 2000 replications.
`radf_mc_cv()` uses 1000 to save time, so the call for their setting is
`radf_mc_cv(n, nrep = 2000)`. Their random walk has a drift of `1/T` in
each period and ours has none. As in the paper, the critical value for
the `bsadf` sequence at each date is that of the SADF statistic for the
observations up to that date. Phillips, Wu & Yu (2011) use 10000
replications and a minimum window of 10% of the sample, which is
`radf_mc_cv(n, minw = floor(0.1 * n), nrep = 10000)`.

## See also

[`radf_wb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md)
for wild bootstrap critical values and
[`radf_sb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md)
for sieve bootstrap critical values

Other critical values:
[`radf_common_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md),
[`radf_recovery_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery_cv.md),
[`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md),
[`radf_sbz_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_cv.md),
[`radf_sign_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_cv.md),
[`radf_sign_dm_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md),
[`radf_tt_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md),
[`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md),
[`radf_wb_ps_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md)

## Examples

``` r
# \donttest{
# Default minimum window
mc <- radf_mc_cv(n = 100)

tidy(mc)
#> # A tibble: 3 × 4
#>   sig       adf  sadf gsadf
#>   <fct>   <dbl> <dbl> <dbl>
#> 1 90    -0.361  0.934  1.65
#> 2 95    -0.0162 1.28   1.94
#> 3 99     0.600  1.92   2.43

# Change the minimum window and the number of simulations
mc2 <- radf_mc_cv(n = 100, nrep = 600, minw = 20)

tidy(mc2)
#> # A tibble: 3 × 4
#>   sig       adf  sadf gsadf
#>   <fct>   <dbl> <dbl> <dbl>
#> 1 90    -0.439   1.01  1.63
#> 2 95    -0.0583  1.30  1.91
#> 3 99     0.413   1.84  2.55

mdist <- radf_mc_distr(n = 100, nrep = 1000)

autoplot(mdist)


# Apply the critical values to actual data
rsim_data <- radf(sim_data, minw = 20)
autoplot(rsim_data, cv = mc2)

# }
```
