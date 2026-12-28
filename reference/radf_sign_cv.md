# Monte Carlo Critical Values for the Sign-Based Test

Simulates the asymptotic null distribution of the statistic of
[`radf_sign`](https://kvasilopoulos.github.io/exuber/reference/radf_sign.md).
By Theorem 2 of Harvey, Leybourne & Zu (2020), this distribution does
not depend on the volatility process at all (exact invariance). Like
[`radf_tt_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md),
and unlike
[`radf_wb_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md),
it therefore does not have to be recomputed for each dataset. A large
`n` with the default `nrep` approximates the `T -> Inf` limit of the
paper.

## Usage

``` r
radf_sign_cv(n, minw = NULL, nrep = 2000L, seed = NULL)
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

## Value

An object of class `radf_cv`/`sign_cv`/`mc_cv` with the same structure
as
[`radf_mc_cv`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md).

## Details

You can check `sadf_cv` (single-supremum, `r1 = 0` fixed) against the
asymptotic (`T = Inf`) sPWY values in Table 1 of the paper. For
`minw/n = 0.1`, the values at (10%, 5%, 1%) are (2.410, 2.734, 3.248).
`gsadf_cv` (double-supremum) corresponds to the sPSY row: (2.933, 3.180,
3.655).

## Settings of the authors

Harvey, Leybourne & Zu (2020, Table 1) use 2000 replications, as here,
and a minimum window of 10 percent of the sample. The call is
`radf_sign_cv(n, minw = floor(0.1 * n))`. The default minimum window of
exuber is
[`psy_minw`](https://kvasilopoulos.github.io/exuber/reference/psy_minw.md).

## Status

**\[experimental\]**

## References

Harvey, D. I., Leybourne, S. J., & Zu, Y. (2020). Sign-based unit root
tests for explosive financial bubbles in the presence of
deterministically time-varying volatility. Econometric Theory, 36(1),
122-169.

## See also

Other critical values:
[`radf_common_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_common_cv.md),
[`radf_mc_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_mc_cv.md),
[`radf_recovery_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_recovery_cv.md),
[`radf_sb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sb_cv.md),
[`radf_sbz_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sbz_cv.md),
[`radf_sign_dm_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_sign_dm_cv.md),
[`radf_tt_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_tt_cv.md),
[`radf_wb_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_cv.md),
[`radf_wb_ps_cv()`](https://kvasilopoulos.github.io/exuber/reference/radf_wb_ps_cv.md)

## Examples

``` r
# \donttest{
cv <- radf_sign_cv(n = 200, minw = 20)
tidy(cv)
#> # A tibble: 3 × 4
#>   sig     adf  sadf gsadf
#>   <fct> <dbl> <dbl> <dbl>
#> 1 90    0.868  2.41  3.44
#> 2 95    1.20   2.75  3.94
#> 3 99    2.07   3.56  5.01
# }
```
