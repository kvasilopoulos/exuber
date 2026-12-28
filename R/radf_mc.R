#
#' @importFrom rlang is_scalar_atomic
radf_mc_ <- function(n, minw, nrep, seed = NULL, lag = 0) {
  if (!is.null(dim(n))) {
    message_glue("Did you use `data` instead of `n`? Using `NROW(n)` instead.")
    n <- NROW(n)
  }
  assert_n(n)
  assert_positive_int(n, greater_than = 5)
  assert_positive_int(nrep)
  minw <- minw %||% psy_minw(n)
  assert_positive_int(minw, greater_than = 2)
  assert_positive_int(lag, strictly = FALSE)

  # Driftless random walks y = cumsum(N(0, 1)), one column of radf()
  # statistics per replication (exubercore::radf_mc()).
  set_rng(seed)
  nthreads <- sim_threads()
  results <- radf_mc_cpp(n, minw, nrep, lag, sim_seed(), nthreads)

  n_minw <- n - minw - lag

  adf_crit <- results[n_minw + 1, ]
  sadf_crit <- results[n_minw + 2, ]
  gsadf_crit <- results[n_minw + 3, ]

  badf_crit <- results[1:n_minw, ]
  bsadf_crit <- results[-c(1:(n_minw + 3)), ]

  list(
    adf = adf_crit,
    sadf = sadf_crit,
    gsadf = gsadf_crit,
    badf = badf_crit,
    bsadf = bsadf_crit
  ) %>%
    add_attr(
      index = 1:n,
      method = "Monte Carlo",
      n = n,
      minw = minw,
      iter = nrep,
      lag = lag,
      seed = get_rng_state(seed),
      parallel = nthreads > 1
    )
}

#'  Monte Carlo Critical Values
#'
#' \code{radf_mc_cv} computes Monte Carlo critical values for the recursive unit
#' root tests. \code{radf_mc_distr} computes the simulated distribution.
#'
#' @inheritParams radf
#' @param n A positive integer. The sample size.
#' @param nrep A positive integer. The number of Monte Carlo simulations.
#' @param lag A non-negative integer. Number of lags in the auxiliary
#' regression, as in \code{\link{radf}}.
#' @param seed An object specifying if and how the random number generator (rng)
#' should be initialized. It is either NULL or an integer, which is passed to
#' `set.seed` before the simulation. If you set it, the value is saved as the
#' "seed" attribute of the returned value. The default, NULL, leaves the state of
#' the rng unchanged and returns .Random.seed as the "seed" attribute. Results are
#' reproducible across the parallel and the non-parallel option when you use the
#' same seed.
#'
#' @return For \code{radf_mc_cv}, a list with the critical values for the ADF,
#' BADF, BSADF and GSADF test statistics. For \code{radf_mc_distr}, a list with
#' the ADF, SADF and GSADF distributions.
#'
#' @section Settings of the authors:
#' Phillips, Shi & Yu (2015) simulate random walks with standard normal errors and
#' use 2000 replications (Tables 1 and 8). The critical values that exuber
#' downloads by default also come from 2000 replications. \code{radf_mc_cv()} uses
#' 1000 to save time, so the call for their setting is
#' \code{radf_mc_cv(n, nrep = 2000)}. Their random walk has a drift of \code{1/T} in
#' each period and ours has none. As in the paper, the critical value for the
#' \code{bsadf} sequence at each date is that of the SADF statistic for the
#' observations up to that date. Phillips, Wu & Yu (2011) use 10000 replications and
#' a minimum window of 10% of the sample, which is
#' \code{radf_mc_cv(n, minw = floor(0.1 * n), nrep = 10000)}.
#'
#' @seealso \code{\link{radf_wb_cv}} for wild bootstrap critical values and
#' \code{\link{radf_sb_cv}} for sieve bootstrap critical values
#'
#' @importFrom stats quantile rnorm runif
#' @importFrom lubridate is.Date
#' @importFrom purrr detect_index
#' @family critical values
#' @export
#'
#' @examples
#' \donttest{
#' # Default minimum window
#' mc <- radf_mc_cv(n = 100)
#'
#' tidy(mc)
#'
#' # Change the minimum window and the number of simulations
#' mc2 <- radf_mc_cv(n = 100, nrep = 600, minw = 20)
#'
#' tidy(mc2)
#'
#' mdist <- radf_mc_distr(n = 100, nrep = 1000)
#'
#' autoplot(mdist)
#'
#' # Apply the critical values to actual data
#' rsim_data <- radf(sim_data, minw = 20)
#' autoplot(rsim_data, cv = mc2)
#' }
radf_mc_cv <- function(n, minw = NULL, nrep = 1000L, seed = NULL, lag = 0) {
  pcnt <- c(0.9, 0.95, 0.99)

  results <- radf_mc_(n, minw = minw, nrep = nrep, seed = seed, lag = lag)

  adf_crit <- quantile_narm(results$adf, probs = pcnt, drop = FALSE)
  sadf_crit <- quantile_narm(results$sadf, probs = pcnt, drop = FALSE)
  gsadf_crit <- quantile_narm(results$gsadf, probs = pcnt, drop = FALSE)

  bsadf_crit <- apply(results$badf, 2, cummax) %>%
    apply(1, quantile_narm, probs = pcnt) %>%
    t()
  # values taken from PWY
  asy_adf_crit <- rep(
    c(-0.44, -0.08, 0.6),
    each = nrow(bsadf_crit)
  )
  badf_crit <- matrix(
    asy_adf_crit,
    ncol = 3,
    dimnames = list(NULL, paste0(pcnt * 100, "%"))
  )

  list(
    adf_cv = adf_crit,
    sadf_cv = sadf_crit,
    gsadf_cv = gsadf_crit,
    badf_cv = badf_crit,
    bsadf_cv = bsadf_crit
  ) %>%
    inherit_attrs(results) %>%
    add_class("radf_cv", "mc_cv")
}

#' @rdname radf_mc_cv
#' @inheritParams radf_mc_cv
#' @export
radf_mc_distr <- function(n, minw = NULL, nrep = 1000L, seed = NULL, lag = 0) {
  results <- radf_mc_(n, minw = minw, nrep = nrep, seed = seed, lag = lag)

  list(
    adf_distr = results$adf,
    sadf_distr = results$sadf,
    gsadf_distr = results$gsadf
  ) %>%
    inherit_attrs(results) %>%
    add_class("radf_distr", "mc_distr")
}
