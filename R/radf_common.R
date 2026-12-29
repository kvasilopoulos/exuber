# Common-bubble detection via PCA + PSY. Chen, Y., Phillips, P.C.B. & Shi, S.
# (2023, J. Financial Econometrics 21(4), 989-1063; open working paper:
# Cowles Foundation DP 2251).
#
# Theorem 4.3 of the paper states the PSY statistic computed on the panel's
# first principal component has a limiting null distribution "identical to
# that of the original PSY statistic" -- so, unlike a genuinely new
# statistic (SBZ, STADF), this needs no new critical-value machinery at
# all: PCA down to one series, then call exuber's own radf()/radf_mc_cv()
# unmodified. (The paper's own finite-sample simulations still use
# simulated, not asymptotic, critical values for small N -- exactly what
# radf_mc_cv() already computes for any given (n, minw), so this carries
# over directly, not just asymptotically.)

#' Common-Bubble Detection via PCA + PSY
#'
#' \code{radf_common} tests for a bubble that is common to a panel of series (Chen,
#' Phillips & Shi, 2023). It extracts the first principal component of the panel
#' and runs the ordinary \code{\link{radf}} test on it. The output is an ordinary
#' \code{radf_obj}, so every downstream method (\code{tidy()}, \code{autoplot()},
#' \code{datestamp()} and so on) works on it without further effort.
#'
#' @details
#' The critical values depend on what the series have in common when there is no
#' bubble. In the null model of the paper one I(1) factor drives the whole panel, and
#' Theorem 4.3 states that the limit of the statistic is then that of the standard
#' PSY statistic, which is what \code{\link{radf_mc_cv}} simulates. The null model of
#' \code{\link{radf_common_cv}} is a panel of independent random walks. The first
#' principal component then picks up movements that the series share by chance, and
#' the critical values grow with the panel width \code{N}. At \code{N = 100} they are
#' more than double those of \code{\link{radf_mc_cv}}. We recommend
#' \code{\link{radf_common_cv}} when the series may be unrelated, because the values
#' of \code{\link{radf_mc_cv}} are then much too low. For a panel that is known to
#' share a stochastic trend \code{\link{radf_common_cv}} is conservative.
#'
#' @inheritParams radf
#' @param r Number of principal components to extract (default 1, which the paper
#' recommends as "sufficient... for the purpose of bubble identification"). Only the
#' first is used for detection. The others are returned for inspection in the
#' \code{"prcomp"} attribute.
#'
#' @return A \code{radf_obj} (see \code{\link{radf}}) computed on the first principal
#' component of the panel, with the fitted \code{prcomp} object attached as an
#' attribute (\code{attr(x, "prcomp")}).
#'
#' @references Chen, Y., Phillips, P. C. B., & Shi, S. (2023). Common
#' Bubble Detection in Large Dimensional Financial Systems. Journal of
#' Financial Econometrics, 21(4), 989-1063.
#'
#' @seealso \code{\link{radf}} for the underlying test, which is unmodified, and
#' \code{\link{radf_common_cv}} for its critical values, which are specific to the
#' panel width.
#'
#' @note The function returns the output of \code{radf()} computed on the extracted
#' factor, and \code{radf_common_cv()} computes the full time-varying boundary
#' alongside the scalar critical values. The full \code{summary()},
#' \code{\link{datestamp}}, \code{tidy} and \code{autoplot} pipeline therefore works
#' (see \code{vignette("naming-and-analysis", package = "exuber")}).
#'
#' @section Settings of the authors:
#' Chen, Phillips & Shi (2023) use the default minimum window of exuber in their
#' application (21 of 123 months). Their settings differ from the defaults in three
#' places.
#' \itemize{
#'  \item They extract the factor without removing the mean of each series. The
#'  call is \code{radf(X \%*\% eigen(crossprod(X))$vectors[, 1])} for a matrix
#'  \code{X}.
#'  \item They choose the lag by BIC with at most four. That is not available, and
#'  this function has no \code{lag} argument. A fixed lag is possible with
#'  \code{radf(f, lag = 1)}, where \code{f} is \code{attr(x, "prcomp")$x[, 1]} for a
#'  result \code{x} of this function.
#'  \item Their critical values come from the bootstrap of Phillips & Shi (2020) on
#'  the factor, with 5000 replications and the size controlled over 12 months. The
#'  call is \code{radf_wb_ps_cv(f, nboot = 5000, tb = psy_minw(n) + 11)}. The
#'  bootstrap series of the authors also contain the estimated intercept, which
#'  \code{\link{radf_wb_ps_cv}} leaves out.
#' }
#' These settings are taken from the working paper (Cowles Foundation Discussion
#' Paper 2251).
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#' @examples
#' \donttest{
#' # A panel of 5 series driven by one shared latent bubble factor
#' x <- sim_common(n_series = 5, n = 100, seed = 123)
#' res <- radf_common(x, minw = 20)
#' print(res)
#'
#' # radf_common_cv() is needed here and radf_mc_cv() does not apply (see Details)
#' cv <- radf_common_cv(n = 100, N = ncol(x), minw = 20)
#' summary(res, cv = cv)
#'
#' # The result is an ordinary radf_obj, so autoplot() and datestamp() work directly
#' autoplot(res, cv = cv)
#' datestamp(res, cv = cv)
#' }
#'
#' @family multivariate
#' @export
radf_common <- function(data, minw = NULL, r = 1) {
  x <- parse_data(data)
  assert_na(x)
  if (ncol(x) < 2) {
    stop_glue("radf_common needs a panel of at least 2 series.")
  }

  pca <- stats::prcomp(x, center = TRUE, scale. = FALSE)
  factor_series <- pca$x[, 1]

  radf(factor_series, minw = minw) %>%
    add_attr(prcomp = pca)
}

# Independent validation (2026-08-09, see docs/multivariate.md)
# found that Theorem 4.3's asymptotic null-distribution identity with plain
# univariate GSADF does NOT hold at practical panel widths N -- and the gap
# *grows* with N (more than doubling by N=100), because PCA on a panel of
# merely independent (non-cointegrated) I(1) series doesn't behave like a
# single random walk once there are more series to draw transient
# co-movement from. radf_mc_cv() has no N argument at all, so it cannot be
# a correct critical value for radf_common() at any realistic N -- this
# function simulates the null radf_common() actually needs: an N-column
# panel of independent random walks, same PCA + GSADF procedure.

#' Critical Values for the Common-Bubble (PCA + PSY) Test
#'
#' \code{radf_common_cv} simulates critical values for \code{\link{radf_common}}
#' under its own null of no common explosive factor. The null is a panel of
#' \code{N} \emph{independent} random walks, from which one principal component is
#' extracted and tested exactly as in \code{\link{radf_common}}. The critical values
#' of \code{\link{radf_mc_cv}} do not depend on the panel width and are too low for
#' this null once \code{N} grows past a handful of series. The null distribution here does depend
#' on \code{N}, so \code{N} must match the panel on which \code{\link{radf_common}}
#' was run.
#'
#' @param n A positive integer. The sample size (number of time periods).
#' @param N A positive integer, at least 2. The panel width (number of series) on
#' which \code{\link{radf_common}} will be run. The critical value depends on it,
#' unlike that of \code{\link{radf_mc_cv}}.
#' @inheritParams radf_mc_cv
#'
#' @return A list with \code{adf_cv}, \code{sadf_cv}, \code{gsadf_cv},
#' \code{badf_cv} and \code{bsadf_cv}. It has the same shape as the return value of
#' \code{\link{radf_mc_cv}}, so you can use it as the \code{cv} argument of
#' \code{\link{datestamp}}, \code{tidy} and \code{autoplot} on a
#' \code{\link{radf_common}} result.
#'
#' @references Chen, Y., Phillips, P. C. B., & Shi, S. (2023). Common
#' Bubble Detection in Large Dimensional Financial Systems. Journal of
#' Financial Econometrics, 21(4), 989-1063.
#'
#' @seealso \code{\link{radf_common}}, \code{\link{radf_mc_cv}}
#'
#' @section Settings of the authors:
#' The null model here is ours. In Chen, Phillips & Shi (2023) one I(1) factor
#' drives the whole panel when there is no bubble, and by their Theorem 4.3 the
#' critical values are then those of \code{radf_mc_cv(n, nrep = 2000)}. They are lower,
#' so the test rejects more often. In their application the authors use a bootstrap
#' of the factor (see \code{\link{radf_common}}). As in Phillips, Shi & Yu (2015), the
#' critical value of the \code{bsadf} sequence at each date is that of the SADF
#' statistic for the observations up to that date.
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#'
#' @examples
#' \donttest{
#' cv <- radf_common_cv(n = 100, N = 5, minw = 20, nrep = 200)
#' tidy(cv)
#' }
#'
#' @family critical values
#' @export
radf_common_cv <- function(n, N, minw = NULL, nrep = 1000L, seed = NULL) {
  assert_n(n)
  assert_positive_int(n, greater_than = 5)
  assert_positive_int(N, greater_than = 1)
  assert_positive_int(nrep)
  minw <- minw %||% psy_minw(n)
  assert_positive_int(minw, greater_than = 2)

  pcnt <- c(0.9, 0.95, 0.99)

  # exubercore's radf_common_mc(): N independent random walks, their first
  # principal component and radf() on it, one column per replication in the
  # layout of radf().
  set_rng(seed)
  nthreads <- sim_threads()
  results <- radf_common_mc_cpp(n, N, minw, nrep, sim_seed(), nthreads)

  n_minw <- n - minw
  adf_crit <- quantile_narm(results[n_minw + 1, ], probs = pcnt, drop = FALSE)
  sadf_crit <- quantile_narm(results[n_minw + 2, ], probs = pcnt, drop = FALSE)
  gsadf_crit <- quantile_narm(results[n_minw + 3, ], probs = pcnt, drop = FALSE)

  # As in Phillips, Shi & Yu (2015, eq. 7-8), the critical value of bsadf at
  # each date is that of the SADF statistic for the observations up to that
  # date, the running maximum of badf.
  badf_mat <- results[seq_len(n_minw), , drop = FALSE]

  bsadf_crit <- apply(badf_mat, 2, cummax) %>%
    apply(1, quantile_narm, probs = pcnt) %>%
    t()
  asy_adf_crit <- rep(c(-0.44, -0.08, 0.6), each = nrow(bsadf_crit))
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
    add_attr(
      index = 1:n,
      method = "Monte Carlo",
      n = n,
      N = N,
      minw = minw,
      iter = nrep,
      lag = 0,
      seed = get_rng_state(seed),
      parallel = nthreads > 1
    ) %>%
    add_class("radf_cv", "mc_cv")
}
