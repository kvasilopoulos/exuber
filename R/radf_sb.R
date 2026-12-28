# `extra_lag` lags are added to `lag` in the sieve, and `center` subtracts
# the mean of each resample of residuals. Pavlidis et al. (2016, Appendix B)
# is extra_lag = 0, center = FALSE. `intercept` keeps the fitted intercept in
# the bootstrap series, which Pedersen & Schütte (2020) drop. Sizes and power:
# docs/replication/volatility-robustness/radf_sb_settings_validation.R and
# radf_sb_dgp_variants.R.
radf_sb_ <- function(
  data,
  minw,
  lag,
  nboot,
  type = "fixed",
  max_lag = 8L,
  seed = NULL,
  extra_lag = 1L,
  center = TRUE,
  intercept = TRUE
) {
  assert_positive_int(extra_lag, strictly = FALSE)
  stopifnot(isTRUE(center) || isFALSE(center), isTRUE(intercept) || isFALSE(intercept))
  if (extra_lag == 1 && center) {
    departure_note(
      "radf_sb_cv",
      "Pavlidis et al. (2016)",
      "It centers each resample of residuals and gives the bootstrap one lag more than the test.",
      "In our simulations this brings the size close to the nominal level without loss of power.",
      "extra_lag = 0, center = FALSE"
    )
  }
  y <- parse_data(data)
  assert_na(y)
  minw <- minw %||% psy_minw(data)
  assert_positive_int(minw, greater_than = 2)
  assert_positive_int(lag, strictly = FALSE)
  assert_positive_int(nboot, greater_than = 2)

  nc <- ncol(y)
  nr <- nrow(y)
  snames <- colnames(y)

  # Pedersen & Schütte (2020): a *fixed* lag order causes size distortion
  # under autocorrelated innovations; automatic AIC/BIC selection fixes it
  # (their Section 4, e.g. Table 4.8). Selected once per series and the max
  # taken across the panel, since the rest of this function (the
  # resmat/initmat dimensions, the bootstrap DGP loop) assumes one common
  # lag order for the whole panel, matching radf()'s own single-`lag` API.
  if (type != "fixed") {
    lag <- max(vapply(
      1:nc,
      function(j) as.integer(lag_select(y[, j], criterion = type, max_lag = max_lag)),
      integer(1)
    ))
  }

  q <- lag + extra_lag # order of the sieve
  initmat <- matrix(0, nc, q)
  resmat <- matrix(0, nr - 1 - q, nc)
  coefmat <- matrix(0, nc, q + 1)

  for (j in 1:nc) {
    ys <- y[, j]
    dy <- ys[-1] - ys[-nr]
    ym <- embed(dy, q + 1)
    lr_dy <- if (q > 0) lm(ym[, 1] ~ ym[, -1]) else lm(ym[, 1] ~ 1)
    res <- as.vector(lr_dy$residuals)
    coef <- as.vector(lr_dy$coefficients)

    initmat[j, ] <- ym[1, -1]
    coefmat[j, ] <- coef
    resmat[, j] <- res
  }
  if (!intercept) {
    coefmat[, 1] <- 0
  }

  # The bootstrap loop runs in C++ (exubercore's radf_sb()): one shared
  # residual index draw per replication, the intercept of `coefmat` in the sieve DGP,
  # and the panel BSADF as the cross-sectional mean of the series' paths.
  set_rng(seed)
  nthreads <- sim_threads()
  edf_bsadf_panel <- radf_sb_cpp(
    y,
    resmat,
    coefmat,
    initmat,
    minw,
    lag,
    nboot,
    sim_seed(),
    nthreads,
    center
  )

  bsadf_crit <- unname(edf_bsadf_panel)
  gsadf_crit <- apply(edf_bsadf_panel, 2, max) %>% unname()

  list(bsadf_panel = bsadf_crit, gsadf_panel = gsadf_crit) %>%
    add_attr(
      index = attr(y, "index"),
      series_names = snames,
      method = "Sieve Bootstrap",
      n = nr,
      minw = minw,
      lag = lag,
      iter = nboot,
      seed = get_rng_state(seed),
      parallel = nthreads > 1
    )
}


#' Panel Sieve Bootstrap Critical Values
#'
#' \code{radf_sb_cv} computes critical values for the panel recursive unit root
#' test with the sieve bootstrap procedure of Pavlidis et al. (2016).
#' \code{radf_sb_distr} computes the distribution.
#'
#' @inheritParams radf
#' @inheritParams radf_wb_cv
#' @param type Lag-order selection. \code{"fixed"} (default) uses \code{lag} as
#' given, as in the single-`lag` behavior of \code{\link{radf}}. \code{"aic"} and
#' \code{"bic"} select the lag automatically for each series with
#' \code{lag_select()} (internal), and the function takes the maximum across the
#' panel because the rest of it assumes one common lag order. This is the fix of
#' Pedersen & Schütte (2020) for the size distortion that a fixed lag causes under
#' autocorrelated innovations.
#' @param max_lag Maximum lag order to search over when \code{type} is
#' \code{"aic"} or \code{"bic"}. It is ignored when \code{type = "fixed"}.
#'
#' @param extra_lag Number of lagged differences that the bootstrap series have in
#' addition to \code{lag} (default = 1). Pavlidis et al. (2016) use 0.
#' @param center logical. Whether to subtract the mean of each resample of
#' residuals (default \code{TRUE}). Pavlidis et al. (2016) do not. See the section
#' on differences from the paper.
#' @param intercept logical. Whether the bootstrap series keep the intercept that is
#' estimated from the data (default \code{TRUE}), as in Pavlidis et al. (2016). The
#' intercept carries the drift of the data. Pedersen & Schütte (2020) leave it out,
#' and the test then rejects too often when the data drift: with a drift of 0.2 per
#' period, their version rejects for 38% of panels of 5 random walks at the 5% level.
#'
#' @section Differences from the paper:
#' The default departs from Appendix B of Pavlidis et al. (2016) in two places. A
#' note says so the first time you call the function in an R session. Use
#' \code{extra_lag = 0, center = FALSE} for the bootstrap of the paper.
#' \itemize{
#'  \item Each resample of residuals is centered. Without centering, every
#'  bootstrap path gets a random drift on top of the estimated one, the critical
#'  values are too high and the test misses bubbles. For a panel of 5 random walks
#'  the test at the 5% level rejects 1.3% of the time without centering and
#'  4.3% with it.
#'  \item The bootstrap series have \code{lag + 1} lagged differences where the
#'  paper has \code{lag}. The extra lag protects against a \code{lag} that is too
#'  short. When the differences follow an AR(1) with coefficient 0.3 and
#'  \code{lag = 0}, the paper's version rejects 20% of the time at the 5% level
#'  and the default 3.2%.
#' }
#' These rates are for 100 observations and 400 simulated data sets. The power
#' against a bubble is the same or slightly higher with the default: 82.5%
#' against 81.5% with \code{lag = 0}, and 50.0% against 45.2% with
#' \code{lag = 1} and autocorrelated differences.
#'
#' @section Settings of the authors:
#' Pavlidis et al. (2016) use a minimum window of 36 observations and report
#' results for 4 lags. Their number of bootstrap draws is not stated. The call is
#' \code{radf_sb_cv(data, minw = 36, lag = 4, extra_lag = 0, center = FALSE)},
#' used with \code{radf(data, minw = 36, lag = 4)}.
#' Pedersen & Schütte (2020) study single series. They use the default minimum
#' window of exuber, choose the lag by BIC with a maximum of \code{floor(8 * (n /
#' 100)^0.25)}, and draw 899 bootstrap samples. The closest call is
#' \code{radf_sb_cv(y, type = "bic", max_lag = floor(8 * (n / 100)^0.25), nboot =
#' 899, extra_lag = 0, center = FALSE, intercept = FALSE)}. Their residuals come from
#' a regression that includes the lagged level, which is not available.
#'
#' @importFrom stats quantile lm
#' @family critical values
#' @export
#'
#' @references Pavlidis, E., Yusupova, A., Paya, I., Peel, D., Martínez-García,
#' E., Mack, A., & Grossman, V. (2016). Episodes of exuberance in housing markets:
#' In search of the smoking gun. The Journal of Real Estate Finance and Economics, 53(4), 419-449.
#' \doi{10.1007/s11146-015-9531-2}
#' @references Pedersen, T. Q., & Schütte, E. C. M. (2020). Testing for
#' explosive bubbles in the presence of autocorrelated innovations. Journal
#' of Empirical Finance, 58, 207-225.
#'
#' @seealso \code{\link{radf_mc_cv}} for Monte Carlo critical values and
#' \code{\link{radf_wb_cv}} for wild Bootstrap critical values
#'
#' @return For \code{radf_sb_cv}, a list with the critical values for the panel
#' BSADF and panel GSADF test statistics. For \code{radf_sb_distr}, a numeric vector
#' with the distribution of the panel GSADF statistic.
#'
#' @examples
#' \donttest{
#'
#' rsim_data <- radf(sim_data, lag = 1)
#'
#' # Critical values should have the same lag length as \code{radf()}
#' sb <- radf_sb_cv(sim_data, lag = 1)
#'
#' tidy(sb)
#'
#' summary(rsim_data, cv = sb)
#'
#' autoplot(rsim_data, cv = sb)
#'
#' # Simulate distribution
#' sdist <- radf_sb_distr(sim_data, lag = 1, nboot = 1000)
#'
#' autoplot(sdist)
#'
#' # Automatic BIC lag selection instead of a fixed lag
#' sb_bic <- radf_sb_cv(sim_data, type = "bic")
#' }
radf_sb_cv <- function(
  data,
  minw = NULL,
  lag = 0L,
  nboot = 500L,
  type = c("fixed", "aic", "bic"),
  max_lag = 8L,
  seed = NULL,
  extra_lag = 1L,
  center = TRUE,
  intercept = TRUE
) {
  type <- match.arg(type)
  results <- radf_sb_(
    data,
    minw,
    nboot = nboot,
    lag = lag,
    type = type,
    max_lag = max_lag,
    seed = seed,
    extra_lag = extra_lag,
    center = center,
    intercept = intercept
  )

  pcnt <- c(0.9, 0.95, 0.99)

  bsadf_crit <- apply(results$bsadf_panel, 1, quantile_narm, probs = pcnt) %>% t()
  gsadf_crit <- quantile_narm(results$gsadf_panel, probs = pcnt)

  list(gsadf_panel_cv = gsadf_crit, bsadf_panel_cv = bsadf_crit) %>%
    inherit_attrs(results) %>%
    add_class("radf_cv", "sb_cv")
}

#' @rdname radf_sb_cv
#' @inheritParams radf_sb_cv
#' @export
radf_sb_distr <- function(
  data,
  minw = NULL,
  lag = 0L,
  nboot = 500L,
  type = c("fixed", "aic", "bic"),
  max_lag = 8L,
  seed = NULL,
  extra_lag = 1L,
  center = TRUE,
  intercept = TRUE
) {
  type <- match.arg(type)
  results <- radf_sb_(
    data,
    minw,
    nboot = nboot,
    lag = lag,
    type = type,
    max_lag = max_lag,
    seed = seed,
    extra_lag = extra_lag,
    center = center,
    intercept = intercept
  )

  c(results$gsadf_panel) %>%
    inherit_attrs(results) %>%
    add_class("radf_distr", "sb_distr")
}
