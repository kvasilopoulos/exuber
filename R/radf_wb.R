# DGP_PS ------------------------------------------------------------------

#' @importFrom stats coefficients residuals
adf_res <- function(x, adflag = 0, type = c("fixed", "aic", "bic")) {
  x <- as.matrix(x)
  type <- match.arg(type)
  if (type != "fixed") {
    adflag <- lag_select(x, criterion = type, max_lag = adflag)
  }
  yxmat <- as.data.frame(unroot_adf_null(x, adflag))
  reg <- lm(dy ~ ., data = yxmat[, -2, drop = FALSE])
  list(beta = coefficients(reg), res = residuals(reg))
}

# Step 2 of Phillips & Shi (2020), eq. 19: dy*_t = sum_j phi_j dy*_{t-j} + e*_t
# with e*_t = w_t e_l, w_t ~ N(0,1) and e_l drawn with replacement from all
# the residuals of the full-sample null fit, initial values from the data.
# The series has tb observations when tb is given, else as many as y.
# fit is adf_res() on the data. It uses no random numbers and is the same for
# every bootstrap path, so radf_wb_ps() computes it once per series.
radf_wb_dgp_ps <- function(
  y,
  adflag = 0,
  type = "fixed",
  tb = NULL,
  fit = adf_res(y, adflag = adflag, type)
) {
  phi <- fit$beta[-1]
  eps <- fit$res
  p <- length(phi) # the fitted lag: adflag, or the one aic/bic selected

  dy <- diff(y)
  nr <- if (is.null(tb)) length(dy) else tb - 1

  rN <- sample(seq_along(eps), nr - p, replace = TRUE)
  wn <- rnorm(nr - p)

  dyb <- vector("numeric", nr)
  if (p > 0) {
    dyb[1:p] <- dy[1:p]
  }
  for (i in (p + 1):nr) {
    ar <- if (p > 0) sum(phi * dyb[i - seq_len(p)]) else 0
    dyb[i] <- ar + wn[i - p] * eps[rN[i - p]]
  }
  cumsum(c(y[1], dyb))
}


lag_select <- function(data, criterion = c("aic", "bic"), max_lag = 8) {
  criterion <- match.arg(criterion)
  if (max_lag == 0) {
    message_glue(
      "Please increase `max_lag` to a number higher than 0 when using criterion selection."
    )
    return(0)
  }

  tbl <- lag_select_table(data, max_lag)
  criterion_vec <- unname(tbl[, criterion])
  if (length(criterion_vec) == 1) {
    return(0)
  }
  min_idx <- which.min(criterion_vec)
  # as.integer(criterion_vec[min_idx])
  min_idx - 1
}

#' @importFrom stats AIC BIC
lag_select_table <- function(data, max_lag) {
  x <- parse_data(data)
  nc <- ncol(x)
  # min_criterion <- matrix(NA, nrow = nc, ncol = 2)
  aic <- bic <- vector("numeric", max_lag + 1)
  for (i in 1:nc) {
    for (l in 0:max_lag) {
      # Fit every lag on the same rows, the last n - 1 - max_lag, so that the
      # criteria compare like with like. With a sample that shrinks as the lag
      # grows, the choice would depend on the units of the series.
      yxmat <- unroot_adf(x[, i], lag = l)
      yxmat <- yxmat[(max_lag - l + 1):nrow(yxmat), -2, drop = FALSE]
      reg <- lm(dy ~ ., data = as.data.frame(yxmat))
      aic[l + 1] <- AIC(reg)
      bic[l + 1] <- BIC(reg)
    }
    # min_criterion[i, 1] <- aic #which.min(aic) - 1
    # min_criterion[i, 2] <- bic #which.min(bic) - 1
  }
  criterion <- cbind(aic, bic)
  # dimnames(criterion) <- list(snames, c("aic", "bic"))
  criterion
}


# data = sim_data
# minw = 19
# nboot = 120
# adflag = 0
# tb = NULL
# type = "fixed"
# seed = NULL
# radf_wb_ps_cv(sim_data, minw, nboot, lag, tb = NULL)

radf_wb_ps <- function(data, minw, nboot, adflag, type, tb = NULL, seed = NULL) {
  y <- parse_data(data)
  assert_na(y)
  minw <- minw %||% psy_minw(data)
  assert_positive_int(minw, greater_than = 2)
  assert_positive_int(nboot, greater_than = 2)
  assert_positive_int(adflag, FALSE)

  nc <- ncol(y)
  nr <- nrow(y)
  if (!is.null(tb)) {
    assert_positive_int(tb, greater_than = minw)
    nr <- tb
  }

  # The bootstrap statistics use adflag lags, as radf(lag = adflag) does on
  # the data (Step 3 of Phillips & Shi 2020), so the sequences are as long.
  pointer <- nr - minw - adflag
  snames <- colnames(y)
  adf_crit <- sadf_crit <- gsadf_crit <-
    array(NA, dim = c(nboot, nc), dimnames = list(NULL, snames))
  badf_crit <- bsadf_crit <-
    array(NA, dim = c(pointer, nboot, nc), dimnames = list(NULL, NULL, snames))

  set_rng(seed)
  nthreads <- sim_threads()
  for (j in 1:nc) {
    # The null fit uses no random numbers, so it is made once per series.
    # exubercore::radf_wb_ps() then runs the bootstrap of eq. 19, the same
    # process as radf_wb_dgp_ps().
    yj <- y[, j, drop = TRUE]
    fit <- adf_res(yj, adflag = adflag, type)
    results <- radf_wb_ps_cpp(
      yj,
      unname(fit$beta[-1]),
      unname(fit$res),
      tb %||% 0L,
      minw,
      adflag,
      nboot,
      sim_seed(),
      nthreads
    )
    adf_crit[, j] <- results[pointer + 1, ]
    sadf_crit[, j] <- results[pointer + 2, ]
    gsadf_crit[, j] <- results[pointer + 3, ]

    badf_crit[,, j] <- results[1:pointer, ]
    bsadf_crit[,, j] <- results[-c(1:(pointer + 3)), ]
  }

  list(
    adf = adf_crit,
    sadf = sadf_crit,
    gsadf = gsadf_crit,
    badf = badf_crit,
    bsadf = bsadf_crit
  ) %>%
    add_attr(
      index = attr(y, "index"),
      series_names = snames,
      method = "Wild Bootstrap",
      n = nrow(y),
      minw = minw,
      lag = adflag,
      iter = nboot,
      seed = get_rng_state(seed),
      parallel = nthreads > 1
    )
}

#' Wild Bootstrap Critical Values (Phillips & Shi 2020)
#'
#' \code{radf_wb_ps_cv} generates critical values for the recursive unit root
#' tests with the wild bootstrap of Phillips & Shi (2020). The scheme fits a null
#' AR model to the whole sample and builds each bootstrap series from its
#' residuals, each drawn at a random date and multiplied by a standard normal
#' draw. \code{radf_wb_ps_distr} computes the distribution. Unlike the
#' multiplier bootstrap of Harvey et al. (2016) in \code{\link{radf_wb_cv}},
#' this version supports a training-window boundary (\code{tb}), which is what
#' \code{\link{monitor}} uses it for.
#'
#' Because the residuals are drawn at random dates, the bootstrap shocks have
#' the same variance in every period, and the critical values do not adapt to
#' volatility that shifts during the sample. When volatility rises, the tests
#' reject too often. In a sample of 200 observations of a random walk whose
#' volatility triples half-way through, the SADF test at the 5% level rejected
#' 35% of the time with these critical values and 8% with those of
#' \code{\link{radf_wb_cv}}. Use \code{\link{radf_wb_cv}} when volatility may
#' shift.
#'
#' @inheritParams radf
#' @inheritParams radf_mc_cv
#' @param nboot A positive integer. Number of bootstraps (default = 500L).
#' @param adflag A non-negative integer. The lag of the null AR model that
#' generates the bootstrap series when type is "fixed", or its maximum when type
#' is "aic" or "bic". The bootstrap statistics are always computed with
#' \code{adflag} lags, so the critical values go with \code{radf(data, lag = adflag)}.
#' @param type Character. "fixed" for fixed lag, "aic" or "bic" for automatic lag
#' selection according to the criterion.
#' @param tb A positive integer. The simulated sample size. The residuals are
#' still drawn from the fit to the whole sample.
#'
#'
#' @return For \code{radf_wb_ps_cv}, a list with the critical values for the ADF,
#' BADF, BSADF and GSADF tests. For \code{radf_wb_ps_distr}, a list with the ADF,
#' SADF and GSADF distributions.
#'
#' @section Settings of the authors:
#' Phillips & Shi (2020, Section 5) use the default minimum window of exuber, 999
#' bootstrap draws and series that cover the minimum window plus a monitoring
#' period of 24 months. They choose the lag by BIC with a maximum of 6,
#' separately in every subsample. That selection is not available here. The
#' closest call is \code{radf_wb_ps_cv(y, nboot = 999, adflag = 6, type = "bic",
#' tb = minw + 24 - 1)}, where \code{minw = psy_minw(y)}. The criterion then
#' chooses the order of the null model only, and the bootstrap statistics have 6
#' lags.
#' As in the paper (eq. 19), the null model is fitted with an intercept and the
#' bootstrap series are built without it.
#'
#' @references Phillips, P. C., & Shi, S. (2020). Real time monitoring of
#' asset markets: Bubbles and crises. In Handbook of Statistics (Vol. 42, pp. 61-80). Elsevier.
#'
#' @references Phillips, P. C. B., Shi, S., & Yu, J. (2015). Testing for
#' Multiple Bubbles: Historical Episodes of Exuberance and Collapse in the
#' S&P 500. International Economic Review, 56(4), 1043-1078.
#' \doi{10.1111/iere.12132}
#'
#' @seealso \code{\link{radf_wb_cv}} for the Harvey et al. (2016) wild
#' bootstrap, \code{\link{radf_mc_cv}} for Monte Carlo critical values and
#' \code{\link{radf_sb_cv}} for sieve bootstrap critical values.
#'
#' @importFrom stats quantile rnorm
#' @family critical values
#' @export
#'
#' @examples
#' \donttest{
#' # Default minimum window
#' wb <- radf_wb_ps_cv(sim_data)
#'
#' tidy(wb)
#'
#' # Change the minimum window and the number of bootstraps
#' wb2 <- radf_wb_ps_cv(sim_data, nboot = 600, minw = 20)
#'
#'tidy(wb2)
#'
#' # Simulate distribution
#' wdist <- radf_wb_ps_distr(sim_data)
#'
#' autoplot(wdist)
#'
#' # Apply the critical values to actual data
#' rsim_data <- radf(sim_data, minw = 20)
#' autoplot(rsim_data, cv = wb2)
#' }
radf_wb_ps_cv <- function(
  data,
  minw = NULL,
  nboot = 500L,
  adflag = 0,
  type = c("fixed", "aic", "bic"),
  tb = NULL,
  seed = NULL
) {
  type <- match.arg(type)
  results <- radf_wb_ps(
    data,
    minw = minw,
    nboot = nboot,
    adflag = adflag,
    type = type,
    tb = tb,
    seed = seed
  )

  pcnt <- c(0.9, 0.95, 0.99)
  adf_crit <- apply(results$adf, 2, quantile, probs = pcnt) %>% t()
  sadf_crit <- apply(results$sadf, 2, quantile, probs = pcnt) %>% t()
  gsadf_crit <- apply(results$gsadf, 2, quantile, probs = pcnt) %>% t()

  badf_crit <- apply(results$badf, c(1, 3), quantile, probs = pcnt) %>%
    apply(c(1, 3), t)
  bsadf_crit <- apply(results$bsadf, c(1, 3), quantile, probs = pcnt) %>%
    apply(c(1, 3), t)

  if (!is.null(tb)) {
    y <- parse_data(data)
    minw <- minw %||% psy_minw(data)
    nc <- ncol(y)
    nr <- nrow(y)
    pointer <- nr - minw - adflag
    snames <- colnames(y)
    badf_crit <- bsadf_crit <- array(
      NA,
      dim = c(pointer, 3, nc),
      dimnames = list(NULL, c("90%", "95%", "99%"), snames)
    )
    for (i in 1:nc) {
      for (j in 1:3) {
        badf_crit[, j, i] <- rep(sadf_crit[i, j], pointer)
        bsadf_crit[, j, i] <- rep(gsadf_crit[i, j], pointer)
      }
    }
  }

  list(
    adf_cv = adf_crit,
    sadf_cv = sadf_crit,
    gsadf_cv = gsadf_crit,
    badf_cv = badf_crit,
    bsadf_cv = bsadf_crit
  ) %>%
    inherit_attrs(results) %>%
    add_class("radf_cv", "wb_cv")
}


#' @rdname radf_wb_ps_cv
#' @inheritParams radf_wb_cv
#' @export
radf_wb_ps_distr <- function(
  data,
  minw = NULL,
  nboot = 500L,
  adflag = 0,
  type = c("fixed", "aic", "bic"),
  tb = NULL,
  seed = NULL
) {
  results <- radf_wb_ps(
    data,
    minw = minw,
    nboot = nboot,
    adflag = adflag,
    type = type,
    tb = tb,
    seed = seed
  )

  list(
    adf_distr = results$adf,
    sadf_distr = results$sadf,
    gsadf_distr = results$gsadf
  ) %>%
    inherit_attrs(results) %>%
    add_class("radf_distr", "wb_distr")
}

# DGP_HLST ----------------------------------------------------------------

radf_wb_dgp_hlst <- function(y, dist_rad, dist_skew = FALSE) {
  dy <- diff(y)
  nr <- length(dy)
  if (dist_skew) {
    # Hafner (2020), Step 1: w = u/sqrt(2) + (v^2-1)/2, u,v ~ iid N(0,1)
    # independent -- E[w]=0, E[w^2]=1, E[w^3]=1, a fixed right-skewed
    # multiplier for series with right-skewed return distributions (crypto
    # in the source paper), vs. dist_rad's symmetric two-point multiplier.
    u <- rnorm(nr, 0, 1)
    v <- rnorm(nr, 0, 1)
    w <- u / sqrt(2) + (v^2 - 1) / 2
  } else if (dist_rad) {
    w <- sample(c(-1, 1), nr, replace = TRUE)
  } else {
    w <- rnorm(nr, 0, 1)
  }
  estar <- cumsum(w * dy)
  ystar <- c(0, estar)
  ystar
}


radf_wb_hlst <- function(data, minw, nboot, dist_rad = FALSE, dist_skew = FALSE, seed = NULL) {
  y <- parse_data(data)
  assert_na(y)
  minw <- minw %||% psy_minw(data)
  assert_positive_int(minw, greater_than = 2)
  assert_positive_int(nboot, greater_than = 2)
  stopifnot(is.logical(dist_rad), is.logical(dist_skew))
  if (dist_rad && dist_skew) {
    stop_glue("Only one of 'dist_rad' and 'dist_skew' may be TRUE.")
  }

  nc <- ncol(y)
  nr <- nrow(y)

  pointer <- nr - minw
  snames <- colnames(y)
  adf_crit <- sadf_crit <- gsadf_crit <-
    array(NA, dim = c(nboot, nc), dimnames = list(NULL, snames))
  badf_crit <- bsadf_crit <-
    array(NA, dim = c(pointer, nboot, nc), dimnames = list(NULL, NULL, snames))

  # exubercore::radf_wb() runs the process of radf_wb_dgp_hlst(): multipliers
  # that are N(0, 1) (0), Rademacher (1) or Hafner's skewed ones (2).
  dist <- if (dist_skew) {
    2L
  } else if (dist_rad) {
    1L
  } else {
    0L
  }
  set_rng(seed)
  nthreads <- sim_threads()
  for (j in 1:nc) {
    results <- radf_wb_cpp(y[, j], minw, nboot, dist, sim_seed(), nthreads)

    adf_crit[, j] <- results[pointer + 1, ]
    sadf_crit[, j] <- results[pointer + 2, ]
    gsadf_crit[, j] <- results[pointer + 3, ]

    badf_crit[,, j] <- results[1:pointer, ]
    bsadf_crit[,, j] <- results[-c(1:(pointer + 3)), ]
  }

  list(
    adf = adf_crit,
    sadf = sadf_crit,
    gsadf = gsadf_crit,
    badf = badf_crit,
    bsadf = bsadf_crit
  ) %>%
    add_attr(
      index = attr(y, "index"),
      series_names = snames,
      method = "Wild Bootstrap",
      n = nrow(y),
      minw = minw,
      iter = nboot,
      seed = get_rng_state(seed),
      parallel = nthreads > 1
    )
}


#' Wild Bootstrap Critical Values
#'
#' \code{radf_wb_cv} generates critical values for the recursive unit root tests
#' with the wild bootstrap of Harvey et al. (2016), which is asymptotically
#' robust to non-stationary volatility. \code{radf_wb_distr} computes the
#' distribution.
#'
#' @inheritParams radf
#' @inheritParams radf_mc_cv
#' @param nboot A positive integer. Number of bootstraps (default = 500L).
#' @param dist_rad Logical. If TRUE then the Rademacher distribution will be used.
#' @param dist_skew Logical. If TRUE, use the fixed right-skewed multiplier
#' distribution of Hafner (2020), and only that part of the paper, instead of the default standard normal or
#' (\code{dist_rad = TRUE}) Rademacher one. It is appropriate when the return
#' distribution of the series is itself clearly right-skewed, as for the
#' cryptocurrency returns in the application of that paper. At most one of
#' \code{dist_rad} and \code{dist_skew} may be \code{TRUE}.
#'
#' @return For \code{radf_wb_cv}, a list with the critical values for the ADF,
#' BADF, BSADF and GSADF tests. For \code{radf_wb_distr}, a list with the ADF,
#' SADF and GSADF distributions.
#'
#' @details
#'
#' The function applies a wild bootstrap re-sampling scheme to construct the
#' bootstrap analogue of the test of Phillips et al. (2015). The bootstrap test is
#' asymptotically robust to non-stationary volatility.
#'
#' @section Settings of the authors:
#' Harvey et al. (2016, Section 6) use a minimum window of 10 percent of the
#' sample, 499 bootstrap draws, normal multipliers and no lags. They study the
#' SADF statistic only. The call is \code{radf_wb_cv(y, minw = floor(0.1 * n),
#' nboot = 499)}, used with \code{radf(y, minw = floor(0.1 * n))}. Their
#' application uses 9999 draws and up to 6 lags, chosen by BIC, in the observed
#' statistic. The default minimum window of exuber is \code{\link{psy_minw}}, the
#' rule of Phillips et al. (2015), as for all its tests. The Rademacher option is
#' not in the paper.
#' Hafner (2020) also uses a window of 10 percent, with 5000 draws. The closest
#' call is \code{radf_wb_cv(y, minw = floor(0.1 * n), nboot = 5000, dist_skew =
#' TRUE)}. That paper resamples the residuals of an autoregression with an
#' intercept and computes the statistic with the same lags. Here \code{dist_skew}
#' changes the multiplier only and applies it to the first differences, and the
#' rest of the procedure is not available.
#'
#' @references Harvey, D. I., Leybourne, S. J., Sollis, R., & Taylor, A. M. R.
#' (2016). Tests for explosive financial bubbles in the presence of
#' non-stationary volatility. Journal of Empirical Finance, 38(Part B), 548-574.
#'
#' @references Phillips, P. C. B., Shi, S., & Yu, J. (2015). Testing for
#' Multiple Bubbles: Historical Episodes of Exuberance and Collapse in the
#' S&P 500. International Economic Review, 56(4), 1043-1078.
#' \doi{10.1111/iere.12132}
#'
#' @references Hafner, C. M. (2020). Testing for bubbles in
#' cryptocurrencies with time-varying volatility. Journal of Financial
#' Econometrics, 18(2), 233-249.
#'
#' @seealso \code{\link{radf_mc_cv}} for Monte Carlo critical values and
#' \code{\link{radf_sb_cv}} for sieve bootstrap critical values.
#'
#' @importFrom stats quantile rnorm
#' @family critical values
#' @export
#'
#' @examples
#' \donttest{
#' # Volatility triples half-way through the sample. This is the case of
#' # non-stationary volatility that the wild bootstrap is built for, and plain
#' # radf_mc_cv() over-rejects here
#' y <- sim_psy1(n = 200, seed = 1, e = sim_vol_break(199))
#' # Default minimum window
#' wb <- radf_wb_cv(y)
#'
#' tidy(wb)
#'
#' # Change the minimum window and the number of bootstraps
#' wb2 <- radf_wb_cv(y, nboot = 600, minw = 20)
#'
#'tidy(wb2)
#'
#' # Simulate distribution
#' wdist <- radf_wb_distr(y)
#'
#' autoplot(wdist)
#'
#' # Apply the critical values to actual data
#' rsim_data <- radf(y, minw = 20)
#' autoplot(rsim_data, cv = wb2)
#' }
radf_wb_cv <- function(
  data,
  minw = NULL,
  nboot = 500L,
  dist_rad = FALSE,
  dist_skew = FALSE,
  seed = NULL
) {
  results <- radf_wb_hlst(
    data,
    minw = minw,
    nboot = nboot,
    dist_rad = dist_rad,
    dist_skew = dist_skew,
    seed = seed
  )

  pcnt <- c(0.9, 0.95, 0.99)

  adf_crit <- apply(results$adf, 2, quantile, probs = pcnt) %>% t()
  sadf_crit <- apply(results$sadf, 2, quantile, probs = pcnt) %>% t()
  gsadf_crit <- apply(results$gsadf, 2, quantile, probs = pcnt) %>% t()

  badf_crit <- apply(results$badf, c(1, 3), quantile, probs = pcnt) %>%
    apply(c(1, 3), t)
  bsadf_crit <- apply(results$bsadf, c(1, 3), quantile, probs = pcnt) %>%
    apply(c(1, 3), t)

  list(
    adf_cv = adf_crit,
    sadf_cv = sadf_crit,
    gsadf_cv = gsadf_crit,
    badf_cv = badf_crit,
    bsadf_cv = bsadf_crit
  ) %>%
    inherit_attrs(results) %>%
    add_class("radf_cv", "wb_cv")
}

#' @rdname radf_wb_cv
#' @inheritParams radf_wb_cv
#' @export
radf_wb_distr <- function(
  data,
  minw = NULL,
  nboot = 500L,
  dist_rad = FALSE,
  dist_skew = FALSE,
  seed = NULL
) {
  results <- radf_wb_hlst(
    data,
    minw = minw,
    nboot = nboot,
    dist_rad = dist_rad,
    dist_skew = dist_skew,
    seed = seed
  )

  list(
    adf_distr = results$adf,
    sadf_distr = results$sadf,
    gsadf_distr = results$gsadf
  ) %>%
    inherit_attrs(results) %>%
    add_class("radf_distr", "wb_distr")
}
