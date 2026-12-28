# Wu, Shi & Wu (2025, JTSA 46(5), "Quantile analysis for financial bubble
# detection and surveillance", "WSW") -- the "global test" of their
# Section 3.1: a quantile-regression (QR) analogue of the DF t-ratio,
# testing for a bubble via the tau-th conditional quantile of y_t on
# y_{t-1} rather than the conditional mean. See docs/
# alternative-paradigms.md, "Quantile-based detection", for the full
# evaluation this implements.
#
# Deliberately scoped to the *global* (static, single-window) test only
# (their eqs. 17-23, 33) -- not their QPWY/QPSY recursive monitoring
# extension, which needs an O(T^2) double-recursive scan of QR fits (no
# closed form per window, unlike every other exuber statistic) and is a
# substantially larger undertaking, left unimplemented. This mirrors
# radf()'s own single-shot `adf` statistic, not its recursive `bsadf`
# scan.
#
# Formulas transcribed from rendered PDF pages (pp. 914-915, 921), not
# the raw pdftotext extraction -- eq. 18 in particular reads differently
# in the scrambled OCR text (`sqrt(f_hat(b_tau)/(1-tau))`) than in the
# actual paper (`f_hat(b_tau)/sqrt(tau*(1-tau))`); this file uses the
# rendered-page version, confirmed correct.
#
# A key structural finding, verified empirically not just derived: the
# statistic's critical value (eq. 22-23) is `U(tau) = sqrt(1-delta^2)*z +
# delta*Q`, where `z ~ N(0,1)` and `Q` is the *standard, demeaned Dickey-
# Fuller t-statistic distribution* (eq. 23's `(int W_bar^2)^{-1/2} int
# W_bar dW` is exactly that functional) -- i.e. Q's distribution is
# nothing new: it is the distribution of a plain intercept-only OLS
# ADF t-statistic (no lag) computed on a simulated random walk, the same
# quantity radf()'s own single-shot `adf` field already computes (see
# radf_quantile_validation.R in the replication scripts, which confirms
# this bit-for-bit against radf()$adf's own construction). `delta` itself
# (the correlation between the innovation and its own quantile-check
# score) is estimated directly from the data, so simulating `U(tau)`'s
# quantile is a cheap combination of a fresh standard normal draw and a
# pre-existing kind of Monte Carlo simulation, not new statistical
# machinery.

quantile_check_density <- function(u, tau) {
  b_tau <- quantile_narm(u, probs = tau, names = FALSE)
  h <- stats::bw.nrd0(u)
  f_hat <- mean(stats::dnorm((b_tau - u) / h)) / h
  list(b_tau = b_tau, f_hat = f_hat)
}

quantile_adf_tstat <- function(y) {
  n <- length(y)
  dy <- y[-1] - y[-n]
  ylag <- y[-n]
  fit <- stats::lm(dy ~ ylag)
  unname(stats::coef(summary(fit))["ylag", "t value"])
}

# The null distribution of Q is that of the full-sample ADF t-statistic,
# quantile_adf_tstat() of a random walk. radf() with minw = n - 1 has that
# one window, and its adf sits in row 2 of the Monte Carlo output.
quantile_test_ <- function(n, nrep, seed = NULL) {
  set_rng(seed)
  radf_mc_cpp(n, n - 1L, nrep, 0L, sim_seed(), sim_threads())[2L, ]
}

#' Quantile Unit Root Test for Bubble Detection (Global Test)
#'
#' \code{quantile_test} implements the "global test" of Wu, Shi & Wu (2025). It is
#' a quantile-regression (QR) analogue of the Dickey-Fuller t-ratio, and it tests
#' for explosive behavior at a chosen conditional quantile \code{tau} of \code{y_t}
#' given \code{y_{t-1}}, and not at the conditional mean. It is a single static
#' test and not a recursive scan. The comparable statistic in \code{\link{radf}} is
#' the single-shot \code{adf} statistic and not the recursive \code{bsadf}.
#'
#' @details
#' \code{tau = "optimal"} (the default) selects the quantile that minimizes the
#' asymptotic variance of the QR estimator (their eq. 33) by grid search over
#' \code{tau_grid}. The grid excludes the extreme quantiles, which the paper itself
#' recommends avoiding at practical sample sizes.
#'
#' The function simulates the critical value in each call and does not use a fixed
#' table. There is currently no reusable exported cv counterpart for this function.
#' This gap is tracked separately and is not addressed here. The limiting null
#' distribution of the statistic is \code{sqrt(1 - delta^2) * z + delta * Q}, where
#' \code{z ~ N(0, 1)}, \code{delta} is a correlation coefficient estimated from the
#' data, and \code{Q} is the standard demeaned Dickey-Fuller t-statistic
#' distribution. The function simulates \code{Q} with the same random-walk-plus-OLS
#' t-statistic construction used elsewhere in this package (see
#' \code{\link{radf_mc_cv}}).
#'
#' @inheritParams radf
#' @param tau Quantile to test at, in \code{(0, 1)}, or \code{"optimal"} (default)
#' to select it with the grid search of eq. 33.
#' @param tau_grid Grid searched when \code{tau = "optimal"}. The default
#' \code{seq(0.2, 0.8, by = 0.05)} matches the practical range that the paper
#' recommends, which excludes the extreme quantiles 0.1 and 0.9.
#' @param nrep Number of Monte Carlo replications for the critical value.
#' @param sig_lvl Significance level, one of \code{90}, \code{95}, \code{99}.
#' @param seed Optional seed for the Monte Carlo draws.
#'
#' @return An object of class \code{quantile_test_obj}: a list with the test
#' statistic \code{tstat}, the selected \code{tau}, the estimated correlation
#' \code{delta}, the simulated \code{crit} value and \code{detected} (logical,
#' \code{tstat > crit}).
#'
#' @references Wu, R., Shi, S., & Wu, J. (2025). Quantile analysis for
#' financial bubble detection and surveillance. Journal of Time Series
#' Analysis, 46(5), 908-931.
#'
#' @seealso \code{\link{radf}} for the family of tests based on mean regression
#' (ADF, SADF and GSADF) that this test complements.
#'
#' @note The function returns its own class and not `radf_obj`, so it does not work
#' with `summary()`, `\link{datestamp}` and `tidy`. It has its own `print()` and
#' `autoplot()` methods instead. `print()` shows the statistic, the critical value and delta. See
#' `vignette("naming-and-analysis", package = "exuber")` for which functions fit
#' the shared pipeline and which do not.
#'
#' @section Settings of the authors:
#' Wu, Shi & Wu (2025) select \code{tau} on the grid that is the default here, with
#' the same bandwidth and no lags in their simulations. The defaults differ in
#' three places.
#' \itemize{
#'  \item They estimate the density with an Epanechnikov kernel and exuber uses a
#'  Gaussian one. The kernel cannot be changed.
#'  \item Their asymptotic critical values come from 2000 replications, which is
#'  \code{quantile_test(y, nrep = 2000)}.
#'  \item For their power results and the application they use a bootstrap, with 199
#'  and 999 replications. It is not available here. In their Table II the size of
#'  the test at the selected quantile is 2.7 to 5.6% with asymptotic values and 4.7
#'  to 6.2% with the bootstrap (100 observations, 5% level).
#' }
#' In the application they also add up to three lags, chosen by BIC, which is not
#' available.
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#' @examples
#' \donttest{
#' # Heavy-tailed (t3) innovations, where a quantile test is more useful than a test of the mean
#' y <- sim_psy1(n = 100, seed = 1, e = sim_innov(99, dist = "t", df = 3))
#' res <- quantile_test(y, nrep = 100, seed = 1)
#' print(res)
#' autoplot(res)
#'
#' # Test at a fixed upper quantile instead of the optimal one
#' autoplot(quantile_test(y, tau = 0.9, nrep = 100, seed = 1))
#' }
#'
#' @importFrom stats coef dnorm lm quantile bw.nrd0 rnorm cor
#' @family alternative tests
#' @export
quantile_test <- function(
  data,
  tau = "optimal",
  tau_grid = seq(0.2, 0.8, by = 0.05),
  nrep = 1000L,
  sig_lvl = 95,
  seed = NULL
) {
  assert_sig_lvl(sig_lvl)
  x <- parse_data(data)
  n <- nrow(x)
  snames <- colnames(x)
  nc <- ncol(x)

  tstat <- crit <- delta <- setNames(rep(NA_real_, nc), snames)
  tau_used <- setNames(rep(NA_real_, nc), snames)
  detected <- setNames(rep(NA, nc), snames)
  Q <- quantile_test_(n = n, nrep = nrep, seed = seed)

  for (j in seq_len(nc)) {
    y <- as.numeric(x[, j])
    dy <- y[-1] - y[-n]

    tau_j <- tau
    if (identical(tau_j, "optimal")) {
      fhats <- vapply(tau_grid, function(tt) quantile_check_density(dy, tt)$f_hat, numeric(1))
      obj <- (tau_grid * (1 - tau_grid)) / fhats^2
      tau_j <- tau_grid[which.min(obj)]
    }
    if (!(tau_j > 0 && tau_j < 1)) {
      stop_glue("'tau' must be in (0, 1) or \"optimal\".")
    }

    # The full-sample window of the QPWY path: the quantile regression of
    # y_t on (1, y_{t-1}) and the kernel density of the differences.
    tstat_j <- qpwy_stat_path(y, tau_j, n)

    psi <- tau_j - as.numeric(dy < quantile_narm(dy, probs = tau_j, names = FALSE))
    delta_j <- max(min(stats::cor(dy, psi), 1), -1)

    z <- stats::rnorm(nrep)
    U <- sqrt(1 - delta_j^2) * z + delta_j * Q
    crit_j <- unname(quantile_narm(U, probs = sig_lvl / 100, names = FALSE))

    tstat[j] <- tstat_j
    crit[j] <- crit_j
    delta[j] <- delta_j
    tau_used[j] <- tau_j
    detected[j] <- tstat_j > crit_j
  }

  list(
    tstat = tstat,
    tau = tau_used,
    delta = delta,
    crit = crit,
    detected = detected
  ) %>%
    add_attr(
      index = attr(x, "index"),
      series_names = snames,
      n = n,
      sig_lvl = sig_lvl,
      iter = nrep,
      seed = get_rng_state(seed)
    ) %>%
    add_class("quantile_test_obj")
}

#' Plot method for quantile_test() output
#'
#' Bar chart of the quantile-DF statistic for each series against its critical value. Series that exceed it are flagged as detected.
#'
#' @param object An object of class \code{quantile_test_obj}, the output of \code{\link{quantile_test}}.
#' @param ... Further arguments passed to methods. Not used.
#'
#' @return A \link[ggplot2]{ggplot}
#' @seealso \code{\link{quantile_test}}
#' @export
autoplot.quantile_test_obj <- function(object, ...) {
  autoplot_stat_bar(object$tstat, object$crit, object$detected, ylab = "quantile-DF statistic")
}

#' @export
print.quantile_test_obj <- function(x, digits = max(3L, getOption("digits") - 3L), ...) {
  cat_line()
  cat_rule(left = glue("quantile_test (n = {attr(x, 'n')}, sig_lvl = {attr(x, 'sig_lvl')}%)"))
  cat_line()
  print(
    data.frame(
      series = names(x$tstat),
      tau = round(x$tau, 3),
      tstat = x$tstat,
      crit = x$crit,
      delta = round(x$delta, 3),
      detected = x$detected,
      row.names = NULL
    ),
    digits = digits,
    print.gap = 2L,
    row.names = FALSE
  )
  cat_line()
}
