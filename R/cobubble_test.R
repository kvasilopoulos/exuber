# Co-explosive behaviour test. Evripidou, Harvey, Leybourne & Sollis (2022,
# Oxford Bulletin of Economics and Statistics, 84(3), 624-650; "EHLS"). See
# docs/multivariate.md, "Co-bubble test", for the full
# evaluation this implements.
#
# Tests whether two series that each contain an explosive episode are
# "co-explosive": whether y_t - alpha - beta*x_{t-i} is I(0) for some lag/
# lead i, i.e. a KPSS-type stationarity test (null = co-explosive) on the
# residuals of y_t regressed on a constant and x_{t-i}, rather than an
# ADF-family right-tailed test. Heteroskedasticity-robust critical values
# come from a wild bootstrap (the null distribution of the statistic
# depends on the error volatility pattern, per Theorem 1).

# KPSS-type statistic S (eq. 3) on two already-aligned, equal-length
# vectors: sigma_y^{-2} * n^{-2} * sum_t (cumsum of OLS residuals up to
# t)^2, where the OLS regression is `y` on a constant and `xreg`. Shared by
# the raw (y, x, lag) entry point below and by the wild bootstrap, which
# regresses a bootstrap y* on the *same* xreg (Remark 2: excluding xreg
# from the bootstrap regression would make Sb's finite-sample distribution
# a worse match for S's).
coexplosive_stat_aligned <- function(y, xreg) {
  n <- length(y)
  if (n < 3L) {
    stop_glue("Series too short.")
  }
  e <- residuals(lm.fit(cbind(1, xreg), y))
  sigma2 <- mean(e^2)
  cs <- cumsum(e)
  S <- sum(cs^2) / (sigma2 * n^2)
  list(S = S, resid = e, sigma2 = sigma2, n = n)
}

# Raw-index entry point: builds the (y_t, x_{t-lag}) pair over the
# overlapping valid range implied by `lag` (t = max(lag,0)+1, ...,
# T+min(lag,0), matching the paper's index range) and calls the aligned
# core above.
coexplosive_stat <- function(y, x, lag = 0L) {
  Tn <- length(y)
  lo <- max(lag, 0L) + 1L
  hi <- Tn + min(lag, 0L)
  idx_y <- lo:hi
  idx_x <- idx_y - lag
  coexplosive_stat_aligned(y[idx_y], x[idx_x])
}

# Lag/lead selection when i is unknown (Section VI): i_hat = argmin_{j in
# lags} sigma2_hat(j), the average squared residual of the y-on-x_{t-j}
# regression -- misspecified j inflates the residual variance via the
# neglected explosive term, so the minimizer consistently recovers i.
coexplosive_select_lag <- function(y, x, lags) {
  sigma2s <- vapply(lags, function(j) coexplosive_stat(y, x, j)$sigma2, numeric(1))
  lags[which.min(sigma2s)]
}

#' Test for Co-explosive Behaviour Between Two Series
#'
#' \code{cobubble_test} tests whether two series that each contain an explosive
#' episode are \emph{co-explosive}. That is, it tests whether the linear combination
#' \code{y_t - alpha - beta * x_{t-lag}} is stationary, so that the explosive
#' dynamics in \code{y} and \code{x} are the same underlying phenomenon, possibly
#' migrating from one series to the other with a lead or lag, and not independent
#' explosive episodes.
#'
#' \code{\link{radf}} is a right-tailed ADF-family test for the presence of
#' explosiveness. This function is a stationarity (KPSS-type) test instead. The null
#' hypothesis is co-explosivity, that is, that the residuals of \code{y} regressed on
#' a constant and \code{x_{t-lag}} are I(0). The null limiting distribution of the
#' statistic depends on the pattern of heteroskedasticity in the errors (Evripidou,
#' Harvey, Leybourne & Sollis 2022, Theorem 1). The critical values therefore come
#' from a wild bootstrap that reproduces this pattern of heteroskedasticity in the
#' bootstrap samples (Theorem 2).
#'
#' @note The critical value comes from a wild bootstrap of the residuals (Theorem 2),
#' which is computed internally in each call. There is no separate, reusable cv
#' function for this test.
#'
#' @param y,x Numeric vectors of equal length, or objects that \code{as.numeric()}
#' can coerce to one. \code{x} is the candidate regressor with the explosive
#' episode, and \code{y} is tested for co-explosivity with \code{x_{t-lag}}.
#' @param lag The lead or lag \code{i} in \code{x_{t-lag}}. If \code{NULL}
#' (default), it is estimated from \code{lag_grid} by minimizing the residual
#' variance (\code{i_hat} in Section VI).
#' @param lag_grid Candidate lag values searched when \code{lag = NULL}. The default
#' \code{-6:6} follows the simulation design of the paper.
#' @param nboot Number of wild bootstrap replications.
#' @param sig_lvl Significance level, on the same 0 to 100 scale as the
#' \code{sig_lvl} of \code{\link{datestamp}} (default \code{95}, which gives a 5%
#' upper-tail rejection region).
#' @param seed Optional seed for the bootstrap draws.
#'
#' @return An object of class \code{cobubble_test_obj}: a list with the observed
#' statistic \code{S}, the (given or estimated) \code{lag}, the bootstrap critical
#' value \code{cv} at \code{sig_lvl}, the bootstrap p-value \code{p_value} and
#' \code{reject}, which is \code{TRUE} if \code{S} exceeds \code{cv}, that is, if
#' co-explosivity is rejected.
#'
#' @references Evripidou, A. C., Harvey, D. I., Leybourne, S. J., & Sollis,
#' R. (2022). Testing for co-explosive behaviour in financial time series.
#' Oxford Bulletin of Economics and Statistics, 84(3), 624-650.
#'
#' @note The function returns its own class and not `radf_obj`, so it does not work
#' with `summary()`, `\link{datestamp}` and `tidy`. It has its own `print()` and
#' `autoplot()` methods instead. `print()` shows the statistic, the critical value and the p-value. See
#' `vignette("naming-and-analysis", package = "exuber")` for which functions fit
#' the shared pipeline and which do not.
#'
#' @section Settings of the authors:
#' The statistic, the choice of the lag and the wild bootstrap are those of Evripidou
#' et al. (2022), and \code{nboot = 500} gives the number of replications of their
#' simulations. For their application to monthly metal prices they use
#' \code{lag_grid = -12:12} and \code{nboot = 5000}. There they also replace the
#' variance in the statistic by the long-run variance of Newey & West (1994), to
#' allow for autocorrelated residuals. That is not available here, so the test can
#' reject co-explosivity too often when the residuals are autocorrelated. Before the
#' test they check that each series has an explosive episode, with \code{\link{radf}}
#' and \code{radf_wb_cv(y, nboot = 1999)}.
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#' @examples
#' \donttest{
#' # A co-explosive pair (the process of Evripidou et al.), which is not rejected
#' xy <- sim_coexplosive(n = 100, seed = 123)
#' res <- cobubble_test(xy$y, xy$x, nboot = 199L, seed = 1)
#' print(res)
#'
#' # Force a specific lead or lag instead of estimating it
#' res_lag0 <- cobubble_test(xy$y, xy$x, lag = 0L, nboot = 199L, seed = 1)
#' print(res_lag0)
#'
#' # Two independent bubbles: co-explosivity correctly rejected
#' cobubble_test(sim_data$psy1, sim_data$psy2, nboot = 199L, seed = 1)
#'
#' # Plot the two series that are tested for co-explosivity
#' autoplot(res)
#' }
#'
#' @family multivariate
#' @export
cobubble_test <- function(
  y,
  x,
  lag = NULL,
  lag_grid = -6:6,
  nboot = 499L,
  sig_lvl = 95,
  seed = NULL
) {
  assert_sig_lvl(sig_lvl)
  y <- as.numeric(y)
  x <- as.numeric(x)
  if (length(y) != length(x)) {
    stop_glue("'y' and 'x' must be the same length.")
  }
  assert_positive_int(nboot, greater_than = 2)

  if (is.null(lag)) {
    lag <- coexplosive_select_lag(y, x, lag_grid)
  }

  Tn <- length(y)
  lo <- max(lag, 0L) + 1L
  hi <- Tn + min(lag, 0L)
  idx_y <- lo:hi
  idx_x <- idx_y - lag
  xreg <- x[idx_x]

  fit <- coexplosive_stat_aligned(y[idx_y], xreg)

  set_rng(seed)
  boot_S <- numeric(nboot)
  for (b in 1:nboot) {
    ystar <- rnorm(fit$n) * fit$resid
    boot_S[b] <- coexplosive_stat_aligned(ystar, xreg)$S
  }

  cv <- quantile_narm(boot_S, sig_lvl / 100, names = FALSE)
  p_value <- mean(boot_S > fit$S)

  list(
    S = fit$S,
    lag = lag,
    cv = cv,
    p_value = p_value,
    reject = fit$S > cv
  ) %>%
    add_attr(sig_lvl = sig_lvl, iter = nboot, lag_grid = lag_grid, mat = cbind(y = y, x = x)) %>%
    add_class("cobubble_test_obj")
}

#' Plot method for cobubble_test() output
#'
#' Plots the two input series over the sample, with the test statistic and the lag in the title.
#'
#' @param object An object of class \code{cobubble_test}, the output of \code{\link{cobubble_test}}.
#' @param ... Further arguments passed to methods. Not used.
#'
#' @return A \link[ggplot2]{ggplot}
#' @seealso \code{\link{cobubble_test}}
#' @export
autoplot.cobubble_test_obj <- function(object, ...) {
  as.data.frame(attr(object, "mat")) %>%
    mutate(index = seq_len(nrow(.))) %>%
    pivot_longer(-index, names_to = "id", values_to = "value") %>%
    ggplot(aes(index, value, color = id)) +
    geom_line() +
    labs(title = paste0("cobubble_test: S = ", round(object$S, 2), ", lag = ", object$lag)) +
    theme_exuber() +
    theme(legend.position = "bottom", legend.title = element_blank())
}

#' @export
print.cobubble_test_obj <- function(x, digits = max(3L, getOption("digits") - 3L), ...) {
  cat_line()
  cat_rule(left = glue("cobubble_test (lag = {x$lag}, nboot = {attr(x, 'iter')})"))
  cat_line()
  cat_line(glue(
    "S = {format(x$S, digits = digits)}, ",
    "cv({attr(x, 'sig_lvl')}%) = {format(x$cv, digits = digits)}, ",
    "p-value = {format(x$p_value, digits = digits)}"
  ))
  cat_line(glue(
    "Co-explosivity ",
    if (x$reject) "rejected" else "not rejected",
    " at the {100 - attr(x, 'sig_lvl')}% level."
  ))
  cat_line()
}
