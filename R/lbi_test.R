# Breitung & Diegel (2025, JTSA, "A Locally Best Invariant Sequential
# Test for Explosive Behavior in the Presence of Nonstationary
# Volatility"; "BD"). See docs/monitoring.md for the full
# evaluation this implements -- their static (Section 3, known bubble
# start date at the beginning of the sample) locally best invariant
# (LBI) test only. Their actual headline contribution is a sequential/
# exponentially-weighted extension (Section 4) whose exact weighting
# scheme and boundary constant are not implemented here -- the static
# form (this file) needed no such detail: it is fully pinned down by
# their eq. 4-5 (confirmed via rendered PDF page, not the raw text
# extraction, which badly scrambles the sigma/summation notation).
#
# The whole point statistic reduces to eq. 4's telescoping identity:
# 2*sum(Delta y_t * y_{t-1}) = y_T^2 - T*sigma_tilde^2, sigma_tilde^2 :=
# T^{-1}*sum(Delta y_t^2) the sample variance of first differences under
# H0 (a unit root). Substituting gives eq. 5, LBI_T^2 = y_T^2 /
# (sigma_tilde^2 * T) -- i.e. the (squared, standardized) sample
# endpoint itself, no regression, no recursion, no bootstrap. Their
# Assumption 1 explicitly allows heteroskedastic innovations (the
# statistic is invariant to sigma^2's exact form, hence "locally best
# invariant"), and the paper states directly that under H0 the (signed,
# one-sided -- BD target positive bubbles only) statistic has a
# STANDARD NORMAL limiting null distribution -- no simulated or
# published table needed at all, genuinely the cheapest statistic
# validated in this whole project.

#' Locally Best Invariant Test for a Bubble (Breitung & Diegel 2025)
#'
#' \code{lbi_test} implements the static locally best invariant (LBI) test of
#' Breitung & Diegel (2025) for a bubble that is known, or assumed, to span the
#' entire sample: \code{LBI = (y_T - y_1) / (sigma_tilde * sqrt(T - 1))}, where
#' \code{sigma_tilde^2} is the sample variance of the first differences. The test
#' is robust to heteroskedasticity by construction, because the invariance property
#' of the statistic does not depend on the exact form of the innovation variance.
#' The null distribution is standard normal, so the test needs no bootstrap, no
#' simulation and no published table.
#'
#' This is the static test, which uses a single full-sample window.
#' \code{\link{monitor_lbi}} implements the sequential extension of Breitung &
#' Diegel for a bubble with an unknown start date.
#'
#' @note The critical value is closed-form: it is the standard normal
#' (\code{qnorm}) quantile at \code{sig_lvl}, so no bootstrap, simulation or table
#' is needed.
#'
#' @inheritParams radf
#' @param sig_lvl Significance level of the one-sided, right-tailed test (positive
#' bubbles only), on the 0 to 100 scale used throughout the package (default
#' \code{95}). Any value in \code{[50, 100)} is accepted, because the critical
#' value is a closed-form normal quantile.
#'
#' @return An object of class \code{lbi_test_obj}: a list with the test statistic
#' \code{stat}, the standard-normal critical value \code{crit} and \code{detected}
#' (logical, \code{stat > crit}).
#'
#' @section Settings of the authors:
#' The statistic and the normal critical value are those of Breitung & Diegel
#' (2025, eq. 5), so the default call is their test. For a series with a linear trend
#' they remove the mean of the first differences (their Section 3.3). This version is
#' not available.
#'
#' @references Breitung, J., & Diegel, M. (2025). Sequential detector
#' statistics for speculative bubbles. Journal of Time Series Analysis, 46(5),
#' 829-845.
#'
#' @seealso \code{\link{radf}} for the recursive ADF-family alternative that this
#' test complements.
#'
#' @note The function returns its own class and not `radf_obj`, so it does not work
#' with `summary()`, `\link{datestamp}` and `tidy`. It has its own `print()` and
#' `autoplot()` methods instead.
#' `print()` shows the statistic, the critical value and whether the bubble was
#' detected. See `vignette("naming-and-analysis", package = "exuber")` for which
#' functions fit the shared pipeline and which do not.
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#' @examples
#' \donttest{
#' y <- sim_psy1(n = 60, te = 1, tf = 60, seed = 1) # explosive from the start
#' res <- lbi_test(y)
#' print(res)
#'
#' # Compare the statistic to its critical value
#' autoplot(res)
#' }
#'
#' @importFrom stats qnorm
#' @family alternative tests
#' @export
lbi_test <- function(data, sig_lvl = 95) {
  assert_sig_lvl(sig_lvl, choices = NULL)
  x <- parse_data(data)
  n <- nrow(x)
  snames <- colnames(x)
  nc <- ncol(x)

  stat <- setNames(rep(NA_real_, nc), snames)
  for (j in seq_len(nc)) {
    y <- as.numeric(x[, j])
    dy <- diff(y)
    sigma2_tilde <- mean(dy^2)
    stat[j] <- (y[n] - y[1]) / sqrt(sigma2_tilde * (n - 1))
  }
  crit <- unname(stats::qnorm(sig_lvl / 100))
  detected <- setNames(stat > crit, snames)

  list(stat = stat, crit = crit, detected = detected) %>%
    add_attr(series_names = snames, n = n, sig_lvl = sig_lvl) %>%
    add_class("lbi_test_obj")
}

#' Plot method for lbi_test() output
#'
#' Bar chart of the LBI statistic for each series against its critical value. Series that exceed it are flagged as detected.
#'
#' @param object An object of class \code{lbi_test_obj}, the output of \code{\link{lbi_test}}.
#' @param ... Further arguments passed to methods. Not used.
#'
#' @return A \link[ggplot2]{ggplot}
#' @seealso \code{\link{lbi_test}}
#' @export
autoplot.lbi_test_obj <- function(object, ...) {
  autoplot_stat_bar(object$stat, object$crit, object$detected, ylab = "LBI statistic")
}

#' @export
print.lbi_test_obj <- function(x, digits = max(3L, getOption("digits") - 3L), ...) {
  cat_line()
  cat_rule(left = glue("lbi_test (n = {attr(x, 'n')}, sig_lvl = {attr(x, 'sig_lvl')}%)"))
  cat_line()
  print(
    data.frame(
      series = names(x$stat),
      stat = x$stat,
      crit = x$crit,
      detected = x$detected,
      row.names = NULL
    ),
    digits = digits,
    print.gap = 2L,
    row.names = FALSE
  )
  cat_line()
}

# Breitung & Diegel's own sequential extension (their Section 4.1),
# resolved by re-reading rendered PDF pages 4-7: the "unknown break date"
# problem is solved by adopting the classical CUSUM approach directly on
# the LBI statistic -- a running partial sum of first differences over the
# monitoring period, normalized by the FIXED monitoring-horizon length
# T_m (not sqrt(t), unlike monitor_cusum()'s Chu-Stinchcombe-White boundary),
# tested against a CONSTANT boundary. Their eq. 15:
# LBI_[rT] = (1/(sigma*sqrt(T))) * sum_{t=1}^{[rT]} Delta y_t => W(r), a
# standard Brownian motion on [0,1] under H0 -- so a constant boundary
# b_alpha (their Table 1) controls size uniformly over the whole
# monitoring window, structurally the "mCUSUM" (constant-boundary) variant
# they show is more powerful than both the classical time-varying-boundary
# CUSUM (Brown et al. 1975, also tabulated in Table 1 but not implemented
# here -- superseded by mCUSUM/wCUSUM, the paper's own recommendation) and
# monitor_cusum()'s existing CSW-style growing boundary.
#
# Their eq. 12 additionally allows exponentially up-weighting later
# (more bubble-like) observations via a single parameter c_bar >= 0:
# w_r^{c_bar} = sqrt(2*c_bar/T_m) / sqrt(exp(2*c_bar)-1) * exp(c_bar*r).
# c_bar = 0 recovers flat weights (mCUSUM); c_bar > 0 is "wCUSUM". Table 1
# gives ONE set of critical values covering both, because (their own
# argument, eq. above Table 1) sup_r{W*(eta(r))} =_d sup_r{W(r)} -- the
# running max of the time-changed process has the same distribution
# regardless of c_bar. The authors use c_bar ~ 2 for a
# retrospective test. In monitoring its small early weights delay the alarm
# (Section 4.2), so the default here is c_bar = 0 (flat/mCUSUM).
#
# sigma_tilde^2 is estimated from the TRAINING window only (their Section
# 4.2's own text: "training set ... is used for estimating nuisance
# parameters such as sigma^2"), consistently with lbi_test()'s own
# training-free full-sample sigma_tilde^2 for the static test.
#
# drift = TRUE is the version for a linear trend. It is in Section 4.1 of the
# working paper (December 2024), which the article leaves out: each difference
# is replaced by its recursive residual sqrt((t - 1) / t) * (dy_t - mean of the
# earlier differences), and "the mean-adjustment does not affect the boundary
# function". In monitoring the earlier differences include the training window
# (Section 4.3 there). The variance is then taken around the training mean.

# Breitung & Diegel (2025) Table 1 (page 7 in the rendered PDF): one-sided
# asymptotic critical values for sequential bubble detectors, 1,000,000
# Monte Carlo reps at T=10,000. Only the constant-boundary row (used by
# both mCUSUM and wCUSUM, per the invariance argument above) is
# transcribed -- the classical time-varying-boundary CUSUM row is the
# paper's own point of comparison, not its contribution, and is not
# implemented.
bd_cusum_table <- data.frame(
  sig_lvl = c(90, 95, 97.5, 99, 99.5),
  b_alpha = c(1.64, 1.95, 2.24, 2.57, 2.80)
)

bd_cusum_q <- function(sig_lvl) {
  match_idx <- which(abs(sig_lvl - bd_cusum_table$sig_lvl) < 1e-8)
  if (length(match_idx) == 0L) {
    stop_glue(
      "'sig_lvl' must be one of {paste(bd_cusum_table$sig_lvl, collapse = ', ')} ",
      "(Breitung & Diegel (2025)'s Table 1 only tabulates these ",
      "significance levels)."
    )
  }
  bd_cusum_table$b_alpha[match_idx]
}

# eq. 12's weight function, evaluated at the monitoring period's own
# discrete relative positions r_j = j / T_m, j = 1, ..., T_m. c_bar = 0
# (mCUSUM) short-circuits to the flat weight 1/sqrt(T_m) directly (eq.
# 12's own limit as c_bar -> 0 is 0/0; the flat weight is the paper's own
# stated closed-form for that case, not a numerical approximation of it).
bd_cusum_weights <- function(T_m, c_bar) {
  if (c_bar == 0) {
    return(rep(1 / sqrt(T_m), T_m))
  }
  r <- seq_len(T_m) / T_m
  sqrt(2 * c_bar / T_m) / sqrt(exp(2 * c_bar) - 1) * exp(c_bar * r)
}

# Critical values gamma of the rule for real-time monitoring in Section 4.2: an
# alarm when the detector exceeds gamma * w_r, with the weights of c_bar = 2.1.
# The authors publish 1.25 for the 5% level only. The others are simulated in
# docs/replication/monitoring/lbi_weighted_boundary_critical_values.py (100,000
# paths of 5000 periods), which gives 1.242 at the 5% level.
bd_weighted_c <- 2.1
bd_weighted_table <- data.frame(
  sig_lvl = c(90, 95, 97.5, 99, 99.5),
  gamma = c(1.10, 1.25, 1.37, 1.52, 1.63)
)

#' Sequential LBI Monitoring for an Unknown Bubble Start Date (Breitung &
#' Diegel 2025)
#'
#' \code{monitor_lbi} implements the sequential extension of the
#' locally best invariant statistic of \code{\link{lbi_test}}. It monitors a series
#' in real time when the start date of the bubble is unknown. After a training
#' window \code{[1, T*]} that is assumed free of exuberance, it compares the
#' exponentially weighted partial sum of the post-training first differences with a
#' boundary and flags the first monitoring date at
#' which the boundary is breached.
#'
#' Their eq. 15 shows that this partial sum, normalized by the fixed length of the
#' monitoring horizon, converges to a standard Brownian motion on \code{[0, 1]}
#' under the null. The normalization is not \code{sqrt(t)}, which differs from the
#' Chu-Stinchcombe-White-style boundary of \code{\link{monitor_cusum}}. One critical
#' value therefore controls the probability of a false alarm over the whole
#' monitoring window.
#'
#' With \code{boundary = "weighted"}, the default, the boundary is proportional to the
#' weights, so it is low at the start of the monitoring period and rises with them.
#' With \code{boundary = "constant"} it is one number. In the retrospective comparison of the paper this constant-boundary
#' detector ("mCUSUM" at \code{c_bar = 0}, "wCUSUM" at \code{c_bar > 0}) is more
#' powerful than the classical CUSUM test with a time-varying boundary.
#'
#' @note The critical values are a table lookup and need no simulation when you call
#' the function. Those of the constant boundary are in Table 1 of Breitung & Diegel
#' (2025). For the weighted boundary they publish the value of the 5% level, 1.25.
#' We simulated the values of the other levels: 1.10, 1.37, 1.52 and 1.63 for
#' \code{sig_lvl} 90, 97.5, 99 and 99.5.
#'
#' @inheritParams monitor_cusum
#' @param c_bar Exponential up-weighting parameter for later monitoring
#' observations, which are more likely to be bubble-like (their eq. 12), \code{>= 0}.
#' The default \code{2.1} is the value of the authors for real-time monitoring, and
#' the weighted boundary has critical values for this value only. \code{0} is the
#' flat-weight "mCUSUM" variant, which weights every monitoring date equally. Its
#' weighted boundary is constant, so both choices of \code{boundary} then give the
#' same result. Any other value needs \code{boundary = "constant"}, whose critical
#' values are the same for every \code{c_bar}.
#' @param sig_lvl Significance level on the 0 to 100 scale used throughout the
#' package, one of \code{90}, \code{95}, \code{97.5}, \code{99} or \code{99.5}.
#' Table 1 of Breitung & Diegel tabulates only these.
#' @param boundary \code{"weighted"} (default) for a boundary proportional to the
#' weights, or \code{"constant"} for a flat one.
#' @param drift Whether the series may have a linear trend, that is a random walk
#' with drift under the null hypothesis. With \code{TRUE} the detector cumulates the
#' recursive residuals of the first differences: each difference minus the mean of
#' all earlier ones, scaled to unit variance. The variance is then the one around the
#' mean of the training window. The boundary does not change. The default is
#' \code{FALSE}.
#'
#' @return An object of class \code{monitor_lbi_obj}: a list with the statistic path
#' in the monitoring region (\code{stat}), the \code{boundary} (one value for each
#' monitoring date, or a single number if it is constant), the length of the
#' training window \code{T_star}, and \code{alarm} and \code{alarm_date} (the
#' first breach, \code{NA} if there is none).
#'
#' @section Settings of the authors:
#' Breitung & Diegel (2025) use two detectors for real-time monitoring (their Section
#' 4.2). One has the weights of \code{c_bar = 2.1} and a boundary that is proportional
#' to the weights, with a critical value of 1.25 at the 5% level. This is the default.
#' The other has flat weights and the constant boundary, 1.95 at the 5% level, which is
#' \code{c_bar = 0}.
#'
#' \code{c_bar = 2} with \code{boundary = "constant"} is the detector that they
#' recommend for a retrospective test. Its small early weights delay the alarm in
#' monitoring. We compared the three on 5000 series of 200 observations with a training
#' window of 100 and a root of 1.03 from observation 130. By the end of the sample 42%
#' have an alarm with the default, 41% with flat weights and 44% with the
#' retrospective detector. In the first 20 periods of the bubble the shares are 13.1%,
#' 8.7% and 0.8%.
#'
#' For a series with a linear trend the authors remove the mean of the earlier
#' differences from each difference (Section 4.1 of the working paper, Breitung &
#' Diegel 2024). Use \code{drift = TRUE} for this version. In
#' 5000 random walks of 200 observations with a training window of 100, it raises a
#' false alarm for 4.1\% whatever the drift. The default raises one for 4.2\% without a
#' drift, 19.8\% with a drift of 0.1 standard deviations per period and 47.9\% with 0.2.
#' The price is a later alarm. In the comparison above the share with an alarm in the
#' first 20 periods of the bubble is 7.1\% with \code{drift = TRUE} and 13.1\% without,
#' and by the end of the sample it is 40\% and 42\%.
#'
#' The variance comes from the training window, as in the paper. The detector is
#' therefore not robust to a change in volatility after the training window.
#'
#' @references Breitung, J., & Diegel, M. (2025). Sequential detector
#' statistics for speculative bubbles. Journal of Time Series Analysis, 46(5),
#' 829-845.
#'
#' Breitung, J., & Diegel, M. (2024). Sequential detector statistics for
#' speculative bubbles. Working paper, SSRN 5065510.
#'
#' @seealso \code{\link{lbi_test}} for the static version, which assumes a known
#' bubble window that spans the full sample. \code{\link{monitor_cusum}} and
#' \code{\link{monitor}} are monitoring detectors with a structurally different
#' construction.
#'
#' @note The function returns its own class and not `radf_obj`, so it does not work
#' with `summary()`, `\link{datestamp}` and `tidy`. It has its own `print()` and
#' `autoplot()` methods instead.
#' `print()` shows the boundary and the alarm. See
#' `vignette("naming-and-analysis", package = "exuber")` for which functions fit
#' the shared pipeline and which do not.
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#' @examples
#' \donttest{
#' # A martingale training window, explosive from t = 150 to the sample end
#' y <- sim_psy1(n = 200, te = 150, tf = 200, seed = 7)
#' res <- monitor_lbi(y, r_star = 100)
#' print(res) # alarm should fire soon after t = 150
#' autoplot(res)
#'
#' # Flat weights and a constant boundary
#' autoplot(monitor_lbi(y, r_star = 100, c_bar = 0))
#' }
#'
#' @family monitoring
#' @export
monitor_lbi <- function(
  data,
  r_star = 0.5,
  c_bar = 2.1,
  sig_lvl = 95,
  boundary = c("weighted", "constant"),
  drift = FALSE
) {
  stopifnot(c_bar >= 0, isTRUE(drift) || isFALSE(drift))
  # flat weights make the weighted boundary constant
  weighted <- match.arg(boundary) == "weighted" && c_bar > 0
  if (weighted && c_bar != bd_weighted_c) {
    stop_glue(
      "the weighted boundary has critical values for 'c_bar' = {bd_weighted_c} only; ",
      "use boundary = \"constant\" for another 'c_bar'."
    )
  }
  b_alpha <- bd_cusum_q(sig_lvl) # also checks sig_lvl
  if (weighted) {
    b_alpha <- bd_weighted_table$gamma[bd_weighted_table$sig_lvl == sig_lvl]
  }
  x <- parse_data(data)
  n <- nrow(x)

  T_star <- training_window(r_star, n)
  T_m <- n - T_star
  w <- bd_cusum_weights(T_m, c_bar)
  # sqrt(T_m) turns the discrete weights into the paper's w_r
  bound <- if (weighted) b_alpha * w * sqrt(T_m) else b_alpha

  snames <- colnames(x)
  idx <- index(x)
  nc <- ncol(x)

  stat_path <- matrix(NA_real_, T_m, nc, dimnames = list(NULL, snames))
  alarm <- setNames(rep(NA_integer_, nc), snames)

  for (j in seq_len(nc)) {
    y <- as.numeric(x[, j])
    dy <- diff(y)
    train <- seq_len(T_star - 1L)
    if (drift) {
      sigma2_tilde <- stats::var(dy[train])
      dy <- recursive_residuals(dy)
    } else {
      sigma2_tilde <- mean(dy[train]^2)
    }
    dy_mon <- dy[T_star:(n - 1L)]
    phi <- cumsum(w * dy_mon) / sqrt(sigma2_tilde)
    stat_path[, j] <- phi
    breach <- which(phi > bound)
    if (length(breach) > 0L) alarm[j] <- T_star + breach[1L]
  }

  alarm_date <- vapply(
    alarm,
    function(i) {
      if (is.na(i)) NA_character_ else as.character(idx[i])
    },
    character(1)
  )

  list(
    stat = stat_path,
    boundary = bound,
    T_star = T_star,
    alarm = alarm,
    alarm_date = alarm_date
  ) %>%
    add_attr(
      index = idx,
      series_names = snames,
      n = n,
      c_bar = c_bar,
      sig_lvl = sig_lvl,
      b_alpha = b_alpha,
      drift = drift
    ) %>%
    add_class("monitor_lbi_obj")
}

#' Plot method for monitor_lbi() output
#'
#' Plots the LBI CUSUM detector path against its boundary, with one panel for each series and a vertical marker at the alarm date.
#'
#' @param object An object of class \code{monitor_lbi_obj}, the output of \code{\link{monitor_lbi}}.
#' @param ... Further arguments passed to methods. Not used.
#'
#' @return A \link[ggplot2]{ggplot}
#' @seealso \code{\link{monitor_lbi}}
#' @export
autoplot.monitor_lbi_obj <- function(object, ...) {
  pos <- object$T_star + seq_len(nrow(object$stat))
  vlines <- tibble(id = names(object$alarm), label = "alarm", at = object$alarm) %>%
    tidyr::drop_na(at)
  autoplot_stat_boundary(pos, object$stat, object$boundary, vlines = vlines, ylab = "LBI CUSUM")
}

#' @export
print.monitor_lbi_obj <- function(x, digits = max(3L, getOption("digits") - 3L), ...) {
  shape <- if (length(x$boundary) > 1L) "weighted" else "constant"
  cat_line()
  cat_rule(
    left = glue(
      "monitor_lbi (T* = {x$T_star} / {attr(x, 'n')}, c_bar = {attr(x, 'c_bar')}, ",
      "{shape} boundary, b_alpha = {attr(x, 'b_alpha')})"
    )
  )
  if (isTRUE(attr(x, "drift"))) {
    cat_line("A linear trend is removed with recursive residuals (drift = TRUE).")
  }
  cat_line()
  print(
    data.frame(
      series = names(x$alarm),
      alarm = x$alarm,
      alarm_date = x$alarm_date,
      row.names = NULL
    ),
    digits = digits,
    print.gap = 2L,
    row.names = FALSE
  )
  cat_line()
}
