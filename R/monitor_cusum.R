# CUSUM real-time monitoring. Homm & Breitung (2012, Journal of Financial
# Econometrics, 10(1), 198-231; "HB"), Section 3, eq. 26-30. See
# docs/monitoring.md, "CUSUM/Page-CUSUM detector family", for
# the full evaluation this implements -- Family B: a structurally
# different statistic from Family A's recursive-ADF training-max
# (monitor()), a standardized running sum of first differences
# compared against a closed-form asymptotic boundary. No wild bootstrap,
# no simulation, no new dependency -- the whole detector is a cumsum() and
# a boundary formula, exactly matching this project's "why not exubercore"
# precedent for cheap closed-form statistics (STADF, sign-based).
#
# HB propose two monitoring statistics, CUSUM (here) and FLUC
# (monitor(..., boundary = "fluc")) -- both now implemented.
#
# `boundary = "finite"` adds HB's own finite-sample CUSUM boundary
# constant (their Table 8, part i "without drift estimation" for the raw
# first differences, part ii "with drift estimation" for `drift = TRUE`),
# used in place of the fixed asymptotic `b_alpha = 4.6`. Same shape and same
# lookup-and-snap pattern as monitor.R's hb_fluc_q()/hb_fluc_table
# for FLUC's own Table 7 -- a published constant, no new simulation.
# Applied to both `type = "standard"` and `type = "kernel"` (CUSUMV):
# Astill et al.'s own Corollary 1 (already implemented/validated above)
# establishes the *same* boundary function works unchanged for both
# statistics, so extending that same finite-sample table to CUSUMV is a
# direct, not a new, claim.

# Homm & Breitung (2012) Table 8: CUSUM boundary constant b_{k,alpha},
# part i without drift estimation and part ii with it, transcribed from a
# rendered PDF page. Same (n, alpha, k) grid as FLUC's Table 7.
hb_cusum_finite_table <- local({
  k_grid <- c(2, 3, 4, 5, 6, 8, 10)
  n_grid <- c(100, 50, 20)
  alpha_grid <- c(0.10, 0.05, 0.01)
  q_i <- rbind(
    c(0.92, 1.39, 1.62, 1.80, 1.92, 2.08, 2.19), # n=100, alpha=0.10
    c(1.51, 2.14, 2.47, 2.73, 2.88, 3.20, 3.36), # n=100, alpha=0.05
    c(2.86, 3.92, 4.57, 4.94, 5.30, 5.72, 6.02), # n=100, alpha=0.01
    c(0.87, 1.31, 1.55, 1.70, 1.82, 1.97, 2.06), # n=50,  alpha=0.10
    c(1.43, 2.03, 2.34, 2.62, 2.80, 3.03, 3.12), # n=50,  alpha=0.05
    c(2.85, 3.87, 4.25, 4.77, 5.03, 5.47, 5.94), # n=50,  alpha=0.01
    c(0.81, 1.18, 1.43, 1.61, 1.75, 1.91, 2.02), # n=20,  alpha=0.10
    c(1.27, 1.96, 2.35, 2.53, 2.72, 3.00, 3.13), # n=20,  alpha=0.05
    c(2.61, 3.91, 4.49, 4.97, 5.16, 5.52, 5.74) # n=20,  alpha=0.01
  )
  q_ii <- rbind(
    c(0.92, 1.38, 1.59, 1.78, 1.90, 2.06, 2.16), # n=100, alpha=0.10
    c(1.45, 2.11, 2.43, 2.66, 2.80, 3.06, 3.18), # n=100, alpha=0.05
    c(2.76, 3.78, 4.49, 4.84, 5.12, 5.68, 5.96), # n=100, alpha=0.01
    c(0.91, 1.32, 1.56, 1.69, 1.80, 1.96, 2.08), # n=50,  alpha=0.10
    c(1.43, 2.03, 2.37, 2.57, 2.75, 2.99, 3.14), # n=50,  alpha=0.05
    c(2.71, 3.90, 4.39, 4.74, 4.97, 5.43, 5.62), # n=50,  alpha=0.01
    c(0.83, 1.20, 1.43, 1.60, 1.72, 1.86, 2.00), # n=20,  alpha=0.10
    c(1.34, 1.90, 2.24, 2.47, 2.67, 2.88, 3.02), # n=20,  alpha=0.05
    c(2.65, 3.76, 4.42, 4.77, 5.01, 5.53, 5.65) # n=20,  alpha=0.01
  )
  tbl <- data.frame(
    drift = rep(c(FALSE, TRUE), each = 9),
    n = rep(n_grid, each = 3),
    alpha = rep(alpha_grid, times = 3),
    rbind(q_i, q_ii)
  )
  colnames(tbl) <- c("drift", "n", "alpha", paste0("k", k_grid))
  tbl
})

# Same lookup-and-snap convention as monitor.R's hb_fluc_q().
hb_cusum_finite_q <- function(sig_lvl, n_train, k, drift = FALSE) {
  choices <- c(90, 95, 99)
  match_idx <- which(abs(sig_lvl - choices) < 1e-8)
  beta <- c(0.10, 0.05, 0.01)[match_idx] # the tables index by test size
  if (length(match_idx) == 0L) {
    stop_glue(
      "'sig_lvl' must be one of {paste(choices, collapse = ', ')} ",
      "for boundary = 'finite' (Homm & Breitung (2012)'s Table 8 only ",
      "tabulates these significance levels)."
    )
  }
  n_grid <- c(20, 50, 100)
  k_grid <- c(2, 3, 4, 5, 6, 8, 10)
  n_snap <- n_grid[which.min(abs(n_train - n_grid))]
  k_snap <- k_grid[which.min(abs(k - k_grid))]
  row <- hb_cusum_finite_table[
    hb_cusum_finite_table$drift == drift &
      hb_cusum_finite_table$n == n_snap &
      abs(hb_cusum_finite_table$alpha - beta) < 1e-8,
  ]
  row[[paste0("k", k_snap)]]
}

# HB's CUSUM statistic (eq. 26) and boundary (eq. 29) evaluated at every
# monitoring point t = T_star+1, ..., n for a single series y. sigma_hat_t^2
# is HB's "consistent estimator of the residual variance based on the
# sample {y_0, ..., y_t}" (eq. 26's own text): the recursive (growing)
# sample variance of first differences up to t, re-estimated as new data
# arrives -- legitimate in real-time monitoring since only past/current
# data is used at each t, unlike monitor()'s training-only wild
# bootstrap which has to guard against a fixed critical value leaking
# future information.
#
# drift = TRUE is HB's version for a random walk with drift (p. 212 and
# Section 4.4): each difference is replaced by its recursive residual
# w_i = sqrt((i - 1) / i) * (dy_i - mean(dy_1, ..., dy_{i-1})), and
# sigma_hat_t^2 becomes the sample variance of the differences around their
# mean up to t. Here i counts differences, so dy_i = y_{i+1} - y_i.
# The recursive residual of each difference: its distance from the mean of all
# earlier ones, scaled to the variance of the differences. The first one is 0.
# Also used by monitor_lbi().
recursive_residuals <- function(dy) {
  i <- seq_along(dy)[-1]
  c(0, sqrt((i - 1) / i) * (dy[i] - cumsum(dy)[i - 1] / (i - 1)))
}

cusum_stat_path <- function(y, T_star, b_alpha, drift = FALSE) {
  n <- length(y)
  dy <- diff(y)
  cs_dy <- cumsum(dy)
  cs_dy2 <- cumsum(dy^2)

  t_idx <- (T_star + 1L):n
  m <- t_idx - 1L # differences up to y_t
  if (drift) {
    cs_w <- cumsum(recursive_residuals(dy))
    sigma2_t <- (cs_dy2[m] - cs_dy[m]^2 / m) / (m - 1)
    num <- cs_w[m] - cs_w[T_star - 1L]
  } else {
    sigma2_t <- cs_dy2[m] / m
    num <- y[t_idx] - y[T_star]
  }
  S_t <- num / sqrt(sigma2_t)
  c_t <- sqrt(b_alpha + log(t_idx / T_star))
  boundary_t <- c_t * sqrt(t_idx)

  list(t = t_idx, S = S_t, boundary = boundary_t)
}

# One-sided (backward-looking) Nadaraya-Watson kernel spot-variance
# estimator of Astill, Harvey, Leybourne, Taylor & Zu (2023, JFEC 21(1),
# 187-227; "AHLTZ"), eq. 7, for one bandwidth N: sigma2_j = sum_{s=0}^{N}
# w_s * dy_{j-s}^2 with w_s = K(s/N) / sum_s K(s/N). Their Assumption 3 sets
# K(0) = K(1) = 0 (Remark 4), so the current difference and the one N lags
# back get no weight, and N = 1 leaves no weight at all. The kernels are the
# truncated Gaussian and the rectangular kernel with their boundary values
# set to 0 (Section 2.3). A real-time statistic at j can only use data up to
# j, hence `stats::filter(..., sides = 1)`. NA for j <= N.
one_sided_kernel_spot_vol <- function(dy, N, kernel = c("gaussian", "uniform")) {
  kernel <- match.arg(kernel)
  w <- if (kernel == "gaussian") dnorm((0:N) / N) else rep(1, N + 1)
  w[c(1L, N + 1L)] <- 0
  as.numeric(stats::filter(dy^2, w / sum(w), sides = 1))
}

# The bandwidth of AHLTZ's eq. 9. At each j it takes the N in 2..H that
# minimises the local cross-validation criterion CV*_j(N), the mean of
# (sigma2_{i,N} - dy_i^2)^2 over the last H differences i = j-H+1, ..., j
# (ties go to the smaller N), and sigma2_j is the estimate with that N. The
# criterion is a leave-one-out error because K(0) = 0 keeps dy_i out of
# sigma2_{i,N}. The value is NA until the criterion has H values for every
# N, that is for j < 2H.
cusumv_spot_vol <- function(dy, H, kernel) {
  N_grid <- 2:H
  sig2 <- vapply(N_grid, function(N) one_sided_kernel_spot_vol(dy, N, kernel), numeric(length(dy)))
  cv <- apply((sig2 - dy^2)^2, 2, function(e) stats::filter(e, rep(1 / H, H), sides = 1))
  pick <- max.col(-cv, ties.method = "first")
  list(sigma2 = sig2[cbind(seq_along(dy), pick)], N = N_grid[pick])
}

# AHLTZ's modified (volatility-robust) CUSUM statistic, eq. 6: SV_t :=
# sum_{j=T*+1}^{t} Delta y_j / sigma_hat_{j,N}, with the spot variance and
# cross-validated bandwidth above in place of HB's single running
# variance. Their Corollary 1 establishes the SAME boundary function
# c_t*sqrt(t) (same b_alpha) delivers a controlled asymptotic FPR for
# this modified statistic even under time-varying volatility -- so this
# reuses cusum_stat_path()'s boundary formula unchanged, only the
# numerator's construction differs.
cusum_stat_path_kernel <- function(y, T_star, b_alpha, H, kernel) {
  n <- length(y)
  dy <- diff(y)
  used <- T_star:(n - 1L)
  sigma2 <- assert_spot_vol(cusumv_spot_vol(dy, H, kernel)$sigma2[used])

  t_idx <- (T_star + 1L):n
  SV_t <- cumsum(dy[used] / sqrt(sigma2))
  c_t <- sqrt(b_alpha + log(t_idx / T_star))
  boundary_t <- c_t * sqrt(t_idx)

  list(t = t_idx, S = SV_t, boundary = boundary_t)
}

#' CUSUM Real-Time Monitoring for Explosive Bubbles
#'
#' \code{monitor_cusum} implements the CUSUM real-time monitoring procedure of Homm
#' & Breitung (2012). You fix a training window \code{[1, T*]} that is assumed free
#' of exuberance. The function then compares the standardized cumulative sum of the
#' post-training first differences, \code{S_t = (y_t - y_{T*}) / sigma_hat_t}, with
#' the closed-form boundary \code{c_t * sqrt(t)}, where
#' \code{c_t = sqrt(b_alpha + log(t / T*))}, and flags the first date at which the
#' boundary is breached.
#'
#' @note The boundary is closed-form throughout. It is either a fixed asymptotic
#' constant (\code{boundary = "asymptotic"}, \code{b_alpha = 4.6}) or a lookup in the
#' published finite-sample table (\code{boundary = "finite"}, Table 8 of Homm &
#' Breitung 2012). No simulation and no separate cv function is needed.
#'
#' \code{\link{monitor}} (Family A) uses a recursive ADF-family statistic whose
#' boundary needs a wild bootstrap for calibration. This function uses a
#' structurally different statistic, a standardized running sum and not a recursive
#' regression. Its boundary is an asymptotic closed form (the inequality of Chu,
#' Stinchcombe & White 1996, eq. 28 of HB), so it needs no bootstrap and no
#' simulation and does not depend on the data beyond the running variance estimate
#' itself.
#'
#' \code{type = "kernel"} instead uses the volatility-robust modification
#' ("CUSUMV") of Astill, Harvey, Leybourne, Taylor & Zu (2023). Before cumulating,
#' it standardizes each first difference by its own one-sided kernel spot-variance
#' estimate (their eq. 6-7) and not by a single running variance. The estimate uses
#' the differences before the current one, and its bandwidth is chosen at each date
#' by cross-validation over the last \code{h} differences (their eq. 9). Their Corollary 1
#' establishes that the \emph{same} boundary function gives a controlled asymptotic
#' false-alarm rate even under time-varying volatility. The standard CUSUM
#' statistic does not have this property, because its size-control result requires
#' homoskedasticity.
#'
#' @section Settings of the authors:
#' \itemize{
#'  \item Homm & Breitung (2012) derive \code{b_alpha = 4.6} for the 5% level, but
#'  their simulations use the finite-sample constants of their Table 8 and a
#'  training window of one fifth of the sample. Use \code{boundary = "finite"} and
#'  \code{r_star = 0.2} for these. The default is the asymptotic constant because it
#'  holds for every training length and horizon.
#'  \item By default the function assumes a random walk without drift under the null
#'  hypothesis, and an upward trend can then raise a false alarm. For a series with
#'  a drift Homm & Breitung cumulate recursive residuals and use the constants of
#'  part ii of Table 8. Use \code{drift = TRUE} for this version.
#'  \item Astill et al. (2023) choose the bandwidth of the kernel at each date by
#'  cross-validation over the last 20 observations and leave the current observation
#'  out of the variance. \code{type = "kernel"} does the same, with \code{h = 20}.
#'  \item In their simulations Astill et al. replace 4.6, which they call very
#'  conservative in practice, with 0.147 for the standard statistic and 0.177 for the
#'  kernel one. These values give a false-alarm rate of 10% by the 22nd of 36
#'  monitoring periods after 219 training periods (their Figure 1), so pass them as
#'  \code{b_alpha} only for the same design.
#' }
#'
#' @inheritParams monitor
#' @param b_alpha The boundary constant (eq. 29 of HB). The default \code{4.6} is the
#' one-sided asymptotic calibration of HB for a 5% significance level (their
#' Section 3). It is an asymptotic upper bound on the false-alarm probability (Chu,
#' Stinchcombe & White 1996) and not an exact size, so it is typically conservative
#' in finite samples. It is ignored when \code{boundary = "finite"}.
#' @param boundary \code{"asymptotic"} (default) uses \code{b_alpha} directly.
#' \code{"finite"} instead looks up the finite-sample boundary constant of HB (their
#' Table 8) from \code{sig_lvl} and the realized ratio of training length to
#' monitoring horizon. \code{sig_lvl} must then be one of \code{90}, \code{95} or
#' \code{99}.
#' @param sig_lvl Significance level on the 0 to 100 scale used throughout the
#' package when \code{boundary = "finite"} (default \code{95}). It is ignored when
#' \code{boundary = "asymptotic"}.
#' @param type \code{"standard"} (default) for the original CUSUM statistic of Homm
#' & Breitung (2012), or \code{"kernel"} for the volatility-robust "CUSUMV" variant
#' of Astill, Harvey, Leybourne, Taylor & Zu (2023).
#' @param h Length of the cross-validation window (\code{H} in the paper of Astill et
#' al.) when \code{type = "kernel"} (default \code{20}, their recommendation). At
#' each date the bandwidth of the kernel spot-variance estimator is the value from 2
#' to \code{h} that best predicts the squared differences of the last \code{h} dates.
#' The training window must have at least \code{2 * h} observations. It is ignored
#' when \code{type = "standard"}.
#' @param kernel Kernel for the spot-variance estimator when \code{type = "kernel"},
#' \code{"gaussian"} (default) or \code{"uniform"}. It is ignored when
#' \code{type = "standard"}.
#' @param drift Whether the null hypothesis allows a drift, that is a random walk
#' whose expected change is not zero (default \code{FALSE}). With \code{TRUE} the
#' statistic cumulates the recursive residuals of the first differences, each
#' difference minus the mean of all earlier ones and scaled to unit variance, and
#' divides by the standard deviation of the differences around their mean (Homm &
#' Breitung 2012, p. 212 and Section 4.4). \code{boundary = "finite"} then reads part
#' ii of their Table 8. The asymptotic constant is the same in both cases. Only
#' \code{type = "standard"} has this option.
#'
#' @return An object of class \code{monitor_cusum_obj}: a list with the statistic
#' path in the monitoring region (\code{S}) and \code{boundary}, the length of the
#' training window \code{T_star}, and \code{alarm} and \code{alarm_date} (the first
#' breach, \code{NA} if there is none).
#'
#' @references Homm, U., & Breitung, J. (2012). Testing for speculative
#' bubbles in stock markets: A comparison of alternative methods. Journal
#' of Financial Econometrics, 10(1), 198-231.
#'
#' @references Chu, C. S. J., Stinchcombe, M., & White, H. (1996).
#' Monitoring structural change. Econometrica, 64(5), 1045-1065.
#'
#' @references Astill, S., Harvey, D. I., Leybourne, S. J., Taylor, A.
#' M. R., & Zu, Y. (2023). CUSUM-based monitoring for explosive episodes
#' in financial data in the presence of time-varying volatility. Journal
#' of Financial Econometrics, 21(1), 187-227.
#'
#' @seealso \code{\link{monitor}} for the monitoring alternative based on the
#' recursive ADF (Family A).
#'
#' @note The function returns its own class and not `radf_obj`, so it does not work
#' with `summary()`, `\link{datestamp}` and `tidy`. It has its own `print()` and
#' `autoplot()` methods instead. `print()` shows the boundary and the alarm. See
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
#' res <- monitor_cusum(y, r_star = 0.5)
#' print(res) # alarm should fire soon after t = 150
#' autoplot(res)
#'
#' # Volatility-robust "CUSUMV" variant (Astill, Harvey, Leybourne, Taylor & Zu 2023):
#' # the same bubble, but volatility triples at t = 120, after the training window
#' y_vol <- sim_psy1(n = 200, te = 150, tf = 200, seed = 7,
#'   e = sim_vol_break(199, tau = 0.6))
#' res_kernel <- monitor_cusum(y_vol, r_star = 0.5, type = "kernel")
#' autoplot(res_kernel)
#' }
#'
#' @family monitoring
#' @export
monitor_cusum <- function(
  data,
  r_star = 0.5,
  b_alpha = 4.6,
  boundary = c("asymptotic", "finite"),
  sig_lvl = 95,
  type = c("standard", "kernel"),
  h = 20,
  kernel = c("gaussian", "uniform"),
  drift = FALSE
) {
  type <- match.arg(type)
  kernel <- match.arg(kernel)
  boundary <- match.arg(boundary)
  x <- parse_data(data)
  n <- nrow(x)

  stopifnot(isTRUE(drift) || isFALSE(drift))
  if (drift && type == "kernel") {
    stop_glue("'drift = TRUE' is only available for type = 'standard'.")
  }
  T_star <- training_window(r_star, n)
  if (type == "kernel") {
    if (!is.numeric(h) || length(h) != 1L || h < 2 || h != round(h)) {
      stop_glue("'h' must be a whole number of at least 2.")
    }
    if (T_star < 2 * h) {
      stop_glue(
        "type = 'kernel' needs a training window of at least 2 * h ({2 * h}) ",
        "observations, so that every monitored difference has a cross-validated ",
        "variance estimate. The training window has {T_star}. Increase 'r_star' or ",
        "decrease 'h'."
      )
    }
  }
  if (boundary == "finite") {
    b_alpha <- hb_cusum_finite_q(sig_lvl, T_star, n / T_star, drift)
  }

  snames <- colnames(x)
  idx <- index(x)
  nc <- ncol(x)

  S_path <- boundary_path <- matrix(NA_real_, n - T_star, nc, dimnames = list(NULL, snames))
  alarm <- setNames(rep(NA_integer_, nc), snames)

  for (j in seq_len(nc)) {
    path <- if (type == "kernel") {
      cusum_stat_path_kernel(x[, j], T_star, b_alpha, h, kernel)
    } else {
      cusum_stat_path(x[, j], T_star, b_alpha, drift)
    }
    S_path[, j] <- path$S
    boundary_path[, j] <- path$boundary
    breach <- which(path$S > path$boundary)
    if (length(breach) > 0L) alarm[j] <- path$t[breach[1L]]
  }

  alarm_date <- vapply(
    alarm,
    function(i) {
      if (is.na(i)) NA_character_ else as.character(idx[i])
    },
    character(1)
  )

  list(
    S = S_path,
    boundary = boundary_path,
    T_star = T_star,
    alarm = alarm,
    alarm_date = alarm_date
  ) %>%
    add_attr(
      index = idx,
      series_names = snames,
      n = n,
      b_alpha = b_alpha,
      drift = drift
    ) %>%
    add_class("monitor_cusum_obj")
}

#' Plot method for monitor_cusum() output
#'
#' Plots the CUSUM detector path against its boundary, with one panel for each series and vertical markers at the end of the training sample and at the alarm date.
#'
#' @param object An object of class \code{monitor_cusum_obj}, the output of \code{\link{monitor_cusum}}.
#' @param ... Further arguments passed to methods. Not used.
#'
#' @return A \link[ggplot2]{ggplot}
#' @seealso \code{\link{monitor_cusum}}
#' @export
autoplot.monitor_cusum_obj <- function(object, ...) {
  pos <- object$T_star + seq_len(nrow(object$S))
  snames <- colnames(object$S)
  vlines <- bind_rows(
    tibble(id = snames, label = "training end", at = object$T_star),
    tibble(id = names(object$alarm), label = "alarm", at = object$alarm) %>% tidyr::drop_na(at)
  )
  autoplot_stat_boundary(pos, object$S, object$boundary, vlines = vlines, ylab = "CUSUM")
}

#' @export
print.monitor_cusum_obj <- function(x, digits = max(3L, getOption("digits") - 3L), ...) {
  cat_line()
  cat_rule(
    left = glue(
      "monitor_cusum (T* = {x$T_star} / {attr(x, 'n')}, b_alpha = {attr(x, 'b_alpha')}",
      "{if (isTRUE(attr(x, 'drift'))) ', drift' else ''})"
    )
  )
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
