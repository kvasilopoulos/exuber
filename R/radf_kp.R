# Kernel-purged heteroskedasticity-robust PSY test. Harvey, Leybourne,
# Taylor & Zu (2024, J. Time Series Analysis, DOI 10.1111/jtsa.12784, CC-BY
# open access).
#
# Rather than resampling (radf_wb_cv) or time-deforming (radf_tt), this
# purges unconditional heteroskedasticity by dividing each first difference
# by a kernel spot-volatility estimate and cumulating the result (eq. 4-5),
# then runs the *unmodified* PSY/GSADF test on the purged series. Theorem 2
# / Remark 3.2 shows the purged (with-intercept) statistic's null
# distribution is IDENTICAL to the standard homoskedastic GSADF null -- so,
# unlike SBZ, this needs no new critical-value machinery at all: exuber's
# existing radf_mc_cv() already applies. The without-intercept statistic
# (PSY*_sigma) has the null of the no-intercept recursive DF on a random walk,
# which gls_mc_cv() already simulates, and the union UPSY_sigma (Section 5)
# needs both statistics on the same null paths, so radf_kp_union() simulates
# purged random walks as Table I of the paper does.

# Kernel-purged transform (eq. 4-5): x_t = cumsum(Delta y_t / sigma_hat_t),
# sigma_hat_t from kernel_spot_vol() (already built for SBZ; same weighting
# convention: kernel argument is a normalized-time distance divided by h).
# Returns a levels-like series of length T - 1 (t = 2, ..., T), suitable to
# feed straight into radf().
kernel_purge <- function(y, kernel = c("gaussian", "uniform"), h = NULL) {
  kernel <- match.arg(kernel)
  Tn <- length(y) - 1L
  h <- h %||% (0.1 * Tn^(-0.25))
  vol <- kernel_spot_vol(y, kernel = kernel, h = h)
  cumsum(diff(y) / sqrt(vol$sigma2))
}

# PSY*_sigma: the no-intercept recursive DF on the purged series x with a zero
# first value, the layout of sign_transform(). Every window that starts at the
# second observation or later is the regression of the paper on the raw x_t
# (Delta x_t on x_{t-1}). A window that starts at the first observation also
# holds the pair (0, x_2), which adds a residual but nothing to the regressor
# sums.
kp_noint <- function(x, minw) {
  gls_dfstat_grid(c(0, x), minw)
}

# GSADF of PSY_sigma and of PSY*_sigma on one purged series.
kp_gsadf <- function(x, minw) {
  c(rls_gsadf(unroot(x), min_win = minw)[length(x) - minw + 3L], kp_noint(x, minw)$gsadf)
}

# The weights of nw_spot_vol() for a fixed bandwidth as a matrix, so that
# W %*% e[-1]^2 is its sigma2 for any e of length Tn. The Monte Carlo of
# radf_kp_union() purges every path with the same weights and computes them
# once, which replaces about 12 ms of R per path at n = 400 by one product.
kp_weights <- function(Tn, kernel, h) {
  u <- outer((1:Tn) / Tn, (2:Tn) / Tn, function(t, s) (s - t) / h)
  w <- switch(kernel, gaussian = dnorm(u), uniform = (abs(u) <= 1) / 2)
  w[rowSums(w) <= 0, ] <- 1 # nw_spot_vol() falls back to mean(e2)
  w / rowSums(w)
}

#' Kernel-Purged Heteroskedasticity-Robust PSY Test
#'
#' \code{radf_kp} implements the heteroskedasticity-robust PSY test of Harvey,
#' Leybourne, Taylor & Zu (2024), which needs no bootstrap. It "purges"
#' unconditional heteroskedasticity by dividing each first difference of the series
#' by a kernel spot-volatility estimate (eq. 4-5) and cumulating the result. It then
#' runs the recursive Dickey-Fuller test on the purged series, with an intercept
#' (\eqn{PSY_\sigma} in the paper, the default) or without one
#' (\eqn{PSY^*_\sigma}).
#'
#' The paper proves (Theorem 2 and Remark 3.2) that the null limiting distribution
#' of each purged statistic is the one the same statistic has for a random walk
#' with constant volatility. With an intercept that is the standard GSADF null, so
#' \code{\link{radf_mc_cv}} applies directly to the result. Without an intercept
#' it is the null of the no-intercept regression, and \code{\link{radf_kp_cv}}
#' simulates it.
#'
#' The purge makes a constant in the data irrelevant, so the intercept is not
#' needed for the test to be valid. Neither version dominates the other in power,
#' which depends on the bubble and on the volatility path. The authors therefore
#' recommend the union of the two, which \code{\link{radf_kp_union}} computes.
#'
#' @inheritParams radf
#' @param kernel Kernel for the spot-volatility estimator, \code{"gaussian"}
#' (default, as in the paper) or \code{"uniform"}.
#' @param h Bandwidth for the spot-volatility estimator. The default is
#' \code{0.1 * T^(-0.25)}, the setting of the paper (Table I, Section 6).
#' @param intercept Logical. If \code{TRUE} (default), each window regression
#' has an intercept and the statistic is \eqn{PSY_\sigma}. If \code{FALSE}, it
#' has none and the statistic is \eqn{PSY^*_\sigma}.
#'
#' @return A \code{radf_obj} with the same structure as the output of
#' \code{\link{radf}}, so \code{summary()}, \code{tidy()} and the other methods
#' apply directly. With an intercept it is the output of \code{radf()} on the
#' purged series, which has one observation fewer than the data. Without an
#' intercept the purged series starts at zero and has the length and index of
#' the data.
#'
#' @references Harvey, D. I., Leybourne, S. J., Taylor, A. M. R., & Zu, Y.
#' (2024). A new heteroskedasticity-robust test for explosive bubbles.
#' Journal of Time Series Analysis. \doi{10.1111/jtsa.12784}
#'
#' @seealso \code{\link{radf_mc_cv}} and \code{\link{radf_kp_cv}} for the
#' critical values of this test, \code{\link{radf_kp_union}} for the union of the
#' two versions, \code{\link{radf_wb_cv}} for a bootstrap-based alternative, and
#' \code{\link{radf_tt}} for another alternative that needs no bootstrap.
#'
#' @note The function returns a \code{radf_obj}, so the full \code{summary()},
#' \code{\link{datestamp}}, \code{tidy} and \code{autoplot} pipeline works
#' exactly as it does for plain \code{radf()} (see
#' \code{vignette("naming-and-analysis", package = "exuber")}).
#'
#' @section Settings of the authors:
#' Harvey, Leybourne, Taylor & Zu (2024) use a minimum window of 10 percent of
#' the sample, a Gaussian kernel with \code{h = 0.1 * T^(-0.25)} and no lags. The
#' call is \code{radf_kp(y, minw = floor(0.1 * n))}. The default minimum window
#' of exuber is \code{\link{psy_minw}}, as for all its tests.
#' The authors compare the statistic with finite-sample critical values simulated
#' for the purged statistic. For \code{gsadf} at the 0.05 level they are 1.828
#' for 100 observations, 1.789 for 200 and 1.935 for 400 with an intercept, and
#' 4.158, 3.595 and 3.446 without one (Table I). The values of
#' \code{\link{radf_mc_cv}} and \code{\link{radf_kp_cv}} come from random walks
#' that are not purged. They are the same in the limit and higher in samples of
#' this size, so the test is conservative with them. For 300 observations and the
#' default window we simulated 1.897 for the purged statistic with an intercept
#' and 2.169 for the ordinary one. Without an intercept, at 200 observations and
#' a window of 20, we simulated 3.537 for the purged statistic and 3.748 for the
#' one on random walks. \code{\link{radf_kp_union}} simulates purged random walks
#' and reproduces the values of Table I.
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#' @examples
#' \donttest{
#' # Volatility triples half-way through the sample. This is the case of
#' # non-stationary volatility that this test is built for, and plain radf()
#' # over-rejects here
#' y <- sim_psy1(n = 200, seed = 1, e = sim_vol_break(199))
#' res <- radf_kp(y, minw = 20)
#' print(res)
#'
#' # radf_mc_cv() applies unmodified (see Details)
#' cv <- radf_mc_cv(n = attr(res, "n"), minw = 20)
#' summary(res, cv = cv)
#' autoplot(res, cv = cv)
#'
#' # The version without an intercept and its critical values
#' res0 <- radf_kp(y, minw = 20, intercept = FALSE)
#' cv0 <- radf_kp_cv(n = attr(res0, "n"), minw = 20, intercept = FALSE)
#' summary(res0, cv = cv0)
#' }
#'
#' @family volatility-robust tests
#' @export
radf_kp <- function(
  data,
  minw = NULL,
  kernel = c("gaussian", "uniform"),
  h = NULL,
  intercept = TRUE
) {
  kernel <- match.arg(kernel)
  stopifnot(isTRUE(intercept) || isFALSE(intercept))
  x <- parse_data(data)
  nc <- ncol(x)
  snames <- colnames(x)

  purged <- vector("list", nc)
  for (i in 1:nc) {
    purged[[i]] <- kernel_purge(x[, i], kernel = kernel, h = h)
  }
  purged <- do.call(cbind, purged)
  colnames(purged) <- snames

  if (intercept) {
    return(radf(purged, minw = minw))
  }

  minw <- minw %||% psy_minw(data)
  assert_positive_int(minw, greater_than = 2)
  res <- lapply(1:nc, function(i) kp_noint(purged[, i], minw))
  scalar <- function(nm) setNames(vapply(res, `[[`, numeric(1), nm), snames)
  path <- function(nm) {
    m <- do.call(cbind, lapply(res, `[[`, nm))
    colnames(m) <- snames
    m
  }

  list(
    adf = scalar("adf"),
    badf = path("badf"),
    sadf = scalar("sadf"),
    bsadf = path("bsadf"),
    gsadf = scalar("gsadf")
  ) %>%
    add_attr(
      mat = rbind(0, purged),
      index = index(x),
      series_names = snames,
      minw = minw,
      n = nrow(x),
      lag = 0L
    ) %>%
    add_class("radf_obj")
}

#' Critical Values for the Kernel-Purged PSY Test
#'
#' \code{radf_kp_cv} returns Monte Carlo critical values for
#' \code{\link{radf_kp}}. With an intercept they are those of
#' \code{\link{radf_mc_cv}}. Without one they are the quantiles of the
#' no-intercept recursive Dickey-Fuller statistic on a Gaussian random walk that
#' starts at zero, which by Theorem 2 of Harvey, Leybourne, Taylor & Zu (2024)
#' is the null limit of \eqn{PSY^*_\sigma}.
#'
#' The random walks are not purged, so in samples of a few hundred observations
#' the values are higher than those of the purged statistic and the test is
#' conservative (see \code{\link{radf_kp}}). \code{\link{radf_kp_union}}
#' simulates purged random walks.
#'
#' @param n Number of observations, \code{attr(x, "n")} of the result of
#' \code{\link{radf_kp}} called with the same \code{intercept}.
#' @param minw Minimum window. The default is \code{\link{psy_minw}}.
#' @param nrep Number of Monte Carlo replications.
#' @param intercept Logical, as in \code{\link{radf_kp}}.
#' @param seed Seed for the random number generator.
#'
#' @return A \code{radf_cv} object that \code{summary()}, \code{datestamp()} and
#' \code{autoplot()} accept.
#'
#' @references Harvey, D. I., Leybourne, S. J., Taylor, A. M. R., & Zu, Y.
#' (2024). A new heteroskedasticity-robust test for explosive bubbles.
#' Journal of Time Series Analysis. \doi{10.1111/jtsa.12784}
#'
#' @seealso \code{\link{radf_kp}}, \code{\link{radf_kp_union}}
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#' @examples
#' cv <- radf_kp_cv(100, nrep = 200, intercept = FALSE, seed = 1)
#' tidy(cv)
#'
#' @family volatility-robust tests
#' @export
radf_kp_cv <- function(n, minw = NULL, nrep = 2000L, intercept = TRUE, seed = NULL) {
  stopifnot(isTRUE(intercept) || isFALSE(intercept))
  if (intercept) {
    return(radf_mc_cv(n, minw = minw, nrep = nrep, seed = seed))
  }
  gls_mc_cv(n, minw, nrep, seed, transform = 0L, method = "Kernel-Purged MC") %>%
    add_class("radf_cv", "kp_cv", "mc_cv")
}

#' Union-of-Rejections Kernel-Purged PSY Test
#'
#' \code{radf_kp_union} computes the union-of-rejections test
#' \eqn{UPSY_\sigma} of Harvey, Leybourne, Taylor & Zu (2024, Section 5), which
#' the authors recommend. It rejects the null hypothesis of a unit root when
#' either the kernel-purged statistic with an intercept (\eqn{PSY_\sigma}) or the
#' one without (\eqn{PSY^*_\sigma}) is large, with a common scaling that keeps the
#' size of the combined test at the chosen level. In the simulations of the paper
#' its power is within 0.04 of the better of the two statistics in every setting.
#'
#' The union statistic is
#' \deqn{UPSY_\sigma = \max\left(\frac{cv^*}{cv} PSY_\sigma, PSY^*_\sigma\right),}
#' where \eqn{cv} and \eqn{cv^*} are the 0.05-level critical values of the two
#' statistics. The function simulates all three null distributions from the same
#' Gaussian random walks, each purged as the data are, and returns the
#' statistics with their critical values and p-values.
#'
#' The paper writes the scaling as the inverse ratio applied to
#' \eqn{PSY^*_\sigma}, which puts the union on the scale of \eqn{PSY_\sigma}.
#' Both give the same decision. We use the scale of \eqn{PSY^*_\sigma} because
#' Table I of the paper reports the critical values of the union on that scale.
#'
#' @inheritParams radf_kp
#' @param nrep Number of Monte Carlo replications.
#' @param seed Seed for the random number generator.
#'
#' @return A list of class \code{radf_kp_union_obj} with the statistics of each
#' series (\code{psy}, \code{psy_star}, \code{upsy}), their critical values at
#' the 0.10, 0.05 and 0.01 levels (\code{psy_cv}, \code{psy_star_cv},
#' \code{upsy_cv}), which are the same for every series of the same length, and
#' their Monte Carlo p-values (\code{p_psy}, \code{p_psy_star}, \code{p_upsy}).
#'
#' @references Harvey, D. I., Leybourne, S. J., Taylor, A. M. R., & Zu, Y.
#' (2024). A new heteroskedasticity-robust test for explosive bubbles.
#' Journal of Time Series Analysis. \doi{10.1111/jtsa.12784}
#'
#' @seealso \code{\link{radf_kp}} and \code{\link{radf_kp_cv}} for each
#' statistic on its own, with the \code{summary()} and \code{datestamp()}
#' pipeline.
#'
#' @note The function returns its own class and not \code{radf_obj}, so it does
#' not work with \code{summary()}, \code{\link{datestamp}} and \code{tidy}. It
#' has its own \code{print()} and \code{autoplot()} methods.
#'
#' @section Settings of the authors:
#' Harvey, Leybourne, Taylor & Zu (2024) use a minimum window of 10 percent of
#' the sample, a Gaussian kernel with \code{h = 0.1 * T^(-0.25)}, no lags and
#' 2000 replications. The call is \code{radf_kp_union(y, minw = floor(0.1 * n))}.
#' The default minimum window of exuber is \code{\link{psy_minw}}, as for all its
#' tests.
#' The paper scales with the ratio of critical values at the level of the test.
#' The function always uses the ratio at the 0.05 level. In the limit the ratio
#' is 1.588, 1.574 and 1.552 at the 0.10, 0.05 and 0.01 levels (Table I), so the
#' choice matters little. The paper writes the scaling with asymptotic critical
#' values, while its finite-sample critical values of the union match the ratio
#' of the finite-sample ones, and the function uses those. With 2000
#' replications and the settings of the authors it gives 3.801 and 3.616 at the
#' 0.05 level for 200 and 400 observations, against 3.804 and 3.598 in Table I.
#'
#' We checked the size at the 0.05 level on 1000 random walks of 200
#' observations for each of the eight volatility paths of the paper, logistic
#' shifts by a factor of 1/6, 1/3, 3 or 6 at 40 or 80 percent of the sample.
#' The union rejected between 5.4 and 6.2 percent of them, \eqn{PSY_\sigma}
#' between 5.0 and 6.3 percent and \eqn{PSY^*_\sigma} between 4.8 and 5.2
#' percent. With an abrupt tripling of the volatility at mid-sample the union and
#' \eqn{PSY_\sigma} rejected 7.2 percent and \eqn{PSY^*_\sigma} 4.8 percent.
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#' @examples
#' \donttest{
#' y <- sim_psy1(n = 200, seed = 1, e = sim_vol_break(199))
#' res <- radf_kp_union(y, minw = 20, nrep = 500, seed = 1)
#' print(res)
#' autoplot(res)
#' }
#'
#' @family volatility-robust tests
#' @export
radf_kp_union <- function(
  data,
  minw = NULL,
  kernel = c("gaussian", "uniform"),
  h = NULL,
  nrep = 2000L,
  seed = NULL
) {
  kernel <- match.arg(kernel)
  y <- parse_data(data)
  assert_na(y)
  n <- nrow(y)
  minw <- minw %||% psy_minw(data)
  assert_positive_int(minw, greater_than = 2)
  assert_positive_int(nrep, greater_than = 2)
  if (minw >= n - 2L) {
    stop_glue("Argument 'minw' should be smaller than the number of observations minus two.")
  }
  snames <- colnames(y)
  pcnt <- c(0.9, 0.95, 0.99)

  obs <- vapply(
    seq_len(ncol(y)),
    function(j) kp_gsadf(kernel_purge(y[, j], kernel, h), minw),
    numeric(2)
  )

  # Null paths: the n - 1 first differences of Gaussian random walks, purged
  # as kernel_purge() does.
  Tn <- n - 1L
  W <- kp_weights(Tn, kernel, h %||% (0.1 * Tn^(-0.25)))
  rng_state <- set_rng(seed)
  e <- matrix(rnorm(Tn * nrep), Tn, nrep)
  x <- apply(e / sqrt(W %*% e[-1, , drop = FALSE]^2), 2, cumsum)
  sims <- apply(x, 2, kp_gsadf, minw = minw)

  psy_cv <- quantile_narm(sims[1, ], pcnt)
  psy_star_cv <- quantile_narm(sims[2, ], pcnt)
  ratio <- unname(psy_star_cv[2] / psy_cv[2])
  upsy_sims <- pmax(ratio * sims[1, ], sims[2, ])

  psy <- setNames(obs[1, ], snames)
  psy_star <- setNames(obs[2, ], snames)
  upsy <- pmax(ratio * psy, psy_star)
  pval <- function(stat, null) vapply(stat, function(s) mean(null > s), numeric(1))

  list(
    psy = psy,
    psy_star = psy_star,
    upsy = upsy,
    psy_cv = psy_cv,
    psy_star_cv = psy_star_cv,
    upsy_cv = quantile_narm(upsy_sims, pcnt),
    p_psy = pval(psy, sims[1, ]),
    p_psy_star = pval(psy_star, sims[2, ]),
    p_upsy = pval(upsy, upsy_sims)
  ) %>%
    add_attr(
      series_names = snames,
      method = "Kernel-Purged MC",
      n = n,
      minw = minw,
      iter = nrep,
      kernel = kernel,
      ratio = ratio,
      seed = rng_state
    ) %>%
    add_class("radf_kp_union_obj")
}

#' @export
print.radf_kp_union_obj <- function(x, digits = max(3L, getOption("digits") - 3L), ...) {
  cat_line()
  cat_rule(left = glue("radf_kp_union (minw = {get_minw(x)}, nrep = {get_iter(x)})"))
  cat_line()
  print(
    data.frame(
      series = names(x$psy),
      PSY = x$psy,
      PSY_star = x$psy_star,
      UPSY = x$upsy,
      p_PSY = x$p_psy,
      p_PSY_star = x$p_psy_star,
      p_UPSY = x$p_upsy,
      row.names = NULL
    ),
    digits = digits,
    print.gap = 2L,
    row.names = FALSE
  )
  cat_line()
  cat("Critical values:\n")
  print(rbind(PSY = x$psy_cv, PSY_star = x$psy_star_cv, UPSY = x$upsy_cv), digits = digits)
  cat_line()
}

#' Plot method for radf_kp_union() output
#'
#' Plots the \eqn{PSY_\sigma}, \eqn{PSY^*_\sigma} and union statistics of each
#' series against their Monte Carlo critical values at the chosen significance
#' level.
#'
#' @return A \link[ggplot2]{ggplot}
#' @seealso \code{\link{radf_kp_union}}
#' @param object A \code{radf_kp_union_obj} object.
#' @param sig_lvl Significance level at which to plot the critical value, one of
#' \code{90}, \code{95} (default) or \code{99}.
#' @param ... Further arguments passed to methods. Not used.
#' @export
autoplot.radf_kp_union_obj <- function(object, sig_lvl = 95, ...) {
  assert_sig_lvl(sig_lvl)
  k <- match(sig_lvl, c(90, 95, 99))
  snames <- names(object$psy)
  ns <- length(snames)

  df <- data.frame(
    series = rep(snames, 3),
    stat = factor(
      rep(c("PSY", "PSY*", "UPSY"), each = ns),
      levels = c("UPSY", "PSY*", "PSY")
    ),
    value = c(object$psy, object$psy_star, object$upsy),
    crit = rep(c(object$psy_cv[k], object$psy_star_cv[k], object$upsy_cv[k]), each = ns)
  )
  df$reject <- df$value > df$crit

  ggplot(df, aes(y = stat)) +
    geom_segment(aes(x = crit, xend = value, yend = stat), color = "grey60") +
    geom_point(aes(x = crit), shape = 4, color = "grey40") +
    geom_point(aes(x = value, color = reject), size = 3) +
    scale_color_manual(values = c(`TRUE` = "#d7263d", `FALSE` = "#1b6ca8"), guide = "none") +
    facet_wrap(~series) +
    labs(
      x = NULL,
      y = NULL,
      title = glue("Kernel-purged union test (nrep = {get_iter(object)}, level = {sig_lvl}%)"),
      subtitle = "Dot = statistic, x = critical value; red = rejects, blue = does not"
    ) +
    theme_exuber()
}
