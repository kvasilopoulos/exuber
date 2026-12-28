# Harvey, Leybourne & Sollis (2017, Journal of Empirical Finance,
# "Improving the accuracy of asset price bubble start and end date
# estimators"; "HLS"). See docs/dating-and-root-inference.md,
# "SSR/BIC dating vs. PSY recursive dating", section 1, for the full
# evaluation this implements -- all four model/BIC formulas below were
# re-verified there against rendered PDF pages, not just pdftotext.
#
# Replaces PSY's threshold-crossing dating rule with a model-based
# SSR-minimisation + BIC rule: four candidate regime-dummy regressions
# (Delta y_t on regime-indicator dummies and dummy-interacted y_{t-1}),
# each fit by residual-sum-of-squares minimisation over candidate break
# fractions, with BIC selecting among the four.
#
# A structural simplification that makes this tractable in pure R with
# no repeated lm() calls: because the four models' dummy windows never
# overlap, each candidate partition's TOTAL SSR is exactly the SUM of
# independent per-segment OLS fits (a segment with no active dummy has
# zero fitted parameters, SSR = sum(Delta y_t^2); a segment with an
# active dummy is a plain intercept+slope OLS fit of Delta y_t on
# y_{t-1}). Every segment's SSR is then a closed-form ratio of
# cumulative sums (Sx, Sxx, Sz, Szz, Sxz), the same style of O(1)-per-
# candidate lookup dating_pdc.R's pdc_find_break() already uses for its
# own (differently-specified, no-intercept) breakpoint search -- so the
# joint grid search over 1-3 breakpoints needs no new-per-candidate
# regression fit at all, only prefix-sum differences.

hls_prefix_sums <- function(y) {
  n1 <- length(y) - 1L
  x <- y[1:n1]
  z <- y[2:(n1 + 1L)] - y[1:n1]
  list(
    cx = c(0, cumsum(x)),
    cx2 = c(0, cumsum(x^2)),
    cz = c(0, cumsum(z)),
    cz2 = c(0, cumsum(z^2)),
    cxz = c(0, cumsum(x * z)),
    n1 = n1
  )
}

# Vectorized SSR of the segment(s) with i-index in (lo, hi], where lo/hi
# may be vectors of equal length (or one a scalar recycled against the
# other). `fit = FALSE`: no active dummy, zero fitted parameters,
# SSR = sum(z^2). `fit = TRUE`: intercept + slope OLS of z on x.
hls_segment_ssr <- function(ps, lo, hi, fit) {
  Sx <- ps$cx[hi + 1L] - ps$cx[lo + 1L]
  Sxx <- ps$cx2[hi + 1L] - ps$cx2[lo + 1L]
  Sz <- ps$cz[hi + 1L] - ps$cz[lo + 1L]
  Szz <- ps$cz2[hi + 1L] - ps$cz2[lo + 1L]
  if (!fit) {
    return(Szz)
  }
  Sxz <- ps$cxz[hi + 1L] - ps$cxz[lo + 1L]
  n_seg <- hi - lo
  b <- (n_seg * Sxz - Sx * Sz) / (n_seg * Sxx - Sx^2)
  a <- (Sz - b * Sx) / n_seg
  Szz - a * Sz - b * Sxz
}

# Intercept + slope OLS coefficients of z on x over the segment (lo, hi]
# (same closed form as hls_segment_ssr(..., fit = TRUE), returning the
# coefficients themselves rather than the SSR -- used by dating_knp.R).
hls_segment_coef <- function(ps, lo, hi) {
  Sx <- ps$cx[hi + 1L] - ps$cx[lo + 1L]
  Sxx <- ps$cx2[hi + 1L] - ps$cx2[lo + 1L]
  Sz <- ps$cz[hi + 1L] - ps$cz[lo + 1L]
  Sxz <- ps$cxz[hi + 1L] - ps$cxz[lo + 1L]
  n_seg <- hi - lo
  b <- (n_seg * Sxz - Sx * Sz) / (n_seg * Sxx - Sx^2)
  a <- (Sz - b * Sx) / n_seg
  c(intercept = a, slope = b)
}

hls_model1 <- function(y, ps, trim) {
  n1 <- ps$n1
  k_min <- max(2L, ceiling(trim * n1))
  taus <- k_min:(n1 - k_min)
  # HLS's sign constraint: the series must end above where the bubble
  # started (y_T > y_{tau1}) -- an upward-explosive-to-sample-end reading.
  taus <- taus[y[n1 + 1L] > y[taus + 1L]]
  if (length(taus) == 0L) {
    return(list(tau1 = NA_integer_, ssr = Inf))
  }
  ssr <- hls_segment_ssr(ps, 0L, taus, FALSE) + hls_segment_ssr(ps, taus, n1, TRUE)
  best <- which.min(ssr)
  list(tau1 = taus[best], ssr = ssr[best])
}

# Shared by Model 2 (post-bubble tail unfitted) and Model 3 (post-bubble
# tail fitted as its own collapse regime) -- `right_fit` toggles which.
hls_model23 <- function(y, ps, trim, right_fit) {
  n1 <- ps$n1
  k_min <- max(2L, ceiling(trim * n1))
  best <- list(ssr = Inf, tau1 = NA_integer_, tau2 = NA_integer_)
  tau1_max <- n1 - 2L * k_min
  if (tau1_max < k_min) {
    return(best)
  }
  for (tau1 in k_min:tau1_max) {
    tau2 <- (tau1 + k_min):(n1 - k_min)
    # HLS's own sign constraint (confirmed via HLW's restatement, their
    # eq. for Model 3): the "peak" y_{tau2} must exceed both the bubble's
    # own starting level AND wherever the series ends up after the fitted
    # collapse regime -- Model 2 has no such terminal point to compare
    # against (its post-tau2 segment is unfitted drift, not a collapse
    # regime with its own endpoint), so only right_fit=TRUE (Model 3) gets
    # the second constraint.
    valid <- y[tau2 + 1L] > y[tau1 + 1L]
    if (right_fit) {
      valid <- valid & (y[tau2 + 1L] > y[n1 + 1L])
    }
    tau2 <- tau2[valid]
    if (length(tau2) == 0L) {
      next
    }
    ssr <- hls_segment_ssr(ps, 0L, tau1, FALSE) +
      hls_segment_ssr(ps, tau1, tau2, TRUE) +
      hls_segment_ssr(ps, tau2, n1, right_fit)
    j <- which.min(ssr)
    if (ssr[j] < best$ssr) best <- list(tau1 = tau1, tau2 = tau2[j], ssr = ssr[j])
  }
  best
}

hls_model4 <- function(y, ps, trim) {
  n1 <- ps$n1
  k_min <- max(2L, ceiling(trim * n1))
  best <- list(ssr = Inf, tau1 = NA_integer_, tau2 = NA_integer_, tau3 = NA_integer_)
  tau1_max <- n1 - 3L * k_min
  if (tau1_max < k_min) {
    return(best)
  }
  for (tau1 in k_min:tau1_max) {
    tau2_max <- n1 - 2L * k_min
    tau2_seq <- (tau1 + k_min):tau2_max
    for (tau2 in tau2_seq) {
      if (y[tau2 + 1L] <= y[tau1 + 1L]) {
        next
      }
      tau3 <- (tau2 + k_min):(n1 - k_min)
      # As in Model 3, the "peak" y_{tau2} must also exceed the endpoint
      # of the fitted collapse regime, y_{tau3} -- otherwise it is not a
      # genuine peak (see hls_model23()'s comment on the same constraint).
      tau3 <- tau3[y[tau2 + 1L] > y[tau3 + 1L]]
      if (length(tau3) == 0L) {
        next
      }
      ssr <- hls_segment_ssr(ps, 0L, tau1, FALSE) +
        hls_segment_ssr(ps, tau1, tau2, TRUE) +
        hls_segment_ssr(ps, tau2, tau3, TRUE) +
        hls_segment_ssr(ps, tau3, n1, FALSE)
      j <- which.min(ssr)
      if (ssr[j] < best$ssr) {
        best <- list(tau1 = tau1, tau2 = tau2, tau3 = tau3[j], ssr = ssr[j])
      }
    }
  }
  best
}

hls_bic <- function(ssr, n, df) n * log(ssr / n) + df * log(n)

# Fits the requested subset of HLS's four models to a single series `y`
# (a plain numeric vector, e.g. a full series or -- for dating_hlw()'s
# per-window step -- a contiguous sub-window of one) and BIC-selects
# among them. Breakpoints are returned in `y`'s own i-index space (1-based,
# same convention as hls_model1()/hls_model23()/hls_model4() and
# hls_segment_ssr()); callers map them to actual dates/positions.
hls_fit_series <- function(y, trim, models = 1:4) {
  n <- length(y)
  ps <- hls_prefix_sums(y)
  fits <- list(NULL, NULL, NULL, NULL)
  dfs <- c(3L, 4L, 6L, 7L)
  bic <- rep(NA_real_, 4)

  if (1 %in% models) {
    fits[[1]] <- hls_model1(y, ps, trim)
    bic[1] <- hls_bic(fits[[1]]$ssr, n, dfs[1])
  }
  if (2 %in% models) {
    fits[[2]] <- hls_model23(y, ps, trim, right_fit = FALSE)
    bic[2] <- hls_bic(fits[[2]]$ssr, n, dfs[2])
  }
  if (3 %in% models) {
    fits[[3]] <- hls_model23(y, ps, trim, right_fit = TRUE)
    bic[3] <- hls_bic(fits[[3]]$ssr, n, dfs[3])
  }
  if (4 %in% models) {
    fits[[4]] <- hls_model4(y, ps, trim)
    bic[4] <- hls_bic(fits[[4]]$ssr, n, dfs[4])
  }

  jopt <- which.min(bic)
  fit <- fits[[jopt]]
  breaks <- switch(
    jopt,
    `1` = c(tau1 = fit$tau1),
    `2` = c(tau1 = fit$tau1, tau2 = fit$tau2),
    `3` = c(tau1 = fit$tau1, tau2 = fit$tau2),
    `4` = c(tau1 = fit$tau1, tau2 = fit$tau2, tau3 = fit$tau3)
  )
  list(model = jopt, breaks = breaks, bic = bic)
}

#' SSR/BIC Bubble Dating (Harvey, Leybourne & Sollis 2017)
#'
#' \code{dating_hls} dates a single bubble episode by fitting four candidate
#' regime-dummy regressions of \code{Delta y_t} on \code{y_{t-1}}
#' (unit-root-to-end, unit-root-bubble-unit-root, unit-root-bubble-collapse and
#' unit-root-bubble-collapse-unit-root). It fits each by minimizing the residual
#' sum of squares over candidate break fractions and selects among them by BIC.
#'
#' \code{\link{datestamp}} uses threshold crossing on the recursive BSADF
#' statistic, and \code{\link{dating_pdc}} uses a fixed structure of three or four
#' regimes with breaks that are estimated sequentially and not jointly. This
#' function searches for the breakpoints jointly within each of four candidate
#' regime structures and lets the BIC pick the structure itself. It can therefore
#' distinguish a bubble that collapses to a new stationary regime (Model 3) from a
#' bubble that fully reverts to a unit root (Model 4) and from a bubble that is
#' still ongoing at the end of the sample (Model 1), which the fixed regime count of
#' \code{dating_pdc} cannot. The cost is a joint grid search, in place of the
#' sequential scan of \code{dating_pdc} that finds one break at a time.
#'
#' @note This is an SSR/BIC model-selection dating procedure and not a hypothesis
#' test, so it needs no critical values.
#'
#' @section Settings of the authors:
#' Harvey, Leybourne & Sollis (2017) use a minimum regime length \eqn{s} of 0.1 of
#' the sample in their simulations (200 observations) and 0.05 in their application
#' (389 observations). The default is the second value, and \code{trim = 0.1} gives
#' the first. They let the collapse regime be half as long (\eqn{s/2}) and the final
#' regime as short as one observation. Here \code{trim} applies to every regime, so
#' a shorter collapse, or a recovery that starts very close to the end of the
#' sample, cannot be dated. This part of their version is not available.
#'
#' The authors date a series only after the GSADF test rejects at the 5\% level,
#' with one lag and critical values from 10,000 replications. This function does not
#' run the test. Use \code{radf(y, lag = 1)} with
#' \code{radf_mc_cv(n, nrep = 10000, lag = 1)} first.
#'
#' @inheritParams radf
#' @param trim Minimum fraction of the (differenced) sample required in every regime
#' (default 0.05, following the choice of Harvey, Leybourne & Sollis in their
#' empirical application. Their simulations use 0.1).
#'
#' @return An object of class \code{dating_hls_obj}: a list with the selected model
#' (\code{model}, one of \code{1:4}), its breakpoint date or dates
#' (\code{origination}, \code{collapse} and \code{recovery}, with \code{NA} for the
#' breakpoints that the selected model does not have), and the BIC value of every
#' candidate model (\code{bic}, which shows how close the selection was).
#'
#' @references Harvey, D. I., Leybourne, S. J., & Sollis, R. (2017).
#' Improving the accuracy of asset price bubble start and end date
#' estimators. Journal of Empirical Finance, 40, 121-138.
#'
#' @seealso \code{\link{dating_pdc}} for the cheaper sequential-splitting
#' alternative that this function complements, and \code{\link{datestamp}} for the
#' original threshold-crossing rule of PSY.
#'
#' @note The function returns its own class and not `radf_obj`, so it does not work
#' with `summary()`, `\link{datestamp}` and `tidy`. It has its own `print()` and
#' `autoplot()` methods instead. `print()` shows the dating table (model, origination, collapse, recovery). See
#' `vignette("naming-and-analysis", package = "exuber")` for which functions fit
#' the shared pipeline and which do not.
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#' @examples
#' \donttest{
#' res <- dating_hls(sim_data$psy1, trim = 0.05)
#' print(res)
#'
#' # Plot the series with the selected model's breakpoint(s) overlaid
#' autoplot(res)
#'
#' # A whole panel at once, with one subplot for each series
#' autoplot(dating_hls(sim_data, trim = 0.05))
#' }
#'
#' @family dating
#' @export
dating_hls <- function(data, trim = 0.05) {
  x <- parse_data(data)
  n <- nrow(x)
  snames <- colnames(x)
  idx <- attr(x, "index")
  nc <- ncol(x)

  model <- setNames(rep(NA_integer_, nc), snames)
  origination <- collapse <- recovery <- setNames(rep(NA_character_, nc), snames)
  bic_mat <- matrix(NA_real_, nrow = nc, ncol = 4, dimnames = list(snames, paste0("model", 1:4)))

  for (j in seq_len(nc)) {
    y <- as.numeric(x[, j])
    res <- hls_fit_series(y, trim, models = 1:4)
    bic_mat[j, ] <- res$bic
    model[j] <- res$model

    dates <- vapply(res$breaks, function(b) as.character(idx[b + 1L]), character(1))
    origination[j] <- unname(dates["tau1"])
    if ("tau2" %in% names(dates)) {
      collapse[j] <- unname(dates["tau2"])
    }
    if ("tau3" %in% names(dates)) recovery[j] <- unname(dates["tau3"])
  }

  list(
    model = model,
    origination = origination,
    collapse = collapse,
    recovery = recovery,
    bic = bic_mat
  ) %>%
    add_attr(index = idx, series_names = snames, n = n, trim = trim, mat = x) %>%
    add_class("dating_hls_obj")
}

#' @export
print.dating_hls_obj <- function(x, digits = max(3L, getOption("digits") - 3L), ...) {
  cat_line()
  cat_rule(left = glue("dating_hls (n = {attr(x, 'n')}, trim = {attr(x, 'trim')})"))
  cat_line()
  print(
    data.frame(
      series = names(x$model),
      model = x$model,
      origination = x$origination,
      collapse = x$collapse,
      recovery = x$recovery,
      row.names = NULL
    ),
    digits = digits,
    print.gap = 2L,
    row.names = FALSE
  )
  cat_line()
}

#' Plot method for dating_hls() output
#'
#' Plots each series with vertical markers at the estimated origination, collapse and recovery dates.
#'
#' @param object An object of class \code{dating_hls_obj}, the output of \code{\link{dating_hls}}.
#' @param ... Further arguments passed to methods. Not used.
#'
#' @return A \link[ggplot2]{ggplot}
#' @seealso \code{\link{dating_hls}}
#' @export
autoplot.dating_hls_obj <- function(object, ...) {
  idx <- index(object)
  breaks <- breaks_tbl(
    idx,
    origination = object$origination,
    collapse = object$collapse,
    recovery = object$recovery
  )
  autoplot_series_breaks(mat(object), idx, breaks)
}
