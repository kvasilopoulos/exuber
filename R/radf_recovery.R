# Phillips & Shi (2014, Econometric Theory), "Financial Bubble Implosion
# and Reverse Regression" ("PS14"). See docs/
# dating-and-root-inference.md, "Reverse-regression recovery dating", for
# the full evaluation this implements.
#
# Mechanism (their eq. 7-9): reverse the series (X*_t := X_{T+1-t}), run
# the same double-recursive sup-ADF (BSADF) scan radf() already computes
# on X*, and map the crossing-time fractions back to the original time
# index. A mildly-explosive-then-collapsing process, reversed, turns its
# collapse regime into an explosive regime in reverse time and vice versa
# -- so "detect the crisis origination and market recovery dates" becomes
# "detect explosiveness in the reversed series," reusing radf()'s
# existing bsadf recursion with no new point statistic. Their g_hat_e
# (first reverse-time up-crossing) maps to the market RECOVERY date
# (f_hat_r = 1 - g_hat_e); their g_hat_c (the following down-crossing,
# searched only after g_hat_e) maps to the ORIGINAL series' crisis
# ORIGINATION/collapse-onset date (f_hat_c = 1 - g_hat_c) -- a
# reverse-regression-derived alternative to the collapse date PSY's
# forward test already dates, not a second/later event.
#
# Critical values. Under the null the reversed path is a random walk plus a
# constant: rev(cumsum(e)) equals e_1 + ... + e_n plus the random walk with
# increments -e_n, ..., -e_2, and those increments are iid N(0, 1). Every
# window regression has an intercept, so the constant drops out, and the
# reverse statistic has exactly the null distribution of the forward one
# (checked to 1e-14 on single paths; see docs/dating-and-root-inference.md).
# Theorem 1 of the paper writes the same limit in terms of the original-time
# Brownian motion W, which is where its 1/2 g_w term comes from; in terms of
# the reversed process W*(s) = W(1) - W(1 - s) it is the forward limit.
# radf_recovery_cv() therefore runs the Monte Carlo loop of radf_mc_cv().

radf_recovery_ <- function(n, minw, nrep, seed = NULL, lag = 0) {
  assert_n(n)
  assert_positive_int(n, greater_than = 5)
  assert_positive_int(nrep)
  minw <- minw %||% psy_minw(n)
  assert_positive_int(minw, greater_than = 2)
  assert_positive_int(lag, strictly = FALSE)

  set_rng(seed)
  nthreads <- sim_threads()
  results <- radf_mc_cpp(n, minw, nrep, lag, sim_seed(), nthreads)

  n_minw <- n - minw - lag
  badf_crit <- results[1:n_minw, ]
  gsadf_crit <- results[n_minw + 3, ]

  list(badf = badf_crit, gsadf = gsadf_crit) %>%
    add_attr(
      index = 1:n,
      method = "Monte Carlo (reverse)",
      n = n,
      minw = minw,
      iter = nrep,
      lag = lag,
      seed = get_rng_state(seed),
      parallel = nthreads > 1
    )
}

#' Monte Carlo Critical Values for Reverse-Regression Recovery Dating
#'
#' Computes critical values for the reverse-regression BSADF statistic that
#' \code{\link{radf_recovery}} uses. Under the null, a reversed random walk is a
#' random walk plus a constant, and the intercept in every window regression
#' removes the constant. The reverse statistic therefore has the null distribution
#' of the forward one, and the function runs the Monte Carlo simulation of
#' \code{\link{radf_mc_cv}}. It differs from \code{radf_mc_cv()} in what it
#' returns: the GSADF critical value that gates the dating, and the \code{bsadf}
#' boundary in reverse time.
#'
#' @inheritParams radf_mc_cv
#'
#' @return A list of class \code{radf_cv} with two elements. \code{gsadf_cv} is a
#' named vector of critical values (\code{90%}, \code{95%}, \code{99%}) for the
#' GSADF statistic of the reversed series, which \code{\link{radf_recovery}} uses
#' to decide whether a series is dated at all. \code{bsadf_cv} is a matrix of
#' critical values with the same columns and one row for each reverse-time
#' position, aligned in the same way as the \code{bsadf_cv} of
#' \code{\link{radf_mc_cv}} is aligned to \code{radf()$bsadf}.
#'
#' @note \code{print()} and \code{tidy()} show the GSADF critical values only,
#' because the object has no \code{adf_cv} or \code{sadf_cv}. Inspect
#' \code{cv$bsadf_cv} directly for the date-by-date boundary.
#'
#' @section Status:
#' `r lifecycle::badge("experimental")`
#'
#' @seealso \code{\link{radf_recovery}}, \code{\link{radf_mc_cv}}
#'
#' @importFrom stats quantile
#'
#' @examples
#' \donttest{
#' cv <- radf_recovery_cv(n = 100, minw = 20, nrep = 200)
#' range(cv$bsadf_cv)
#' }
#'
#' @family critical values
#' @export
radf_recovery_cv <- function(n, minw = NULL, nrep = 1000L, seed = NULL, lag = 0) {
  pcnt <- c(0.9, 0.95, 0.99)

  results <- radf_recovery_(n, minw = minw, nrep = nrep, seed = seed, lag = lag)

  bsadf_crit <- apply(results$badf, 2, cummax) %>%
    apply(1, quantile, probs = pcnt) %>%
    t()
  colnames(bsadf_crit) <- paste0(pcnt * 100, "%")
  gsadf_crit <- quantile(results$gsadf, probs = pcnt)

  list(gsadf_cv = gsadf_crit, bsadf_cv = bsadf_crit) %>%
    inherit_attrs(results) %>%
    add_class("radf_cv", "recovery_cv")
}

#' Reverse-Regression Dating of Crisis Origination and Market Recovery
#'
#' \code{radf_recovery} implements the reverse-regression dating of Phillips & Shi
#' (2014). It reverses the series and runs the existing bsadf recursion of
#' \code{radf()} on it. It then locates the first up-crossing of the critical-value
#' boundary of \code{\link{radf_recovery_cv}}, which is the market recovery date, and the
#' next down-crossing, which is the crisis (collapse) origination date in the
#' original series. Both are mapped back to the original time index.
#'
#' @details
#' The function returns two dates for each series. \code{f_c} is the crisis
#' origination (collapse-onset) date, a reverse-regression alternative to the
#' collapse date that \code{\link{datestamp}} already dates from the forward test.
#' \code{f_r} is the market recovery date, and \code{f_c <= f_r} always holds by
#' construction, because the down-crossing is searched only after the
#' up-crossing. If no up-crossing is found, neither date is identified (\code{NA},
#' \code{detected = FALSE}). If an up-crossing is found but no later down-crossing
#' occurs before the reverse-time sample ends, \code{f_c} is \code{NA} and
#' \code{censored = TRUE}, which means that the crisis origination predates the
#' observed sample.
#'
#' A series is dated only when the GSADF statistic of the reversed series exceeds
#' its critical value from \code{\link{radf_recovery_cv}}. The date-by-date
#' boundary is a pointwise critical value, so a random walk crosses it somewhere in
#' the sample far more often than the nominal level (in about a quarter of samples
#' at n = 100 and the 95% level, as with the forward boundary of
#' \code{\link{radf_mc_cv}}). Requiring the sample-wide test to reject first brings
#' the false-detection rate back to the nominal level, in the same way as
#' \code{\link{datestamp}} gives no episodes to a series that does not reject.
#'
#' \code{min_duration} is the minimum duration \eqn{L_T} that Phillips & Shi
#' (2014, eq. 5-6) take from Phillips, Shi & Yu: a run of exceedances shorter than
#' \code{min_duration} periods is treated as noise and skipped, and the dates come
#' from the first run that lasts long enough. The default \code{0} applies the
#' crossing rule of eq. 8-9 literally. \code{\link{psy_ds}} gives the usual
#' choice, \eqn{\log(T)} rounded.
#'
#' Which value to use depends on the crash. In reverse time a crash is the run of
#' exceedances, so a sudden crash gives a short run, and a minimum duration skips it.
#' In 2000 simulated series of 200 observations with a sudden crash,
#' \code{psy_ds(n)} lowers the share of series that are dated from 88% to 5%. Keep
#' \code{0} for such a crash, as the authors advise. When the collapse lasts a tenth
#' of the sample, \code{psy_ds(n)} dates 91% of the series, against 92%, and lowers
#' the mean absolute error of \code{f_c} from 13.8 to 7.4 observations.
#'
#' @section Caveats:
#' `r lifecycle::badge("experimental")`
#'
#' \strong{Validation status (2026-12-29).} On synthetic
#' collapse-then-recovery data (n = 100, 40 series) the recovery date \code{f_r}
#' has a bias of a few observations, in line with the Monte Carlo study of the
#' paper. With \code{min_duration = 0} the crisis origination date \code{f_c} is
#' biased late, by 13 observations on average. A short run of exceedances caused
#' by noise in the recovery segment counts as the first up-crossing, and the down
#' crossing that ends it then falls inside the recovery period. With
#' \code{min_duration = psy_ds(n)} the mean bias of \code{f_c} is under two
#' observations and its mean absolute error falls from 19 to 7, close to that of
#' \code{f_r}. This gain does not carry over to sudden crashes, see Details. The function emits a short pointer to this section as a message
#' the first time it is called with \code{min_duration = 0} in an R session (use
#' \code{\link{suppressMessages}} to silence it) and stores it as
#' \code{attr(x, "caveat")} on the returned object. See
#' docs/dating-and-root-inference.md for the full numbers.
#'
#' @section Settings of the authors:
#' Phillips & Shi (2014) apply the crossing rule to every series. The condition that
#' the GSADF statistic of the reversed series rejects is ours, and it cannot be
#' switched off. Without it the rule dates 26.5% of random walks at the 5% level
#' (n = 100), and with it 4.5%.
#'
#' In their simulations the authors use a minimum window of 24 observations for a
#' sample of 100, no lags and critical values from 2000 replications. The call is
#' \code{radf_recovery(y, minw = 24, nrep = 2000)}. The default window is
#' \code{\link{psy_minw}}, which is 19 for 100 observations, and the default of 1000
#' replications saves time. In their application they also ask for a minimum duration
#' of one year (\code{min_duration = 12} with monthly data) and select up to 4 lags
#' by BIC, which is not available.
#'
#' @inheritParams radf
#' @param nrep Number of Monte Carlo replications for the critical value in
#' \code{\link{radf_recovery_cv}}.
#' @param sig_lvl Significance level, one of \code{90}, \code{95}, \code{99}.
#' @param seed Optional seed for the Monte Carlo draws.
#' @param min_duration Minimum number of consecutive periods above the boundary for
#' a run to count as an episode. The default \code{0} keeps every run and suits a
#' sudden crash. Use \code{psy_ds(n)} when the collapse lasts several periods. See
#' Details.
#'
#' @return An object of class \code{radf_recovery_obj}: a list with \code{f_c} and
#' \code{f_r} (the estimated dates, \code{NA} if not identified), \code{detected}
#' (logical, whether the series was dated at all) and \code{censored} (logical,
#' whether \code{f_c} is left-censored by the start of the reverse-time sample).
#'
#' @references Phillips, P. C. B., & Shi, S. (2014). Financial Bubble
#' Implosion and Reverse Regression. Cowles Foundation Discussion Paper
#' No. 1967, Yale University. Published in Econometric Theory.
#'
#' @seealso \code{\link{datestamp}} for the forward, non-reversed dating of
#' origination and collapse that this function complements.
#'
#' @note The function returns its own class and not `radf_obj`, so it does not work
#' with `summary()`, `\link{datestamp}` and `tidy`. It has its own `print()` and
#' `autoplot()` methods instead.
#' `print()` shows the origination and recovery dates. See
#' `vignette("naming-and-analysis", package = "exuber")` for which functions fit
#' the shared pipeline and which do not.
#'
#' @examples
#' \donttest{
#' # The expansion, bubble, collapse and recovery process of sim_ps1()
#' y <- sim_ps1(n = 100, seed = 1)
#' res <- radf_recovery(y, minw = 15, nrep = 200, seed = 1, min_duration = psy_ds(y))
#' print(res)
#'
#' # Plot the series with the estimated collapse (f_c) and recovery (f_r) points
#' autoplot(res)
#' }
#'
#' @family dating
#' @export
radf_recovery <- function(
  data,
  minw = NULL,
  lag = 0,
  nrep = 1000L,
  sig_lvl = 95,
  seed = NULL,
  min_duration = 0L
) {
  assert_positive_int(min_duration, strictly = FALSE)
  caveat <- NULL
  if (min_duration == 0) {
    caveat <- "With min_duration = 0, short noise runs can move f_c. If the collapse lasts several periods, min_duration = psy_ds(n) gives a more accurate f_c; keep 0 for a sudden crash. See ?radf_recovery, Caveats section."
    message_once(caveat)
  }

  assert_sig_lvl(sig_lvl)
  x <- parse_data(data)
  n <- nrow(x)
  minw <- minw %||% psy_minw(n)
  assert_positive_int(minw, greater_than = 2)
  assert_positive_int(lag, strictly = FALSE)

  snames <- colnames(x)
  idx <- attr(x, "index")
  nc <- ncol(x)
  lvl_lab <- paste0(sig_lvl, "%")
  zadj <- minw + lag

  x_rev <- unclass(x)[rev(seq_len(n)), , drop = FALSE]
  rev_fit <- radf(x_rev, minw = minw, lag = lag)
  cv <- radf_recovery_cv(n = n, minw = minw, nrep = nrep, seed = seed, lag = lag)

  f_c <- f_r <- setNames(rep(NA_integer_, nc), snames)
  detected <- censored <- setNames(rep(FALSE, nc), snames)

  for (j in seq_len(nc)) {
    # without a rejection over the whole reversed sample the crossings are chance
    if (rev_fit$gsadf[j] <= cv$gsadf_cv[lvl_lab]) {
      next
    }
    exceed <- rev_fit$bsadf[, j] > cv$bsadf_cv[, lvl_lab]
    runs <- rle(exceed)
    ends <- cumsum(runs$lengths)
    first <- which(runs$values & runs$lengths >= max(min_duration, 1L))[1L]
    if (is.na(first)) {
      next
    }
    detected[j] <- TRUE

    g_e <- ends[first] - runs$lengths[first] + 1L
    g_c <- ends[first] + 1L
    censored[j] <- g_c > length(exceed)

    rev_pos_e <- g_e + zadj
    rev_pos_c <- min(g_c + zadj, n)

    f_r[j] <- n + 1L - rev_pos_e
    if (!censored[j]) f_c[j] <- n + 1L - rev_pos_c
  }

  f_c_date <- vapply(
    f_c,
    function(i) if (is.na(i)) NA_character_ else as.character(idx[i]),
    character(1)
  )
  f_r_date <- vapply(
    f_r,
    function(i) if (is.na(i)) NA_character_ else as.character(idx[i]),
    character(1)
  )

  list(
    f_c = f_c,
    f_r = f_r,
    f_c_date = f_c_date,
    f_r_date = f_r_date,
    detected = detected,
    censored = censored
  ) %>%
    add_attr(
      index = idx,
      series_names = snames,
      minw = minw,
      lag = lag,
      n = n,
      sig_lvl = sig_lvl,
      min_duration = min_duration,
      iter = nrep,
      caveat = caveat,
      mat = x
    ) %>%
    add_class("radf_recovery_obj")
}

#' Plot method for radf_recovery() output
#'
#' Plots each series with vertical markers at the estimated collapse and recovery dates.
#'
#' @param object An object of class \code{radf_recovery_obj}, the output of \code{\link{radf_recovery}}.
#' @param ... Further arguments passed to methods. Not used.
#'
#' @return A \link[ggplot2]{ggplot}
#' @seealso \code{\link{radf_recovery}}
#' @export
autoplot.radf_recovery_obj <- function(object, ...) {
  idx <- index(object)
  breaks <- breaks_tbl(idx, collapse = object$f_c_date, recovery = object$f_r_date)
  autoplot_series_breaks(mat(object), idx, breaks)
}

#' @export
print.radf_recovery_obj <- function(x, digits = max(3L, getOption("digits") - 3L), ...) {
  cat_line()
  cat_rule(
    left = glue(
      "radf_recovery (n = {attr(x, 'n')}, minw = {get_minw(x)}, ",
      "level = {attr(x, 'sig_lvl')}%)"
    )
  )
  cat_line()
  cat_caveat(x)
  print(
    data.frame(
      series = names(x$f_c),
      f_c = x$f_c_date,
      f_r = x$f_r_date,
      detected = x$detected,
      censored = x$censored,
      row.names = NULL
    ),
    digits = digits,
    print.gap = 2L,
    row.names = FALSE
  )
  cat_line()
}
