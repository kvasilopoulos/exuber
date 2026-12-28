#' Recursive Augmented Dickey-Fuller Test
#'
#' \code{radf} computes the recursive univariate and panel augmented Dickey-Fuller test statistics (ADF, SADF, GSADF and their backward sequences).
#'
#' @param data A univariate or multivariate numeric time series object, a numeric
#' vector or matrix, or a data.frame. A column may have leading or trailing
#' \code{NA} values, which describes an unbalanced panel in which series enter or
#' exit the sample at different times. Those periods are filled with \code{NA} in
#' \code{badf} and \code{bsadf} and excluded from the \code{adf}, \code{sadf} and
#' \code{gsadf} of that series. Interior \code{NA} values (a gap in the middle of
#' a series) are not supported. When any series is padded in this way, the panel
#' statistics (\code{bsadf_panel} and \code{gsadf_panel}) are not available, and
#' the function returns \code{NA} for them with a warning.
#' @param minw A positive integer. The minimum window size (default =
#' \eqn{(0.01 + 1.8/\sqrt{T})T}{(0.01 + 1.8 / sqrt(T))T}, where T denotes the sample size).
#' @param lag A non-negative integer. The lag length of the Augmented Dickey-Fuller regression (default = 0L).
#'
#' @details \code{radf()} is vectorized: it handles several series at once. The panel
#' statistics are computed as a by-product of the univariate estimations, at
#' almost no additional cost.
#'
#' @section Settings of the authors:
#' The defaults are those of Phillips, Shi & Yu (2015). They recommend a minimum
#' window of \eqn{0.01 + 1.8/\sqrt{T}}{0.01 + 1.8/sqrt(T)} of the sample
#' (Section 2.3), which is 90 of the 1680 months in their S&P 500 application, and
#' use no lags there. They advise a small fixed lag. In their Table 2 the GSADF
#' test at the 5% level rejects a true unit root 6.1% of the time with no lags,
#' 13.0% with one and 78.7% with six (100 observations), and choosing the lag by
#' BIC with at most three gives 18.9%. In their simulations of the dating rule the
#' window has 12 of 100 observations.
#'
#' Phillips, Wu & Yu (2011) use the \code{sadf} statistic, a minimum window of
#' 10% of the sample and up to 12 lags, dropping the last one until it is
#' significant at the 5% level. exuber has no such search. With a chosen lag
#' \code{k} the call is \code{radf(y, minw = floor(0.1 * n), lag = k)}. They date a
#' bubble with the critical value \code{log(log(s))/100}, where \code{s} is the
#' number of observations up to that date. exuber uses the 5% value of the
#' Dickey-Fuller distribution, -0.08, and their rule is not available.
#'
#' @return A list that contains the unit root test statistics (sequence):
#'   \item{adf}{Augmented Dickey-Fuller}
#'   \item{badf}{Backward Augmented Dickey-Fuller}
#'   \item{sadf}{Supremum Augmented Dickey-Fuller}
#'   \item{bsadf}{Backward Supremum Augmented Dickey-Fuller}
#'   \item{gsadf}{Generalized Supremum Augmented Dickey-Fuller}
#'   \item{bsadf_panel}{Panel Backward Supremum Augmented Dickey-Fuller}
#'   \item{gsadf_panel}{Panel Generalized Supremum Augmented Dickey-Fuller}
#'
#' And attributes:
#'   \item{mat}{The matrix used in the estimation.}
#'   \item{index}{The index parsed from the dataset.}
#'   \item{lag}{The lag used in the estimation.}
#'   \item{n}{The number of rows.}
#'   \item{minw}{The minimum window used in the estimation.}
#'   \item{series_names}{The series names.}
#'
#' @references Phillips, P. C. B., Wu, Y., & Yu, J. (2011). Explosive Behavior
#' in The 1990s Nasdaq: When Did Exuberance Escalate Asset Values? International
#' Economic Review, 52(1), 201-226.
#'
#' @references Phillips, P. C. B., Shi, S., & Yu, J. (2015). Testing for
#' Multiple Bubbles: Historical Episodes of Exuberance and Collapse in the
#' S&P 500. International Economic Review, 56(4), 1043-1078.
#' \doi{10.1111/iere.12132}
#'
#' @references Pavlidis, E., Yusupova, A., Paya, I., Peel, D., Martínez-García,
#' E., Mack, A., & Grossman, V. (2016). Episodes of exuberance in housing markets:
#' in search of the smoking gun. The Journal of Real Estate Finance and Economics,
#' 53(4), 419-449.
#' \doi{10.1007/s11146-015-9531-2}
#'
#' @export
#'
#' @examples
#' \donttest{
#' # We will use simulated data that are stored as data
#' sim_data
#'
#' rsim <- radf(sim_data)
#'
#' str(rsim)
#'
#' # We would also use data that contain a Date column
#' sim_data_wdate
#'
#' rsim_wdate <- radf(sim_data_wdate)
#'
#' tidy(rsim_wdate)
#'
#' augment(rsim_wdate)
#'
#' tidy(rsim_wdate, panel = TRUE)
#'
#' head(index(rsim_wdate))
#'
#' # For lag = 1 and minimum window = 20
#' rsim_20 <- radf(sim_data, minw = 20, lag = 1)
#' }
radf <- function(data, minw = NULL, lag = 0L) {
  x <- parse_data(data)
  minw <- minw %||% psy_minw(data)
  nc <- ncol(x)
  n <- nrow(x)

  ranges <- na_edges(x)
  uneven <- any(ranges["start", ] != 1L) || any(ranges["end", ] != n)
  valid_len <- ranges["end", ] - ranges["start", ] + 1L

  assert_positive_int(minw, greater_than = 2)
  assert_positive_int(lag, strictly = FALSE)
  if (any(valid_len - lag <= minw)) {
    stop_glue(
      "Argument 'minw' should be smaller than the number of non-NA ",
      "observations minus the lag, for every series."
    )
  }

  pointer <- n - minw - lag
  snames <- colnames(x)
  adf <- sadf <- gsadf <- drop(matrix(0, 1, nc, dimnames = list(NULL, snames)))
  badf <- bsadf <- matrix(NA_real_, pointer, nc, dimnames = list(NULL, snames))

  for (i in 1:nc) {
    start <- ranges["start", i]
    offset <- start - 1L
    yi <- x[start:ranges["end", i], i]
    yxmat <- unroot(yi, lag = lag)
    results <- rls_gsadf(yxmat, min_win = minw, lag = lag)

    pointer_i <- length(yi) - minw - lag
    badf[offset + seq_len(pointer_i), i] <- results[1:pointer_i]
    adf[i] <- results[pointer_i + 1]
    sadf[i] <- results[pointer_i + 2]
    gsadf[i] <- results[pointer_i + 3]
    bsadf[offset + seq_len(pointer_i), i] <- results[-c(1:(pointer_i + 3))]
  }

  if (uneven) {
    bsadf_panel <- rep(NA_real_, pointer)
    gsadf_panel <- NA_real_
    warning_glue(
      "the panel statistic ('bsadf_panel'/'gsadf_panel') is not available ",
      "for an uneven panel (leading/trailing NA padding detected); ",
      "returning NA."
    )
  } else {
    bsadf_panel <- rowMeans(bsadf)
    gsadf_panel <- max(bsadf_panel)
  }

  list(
    adf = adf,
    badf = badf,
    sadf = sadf,
    bsadf = bsadf,
    gsadf = gsadf,
    bsadf_panel = bsadf_panel,
    gsadf_panel = gsadf_panel
  ) %>%
    add_attr(
      mat = x,
      index = index(x),
      series_names = snames,
      minw = minw,
      lag = lag,
      n = n,
      valid_range = ranges
    ) %>%
    add_class("radf_obj")
}

#' @export
print.radf_obj <- function(x, digits = max(3L, getOption("digits") - 3L), ...) {
  cat_line()
  cat_rule(
    left = glue("radf (minw = {get_minw(x)}, lag = {get_lag(x)})")
  )
  cat_line()

  print(format(as.data.frame(tidy(x)), digits = digits), print.gap = 2L, row.names = FALSE)
  cat_line()

  print(
    format(as.data.frame(tidy(x, panel = TRUE)), digits = digits),
    print.gap = 2L,
    row.names = FALSE
  )
  cat_line()
}

#' @export
print.radf_cv <- function(x, digits = max(3L, getOption("digits") - 3L), ...) {
  iter_char <- if (is_mc(x) || inherits(x, "recovery_cv")) "nrep" else "nboot"
  lag_str <- if (is_sb(x)) paste0(", lag = ", get_lag(x)) else ""
  cat_line()
  cat_rule(
    left = glue("{get_method(x)} (minw = {get_minw(x)}, {iter_char} = {get_iter(x)}{lag_str})")
  )
  cat_line()

  print(format(as.data.frame(tidy(x)), digits = digits), print.gap = 2L, row.names = FALSE)
  cat_line()
}
