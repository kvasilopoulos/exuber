# Helpers -----------------------------------------------------------------

#' Helper functions in accordance to PSY(2015)
#'
#' \code{psy_minw} and \code{psy_ds} use the rules of thumb proposed by Phillips
#' et al. (2015) to compute the minimum window size and the minimum duration of an
#' episode of exuberance, respectively.
#'
#' @inheritParams radf_mc_cv
#' @return \code{psy_minw}: a single integer, the minimum window length.
#'   \code{psy_ds}: with \code{rule = 1}, a single integer, the minimum episode
#'   duration in observations (the value to pass to \code{min_duration}). With
#'   \code{rule = 2}, the same minimum as a fraction of the sample.
#' @export
#' @importFrom rlang is_scalar_atomic
#' @examples
#' psy_minw(100)
#' psy_ds(100)
psy_minw <- function(n) {
  if (!is_n(n)) {
    n <- NROW(n)
  }
  floor((0.01 + 1.8 / sqrt(n)) * n)
}

#' @rdname psy_minw
#' @param rule Rule to compute the minimum duration of an episode (default: rule = 1,
#' where T denotes the sample size). Rule 1 corresponds to log(T), while rule 2 to log(T)/T.
#' @param delta Frequency-dependent parameter (default; delta = 1).
#'   See details.
#'
#' @details For the minimum duration period, \code{psy_ds} allows the user to choose from two rules:
#'
#' \deqn{\text{rule}_1 = \delta \log(n) \quad \text{and} \quad \text{rule}_2 = \delta \log(n)/n}{rule_1 = d*log(n) & rule 2 = d*log(n)/n}
#'
#' \code{delta } depends on the frequency of the data and the minimal duration condition.
#'
#' The two rules describe one threshold. Rule 1 counts observations and rule 2
#' gives the share of the sample that PSY (2015) write as
#' \eqn{\hat{r}_e + \delta \log(T)/T}{r_e + d*log(T)/T}. Rule 2 is not rounded,
#' because a rounded share is 0 for every sample size.
#'
#' @section Settings of the authors:
#' \code{psy_minw} is the rule that Phillips, Shi & Yu (2015) recommend in Section
#' 2.3. Their application uses it (90 of 1680 months) and checks the results with
#' windows of 36, 48 and 60 months. \code{psy_ds} is their minimum duration
#' \eqn{\delta \log(T)}{delta * log(T)}, rounded to a whole number. They let
#' \code{delta} depend on the frequency of the data. For a minimum of one year in a
#' sample of 30 years they give 0.7 for yearly and 5 for monthly data (footnote 10).
#'
#' @references Phillips, P. C. B., Shi, S., & Yu, J. (2015). Testing for
#' Multiple Bubbles: Historical Episodes of Exuberance and Collapse in the
#' S&P 500. International Economic Review, 56(4), 1043-1078.
#' \doi{10.1111/iere.12132}
#'
#' @export
psy_ds <- function(n, rule = 1, delta = 1) {
  if (!is_n(n)) {
    n <- NROW(n)
  }
  stopifnot(rule %in% c(1, 2))
  stopifnot(delta > 0)

  if (rule == 1) {
    round(delta * log(n))
  } else if (rule == 2) {
    delta * log(n) / n
  }
}

#' Helper function to find `tb` from Phillips and Shi (2020)
#'
#' This function finds the number of observations in the window over which size is
#' to be controlled.
#'
#' @inheritParams radf_mc_cv
#' @param freq The type of date-interval.
#' @param size The size to be controlled.
#'
#' @references Phillips, P. C., & Shi, S. (2020). Real time monitoring of
#' asset markets: Bubbles and crises. In Handbook of Statistics (Vol. 42, pp. 61-80). Elsevier.
#'
#' @references Shi, S., Hurn, S., Phillips, P.C.B., 2018. Causal change detection in possibly
#' integrated systems: Revisiting the money-income relationship.
#'
#' @examples
#' # Training window that controls size over a 2-year span of monthly data
#' tb <- ps_tb(100, freq = "monthly", size = 2)
#' tb
#'
#' \donttest{
#' # Use it directly as the training window of monitor()
#' monitor(sim_data, r_star = tb, boundary = "kurozumi")
#' }
#'
#' @return A single integer, the length of the training window in observations,
#' suitable for the \code{r_star} argument of \code{\link{monitor}}.
#' @export
ps_tb <- function(n, freq = c("monthly", "quarterly", "annual", "weekly"), size = 2) {
  if (!is_n(n)) {
    n <- NROW(n)
  }
  minw <- psy_minw(n)
  freq <- match.arg(freq)
  assert_positive_int(size)
  multi <- switch(freq, weekly = 52, monthly = 12, quarterly = 4, annual = 1)
  tb <- size * multi
  minw + tb - 1 # is it +1 or minus 1
}
