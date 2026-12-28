# Sarkar, A. & Wells, M.T. (2026, "Is There an AI Bubble? Robust
# Date-Stamping for Periods of Exuberance", Frontiers of Mathematical
# Finance 10, 1-42; "SW"). See docs/volatility-robustness.md, "SV-ADF", for
# the full evaluation this implements.
#
# The asymptotic theory SW rely on is in a companion paper (arXiv:2512.06823)
# that has not been peer reviewed, so the option stays experimental.
#
# The statistic is the coefficient statistic tau * (rho_hat - 1) of the
# expanding-window regression with an intercept and no lags (their eq. 3-4).
# They prefer it to the t-statistic (Remark 4.4) and set the thresholds for it
# (Section 5.1 and Appendix A.8):
#
#   origination: log(tau)/10
#   collapse:    log(tau)/2
#
# where `tau` is the number of observations in the window's regression.
# Origination and collapse have different thresholds, unlike in PWY and PSY.
# The dating rule itself is datestamp_svadf() in R/radf-methods.R.

svadf_caveat <- "Experimental. The theory behind Sarkar & Wells (2026) is in a companion paper that has not been peer reviewed. See ?datestamp, Caveats section."

svadf_threshold <- function(t, type = c("origination", "collapse")) {
  type <- match.arg(type)
  if (type == "origination") log(t) / 10 else log(t) / 2
}

# tau * (rho_hat - 1) for every window [1, tau + 1] of a series without NA.
# The first two entries are not defined.
svadf_stat <- function(y) {
  y <- y - y[1L] # the regression has an intercept, so this only helps precision
  x <- y[-length(y)]
  dy <- diff(y)
  tau <- seq_along(dy)
  sxx <- cumsum(x^2) - cumsum(x)^2 / tau
  sxy <- cumsum(x * dy) - cumsum(x) * cumsum(dy) / tau
  tau * sxy / sxx
}
