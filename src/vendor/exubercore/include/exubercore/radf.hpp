#pragma once

#include <armadillo>

namespace exubercore {

// Recursive least-squares ADF, SADF, GSADF and BSADF test statistics
// (Phillips, Shi & Yu 2015). The matrix inversion lemma updates the inverse
// of the regressor cross-product from one window to the next, so it is never
// inverted from scratch.
//
// yxmat: column 0 is the dependent variable (levels). The remaining columns
// are the regressors (constant, lag, lagged differences) as produced by
// exuber's `unroot()`. min_win: minimum regression window size. lag: ADF
// lag length. A lag of 0 selects the closed-form single-regressor path.
//
// Returns a vector of length 2*total + 3, where total = nrow(yxmat) -
// min_win + 1:
//   [0, total)            badf
//   [total]                adf
//   [total + 1]            sadf
//   [total + 2]            gsadf
//   [total + 3, 2*total+3) bsadf
//
// Throws std::invalid_argument if min_win is not a valid window size for
// yxmat.
arma::vec radf(const arma::mat& yxmat, int min_win, int lag = 0);

// The statistics of radf() for every sample size n in [n_min, N] of one
// path, computed in a single pass. yxmat is unroot() of the full length-N
// path (R = N - 1 - lag rows). minw[k] is the minimum window for
// n = n_min + k, so K = minw.n_elem and N = n_min + K - 1. Every window that
// a smaller n uses is a prefix window of the full path, so one sweep over the
// (start, end) triangle serves all n. The sweep keeps running sufficient
// statistics (SSR = y'y - b'X'y) and does not re-form residuals, which makes
// it O(R^2) where a loop over radf() is O(R^3).
//
// Returns a vector of length R + K:
//   [0, R)     W(0, e): the ADF t-statistic on rows [0, e]. This is the
//              badf row of every n at once (NaN for e < min(minw) - 1). For
//              sample size n with window m, badf = W(0, m-1 .. R_n-1),
//              adf = W(0, R_n-1) and sadf = the maximum of that badf, where
//              R_n = n - 1 - lag.
//   [R, R+K)   gsadf for n = n_min + k.
// The bsadf sequences are not returned. The critical values in exuber use
// only cummax(badf), and the per-n sequences would add O(N^2) output.
//
// Throws std::invalid_argument if the sizes are inconsistent or if min(minw)
// is too small to fit the regression.
arma::vec radf_nested(const arma::mat& yxmat, const arma::ivec& minw, int n_min, int lag = 0);

// The recursive Dickey-Fuller statistics without an intercept, on a levels
// series y of length n, demeaned by its first observation (the GLS
// demeaning of Whitehouse 2019). This is the statistic of the
// time-transformed test of Kurozumi, Skrobotov & Tsarev (2024, eq. 9) and,
// applied to a cumulated sign series, of the sign-based tests of Harvey,
// Leybourne & Zu (2020). The window (a, b] regresses dy_t on y_{t-1} for
// t = a..b with no constant, and its sums come from differences of prefix
// sums, so the whole (a, b) triangle costs O(n^2).
//
// Windows hold at least min_win observations. A window whose t-statistic is
// not finite (a flat stretch makes sum y_{t-1}^2 zero) is skipped: its badf
// entry is NaN, and a bsadf entry with no valid window is -Inf.
//
// Returns a vector of length 2*total + 3 in the layout of radf(), where
// total = n - min_win: badf, adf, sadf, gsadf, bsadf. Here bsadf is the
// supremum over all window starts, so it needs no cummax step.
//
// Throws std::invalid_argument unless 2 <= min_win < n - 1.
arma::vec radf_gls(const arma::vec& y, int min_win);

// The weighted (WLS) version of radf_gls(): the feasible BZ statistic of
// Harvey, Leybourne & Zu (2019, eq. 6), whose supremum over windows is
// their supBZ. sigma2 holds one variance estimate per difference
// (n - 1 values, a kernel estimate of the spot volatility in exuber), and
// observation t gets the weight w_t = 1 / sigma2_t. The variance is taken
// as known, so the window (a, b] gives
//   t = sum w_t y_{t-1} dy_t / sqrt(sum w_t y_{t-1}^2),
// with y demeaned by its first observation as in radf_gls(). Windows,
// skipped windows and the returned layout are those of radf_gls().
//
// Throws std::invalid_argument unless 2 <= min_win < n - 1 and sigma2 has
// n - 1 elements.
arma::vec radf_wls(const arma::vec& y, const arma::vec& sigma2, int min_win);

} // namespace exubercore
