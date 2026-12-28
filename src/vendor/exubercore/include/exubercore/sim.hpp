#pragma once

#include <armadillo>
#include <cstdint>

namespace exubercore {

// Simulated distributions of the radf() statistics, for Monte Carlo and
// bootstrap critical values. Each function generates nrep (or nboot)
// series, computes radf() on each and returns the results one column per
// replication.
//
// Random numbers. Replication i draws from its own xoshiro256** generator,
// seeded from (seed, i). The result therefore depends on seed only, not on
// nthreads or on the order in which threads finish. Normal draws use
// Marsaglia's polar method and uniform draws use the top 53 bits of the
// generator, so the same seed gives the same numbers with every compiler
// and standard library (std::normal_distribution does not).
//
// Threads. nthreads replications run at once on std::thread workers;
// nthreads <= 0 uses every hardware thread. Each replication writes its own
// column, so the threads share no mutable state.
//
// Series are laid out as in exuber's unroot(): radf() receives the levels
// and their first lag (lag == 0), or the levels, a constant, the first lag
// and `lag` lagged differences (lag > 0).

// Monte Carlo under the null of a driftless random walk:
// y_t = sum_{s <= t} e_s with e_s ~ N(0, 1), t = 1..n.
// Returns a matrix with 2*(n - min_win - lag) + 3 rows (the layout of
// radf()) and nrep columns.
arma::mat radf_mc(int n, int min_win, int nrep, int lag, std::uint64_t seed,
                  int nthreads = 1);

// Wild bootstrap of Harvey, Leybourne, Sollis & Taylor (2016):
// y*_1 = 0 and y*_t = y*_{t-1} + w_t dy_t, with multipliers w_t that are
// N(0, 1) (dist = 0), Rademacher (dist = 1), or the right-skewed
// w = u / sqrt(2) + (v^2 - 1) / 2 of Hafner (2020) (dist = 2). The
// statistics use lag 0. Returns 2*(n - min_win) + 3 rows and nboot columns,
// where n = y.n_elem.
arma::mat radf_wb(const arma::vec& y, int min_win, int nboot, int dist,
                  std::uint64_t seed, int nthreads = 1);

// Wild bootstrap of Phillips & Shi (2020), Step 2 (eq. 19). With
// p = phi.n_elem, the bootstrap differences are dy*_t = dy_t for t <= p and
// dy*_t = sum_k phi_k dy*_{t-k} + w_t eps_l afterwards, with w_t ~ N(0, 1)
// and eps_l drawn with replacement from eps, the residuals of the null fit
// on the data. y*_1 = y_1. phi and eps come from that fit, which the caller
// makes once. The series has tb observations (tb <= 0 means y.n_elem) and
// the statistics use `lag` lags, so the result goes with radf(lag = lag).
// Returns 2*(tb - min_win - lag) + 3 rows and nboot columns.
arma::mat radf_wb_ps(const arma::vec& y, const arma::vec& phi, const arma::vec& eps,
                     int tb, int min_win, int lag, int nboot, std::uint64_t seed,
                     int nthreads = 1);

// Panel sieve bootstrap of Pavlidis et al. (2016). y holds the nr x nc
// panel. For series j the caller fits dy_t = c + sum_{k=1}^{q} b_k dy_{t-k}
// and passes coef.row(j) = (c, b_1, ..., b_q), the residuals in res.col(j)
// (nr - 1 - q of them) and the first q differences in init.row(j), most
// recent first (the `init` of R's stats::filter). The sieve order q >= 0 is
// read from coef and need not equal `lag`, the lag order of the test
// regression; the paper uses q = lag. One replication draws a single set of
// residual indices for all series, which keeps their cross-sectional
// dependence, rebuilds the differences with the fitted recursion (intercept
// included) and the levels from y(0, j). center = true subtracts the mean of
// each series' resampled residuals first, so every path has the fitted
// drift; the paper does not (center = false), which makes the test
// conservative. Returns the panel BSADF, the mean
// over series of their BSADF sequences: nr - min_win - lag rows and nboot
// columns.
arma::mat radf_sb(const arma::mat& y, const arma::mat& res, const arma::mat& coef,
                  const arma::mat& init, int min_win, int lag, int nboot,
                  std::uint64_t seed, int nthreads = 1, bool center = true);

// Monte Carlo of radf_gls() under the null of a driftless random walk
// y_t = sum_{s <= t} e_s, e_s ~ N(0, 1), t = 1..n. transform says what
// radf_gls() receives:
//   0  y itself (the time-transformed test, radf_tt_cv() in exuber);
//   1  the cumulated signs C_t = sum_{s=2}^t sign(dy_s), C_1 = 0
//      (radf_sign_cv());
//   2  the recursively demeaned signs of Harvey, Leybourne & Zu (2020),
//      sum_{s=2}^t (sign(dy_s) - C_s / (s - 1)) (radf_sign_dm_cv()).
// Returns 2*(n - min_win) + 3 rows (the layout of radf_gls()) and nrep
// columns.
arma::mat radf_gls_mc(int n, int min_win, int nrep, int transform, std::uint64_t seed,
                      int nthreads = 1);

// Wild bootstrap of the weighted statistic radf_wls(), the critical values
// of the SBZ test (Harvey, Leybourne & Zu 2019). The bootstrap paths are
// those of radf_wb() with N(0, 1) multipliers (dist = 0), and with the same
// seed they are the same paths. sigma2 stays fixed at the estimate from the
// data, as in the paper. Returns 2*(n - min_win) + 3 rows (the layout of
// radf_wls()) and nboot columns. With with_sadf, one more row holds the
// SADF of radf() (lag 0) on the same path, the supDF that the union test of
// the paper (Section 2.3) pairs with supBZ draw by draw.
arma::mat radf_wb_wls(const arma::vec& y, const arma::vec& sigma2, int min_win, int nboot,
                      bool with_sadf, std::uint64_t seed, int nthreads = 1);

// Monte Carlo of the common-bubble statistic of Chen, Phillips & Shi
// (2023) under its null: N independent driftless random walks of length n
// (filled column by column), their first principal component (the scores
// of the centred panel, as stats::prcomp() gives them) and radf() with lag
// 0 on it. The sign of a principal component is arbitrary. Here it follows
// a fixed rule that depends on the panel's cross-product matrix only, so
// under this sign-symmetric null the distribution is the same for either
// sign. Returns 2*(n - min_win) + 3 rows (the layout of radf()) and nrep
// columns.
arma::mat radf_common_mc(int n, int N, int min_win, int nrep, std::uint64_t seed,
                         int nthreads = 1);

// Null path suprema for the QPWY and QPSY monitoring boundaries of Wu, Shi
// & Wu (2025). The limit of the quantile t-ratio on a window is
// U = delta Q + sqrt(1 - delta^2) Z, where Q and Z are the Dickey-Fuller
// functionals of the random walk against its own increments e and against
// independent increments v. One replication draws e_1..e_{n-1} and then
// v_1..v_{n-1}, all N(0, 1), and builds Q and Z for every window (lo, hi]
// of the n - 1 regression pairs with hi - lo >= min_win from prefix sums:
// the windows (0, hi] for QPWY, and every start for QPSY (qpsy = true).
// Returns delta.n_elem rows and nrep columns: the supremum of U over the
// windows, one row per value of delta.
arma::mat quantile_boundary_mc(int n, int min_win, int nrep, const arma::vec& delta, bool qpsy,
                               std::uint64_t seed, int nthreads = 1);

// The QPWY and QPSY monitoring statistics of Wu, Shi & Wu (2025, Section
// 3.2) on the levels y. On a window of levels y_lo..y_hi (the regression
// pairs (y_{t-1}, y_t) for t = lo+1..hi), the statistic is the quantile
// t-ratio (f / sqrt(tau (1 - tau))) sqrt(sum (y_{t-1} - mean)^2) (alpha - 1),
// with alpha the slope of the exact linear quantile regression of y_t on
// (1, y_{t-1}) at tau, and f the Gaussian kernel density of the window's
// first differences at their tau-quantile (bandwidth of R's bw.nrd0()).
// Entry j of the result is the statistic for the windows ending at
// hi = min_win + j, with hi - lo >= min_win: the window from the start
// (lo = 0) for QPWY, the largest over every start for QPSY (qpsy = true).
// That gives n - min_win entries, which run on nthreads threads.
arma::vec quantile_stat_path(const arma::vec& y, double tau, int min_win, bool qpsy,
                             int nthreads = 1);

// Bootstrap boundary for QPWY or QPSY (Wu, Shi & Wu 2025, Algorithm 1):
// each replication builds a random walk from 0 whose increments are drawn
// with replacement from the demeaned first differences of y, computes the
// statistic path of quantile_stat_path() on it, and returns its largest
// value (NaN if any entry is NaN). Returns nboot values.
arma::vec quantile_boundary_boot(const arma::vec& y, double tau, int min_win, int nboot,
                                 bool qpsy, std::uint64_t seed, int nthreads = 1);

} // namespace exubercore
