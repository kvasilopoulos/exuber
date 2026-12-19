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
// panel. For series j the caller fits dy_t = c + sum_{k=1}^{lag+1} b_k dy_{t-k}
// and passes coef.row(j) = (c, b_1, ..., b_{lag+1}), the residuals in
// res.col(j) (nr - 2 - lag of them) and the first lag + 1 differences in
// init.row(j), most recent first (the `init` of R's stats::filter). One
// replication draws a single set of residual indices for all series, which
// keeps their cross-sectional dependence, centres each series' resampled
// residuals, rebuilds the differences with the fitted recursion (intercept
// included) and the levels from y(0, j). Returns the panel BSADF, the mean
// over series of their BSADF sequences: nr - min_win - lag rows and nboot
// columns.
arma::mat radf_sb(const arma::mat& y, const arma::mat& res, const arma::mat& coef,
                  const arma::mat& init, int min_win, int lag, int nboot,
                  std::uint64_t seed, int nthreads = 1);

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

} // namespace exubercore
