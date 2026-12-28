// Keep every floating-point operation separately rounded. GCC fuses a*b + c
// into one FMA instruction when the target has FMA, and which sums it fuses
// depends on the vectorised code path, which depends on buffer alignment: the
// last bit of radf() then changed with the thread that ran it. The pragma
// sits in the source, ahead of every include, so that every build (CMake, R,
// Python) gets it; -ffp-contract=off in a package's flags would fail R CMD
// check. Clang contracts only within one expression and needs nothing.
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC optimize("fp-contract=off")
#endif

#include "exubercore/sim.hpp"

#include "exubercore/radf.hpp"
#include "rng.hpp"

#include <algorithm>
#include <atomic>
#include <cmath>
#include <exception>
#include <limits>
#include <mutex>
#include <stdexcept>
#include <thread>
#include <utility>
#include <vector>

namespace exubercore {

namespace {

using detail::Rng;

// Runs f(i) for i in [0, n) on nthreads threads. The first exception thrown
// stops the remaining work and is rethrown on the calling thread.
template <class F>
void parallel_for(int n, int nthreads, F f) {
  if (nthreads <= 0) nthreads = static_cast<int>(std::max(1u, std::thread::hardware_concurrency()));
  nthreads = std::min(nthreads, n);
  if (nthreads <= 1) {
    for (int i = 0; i < n; ++i) f(i);
    return;
  }
  std::atomic<int> next{0};
  std::exception_ptr err;
  std::mutex err_mutex;
  auto work = [&]() {
    try {
      for (int i = next++; i < n; i = next++) f(i);
    } catch (...) {
      std::lock_guard<std::mutex> lock(err_mutex);
      if (!err) err = std::current_exception();
      next = n;
    }
  };
  std::vector<std::thread> pool;
  for (int t = 1; t < nthreads; ++t) pool.emplace_back(work);
  work();
  for (auto& t : pool) t.join();
  if (err) std::rethrow_exception(err);
}

// exuber's unroot(): the regression matrix radf() expects for series y.
arma::mat unroot(const arma::vec& y, int lag) {
  const int n = static_cast<int>(y.n_elem);
  if (lag == 0) {
    arma::mat m(n - 1, 2);
    for (int t = 1; t < n; ++t) {
      m(t - 1, 0) = y(t);
      m(t - 1, 1) = y(t - 1);
    }
    return m;
  }
  const int rows = n - 1 - lag;
  arma::mat m(rows, 3 + lag);
  for (int r = 0; r < rows; ++r) {
    const int t = r + lag + 1;
    m(r, 0) = y(t);
    m(r, 1) = 1.0;
    m(r, 2) = y(t - 1);
    for (int k = 1; k <= lag; ++k) m(r, 2 + k) = y(t - k) - y(t - k - 1);
  }
  return m;
}

void check_reps(int nrep) {
  if (nrep < 1) throw std::invalid_argument("the number of replications must be positive");
}

void check_length(int n, int min_win, int lag) {
  if (lag < 0) throw std::invalid_argument("lag must be non-negative");
  if (n - min_win - lag < 1) {
    throw std::invalid_argument("the series is too short for min_win and lag");
  }
}

// The HLST wild-bootstrap path of radf_wb() with N(0, 1) multipliers.
arma::vec wb_normal_path(const arma::vec& dy, Rng& rng) {
  const arma::uword n = dy.n_elem + 1;
  arma::vec ystar(n);
  ystar(0) = 0.0;
  for (arma::uword t = 1; t < n; ++t) ystar(t) = ystar(t - 1) + rng.normal() * dy(t - 1);
  return ystar;
}

// The first principal component of the columns of x (n x N): the scores
// x_c v of the centred panel x_c on the leading eigenvector v of x_c' x_c,
// as in stats::prcomp(). v comes from power iteration started at the unit
// vector of equal weights. Everything is written as plain loops: Armadillo
// hands products and inverses above a small size to BLAS and LAPACK, which
// are not safe to call from worker threads with every BLAS (see radf.cpp).
// The start vector is fixed, so the sign of v is a function of x_c' x_c
// alone. Under a null that is symmetric in sign, the distribution of the
// statistic therefore does not depend on which sign the rule picks.
// ponytail: plain power iteration converges at the rate lambda2 / lambda1;
// capped at 10000 steps, past which a near-tie of the top two eigenvalues
// leaves the direction (and so the statistic) undetermined anyway.
arma::vec first_pc(arma::mat x) {
  const arma::uword n = x.n_rows, k = x.n_cols;
  for (arma::uword j = 0; j < k; ++j) {
    double m = 0.0;
    for (arma::uword t = 0; t < n; ++t) m += x(t, j);
    m /= static_cast<double>(n);
    for (arma::uword t = 0; t < n; ++t) x(t, j) -= m;
  }
  std::vector<double> c(k * k);  // x_c' x_c, row-major
  for (arma::uword a = 0; a < k; ++a) {
    for (arma::uword b = a; b < k; ++b) {
      double s = 0.0;
      for (arma::uword t = 0; t < n; ++t) s += x(t, a) * x(t, b);
      c[a * k + b] = c[b * k + a] = s;
    }
  }
  std::vector<double> v(k, 1.0 / std::sqrt(static_cast<double>(k))), u(k);
  for (int it = 0; it < 10000; ++it) {
    double norm = 0.0;
    for (arma::uword a = 0; a < k; ++a) {
      double s = 0.0;
      for (arma::uword b = 0; b < k; ++b) s += c[a * k + b] * v[b];
      u[a] = s;
      norm += s * s;
    }
    norm = std::sqrt(norm);
    if (!(norm > 0.0)) break;
    double change = 0.0;
    for (arma::uword a = 0; a < k; ++a) {
      u[a] /= norm;
      change = std::max(change, std::abs(u[a] - v[a]));
    }
    v.swap(u);
    if (change < 1e-14) break;
  }
  arma::vec f(n);
  for (arma::uword t = 0; t < n; ++t) {
    double s = 0.0;
    for (arma::uword j = 0; j < k; ++j) s += x(t, j) * v[j];
    f(t) = s;
  }
  return f;
}

// The point closest to the least-squares line of yv on (1, x), or -1 when
// every x is equal.
int ols_nearest(const double* x, const double* yv, int k) {
  double mx = 0.0, my = 0.0;
  for (int l = 0; l < k; ++l) {
    mx += x[l];
    my += yv[l];
  }
  mx /= k;
  my /= k;
  double sxx = 0.0, sxy = 0.0;
  for (int l = 0; l < k; ++l) {
    sxx += (x[l] - mx) * (x[l] - mx);
    sxy += (x[l] - mx) * (yv[l] - my);
  }
  if (!(sxx > 0.0)) return -1;
  const double b_ols = sxy / sxx;
  int p = 0;
  double best = std::numeric_limits<double>::infinity();
  for (int l = 0; l < k; ++l) {
    const double r = std::abs(yv[l] - my - b_ols * (x[l] - mx));
    if (r < best) {
      best = r;
      p = l;
    }
  }
  return p;
}

// The best line through point p over k points. With d_l = x_l - x_p, the
// loss sum_l rho_tau(y_l - y_p - b d_l) has derivative in b that starts at
// -sum_{d>0} tau d - sum_{d<0} (1 - tau) |d| and rises by |d_l| as b passes
// the slope s_l = (y_l - y_p) / d_l, so the best slope is a weighted
// quantile of the s_l. Returns the point the new line also passes through,
// or -1 if every x equals x[p].
int rotate_about(const double* x, const double* yv, int k, double tau, int p,
                 std::vector<std::pair<double, double>>& work, double& slope) {
  work.clear();
  double g = 0.0;
  for (int l = 0; l < k; ++l) {
    const double d = x[l] - x[p];
    if (d == 0.0) continue;
    work.emplace_back((yv[l] - yv[p]) / d, static_cast<double>(l));
    g -= d > 0.0 ? tau * d : (1.0 - tau) * (-d);
  }
  if (work.empty()) return -1;
  std::sort(work.begin(), work.end());
  for (const auto& w : work) {
    const int l = static_cast<int>(w.second);
    g += std::abs(x[l] - x[p]);
    if (g >= 0.0) {
      slope = w.first;
      return l;
    }
  }
  // rounding left g a hair below zero: take the last slope
  slope = work.back().first;
  return static_cast<int>(work.back().second);
}

// Whether turning the line y = b + slope * x about point r, either way, lowers
// the check loss. Points within `tol` of the line count as on it.
bool rotation_improves(const double* x, const double* yv, int k, double tau, int r,
                       double b, double slope, double tol) {
  double up = 0.0, down = 0.0, scale = 0.0;
  for (int l = 0; l < k; ++l) {
    const double d = x[l] - x[r];
    const double res = yv[l] - b - slope * x[l];
    scale += std::abs(d);
    if (res > tol) {
      up -= tau * d;
      down += tau * d;
    } else if (res < -tol) {
      up += (1.0 - tau) * d;
      down -= (1.0 - tau) * d;
    } else {
      up += d > 0.0 ? (1.0 - tau) * d : tau * (-d);
      down += d > 0.0 ? tau * d : (1.0 - tau) * (-d);
    }
  }
  const double eps = 1e-12 * scale;
  return up < -eps || down < -eps;
}

// The slope of the linear quantile regression of yv on (1, x) at tau over k
// points, found exactly. A solution passes through two data points, so the
// search rotates the line about one of its points, then about the new one,
// until the line stops moving (Wesolowsky 1981, for least absolute
// deviations). That stop proves optimality only when no third point lies on
// the line. Tied differences put several points on one line (a bootstrap
// resample always has ties), so the search then also tries a rotation about
// every point on the line and restarts from any that lowers the loss. The
// loss is convex and piecewise linear in (intercept, slope), and its
// directional derivative changes slope only at those rotations, so a line
// that none of them improves is optimal. `pivot` is the point to start from;
// outside [0, k) the search starts from the point closest to the
// least-squares line. On return it holds a point of the solution, a good
// start for the next, overlapping window. NaN when every x is equal.
double qr_slope(const double* x, const double* yv, int k, double tau,
                std::vector<std::pair<double, double>>& work, int& pivot) {
  int p = pivot;
  if (p < 0 || p >= k) p = ols_nearest(x, yv, k);
  if (p < 0) return std::numeric_limits<double>::quiet_NaN();
  double ymax = 0.0, xmax = 0.0;
  for (int l = 0; l < k; ++l) {
    ymax = std::max(ymax, std::abs(yv[l]));
    xmax = std::max(xmax, std::abs(x[l]));
  }
  double slope = std::numeric_limits<double>::quiet_NaN();
  // ponytail: iteration caps instead of a proof that the restarts end; each
  // restart strictly lowers the loss, so they are never reached in practice.
  for (int restart = 0; restart < k + 10; ++restart) {
    int prev = -1;
    for (int iter = 0; iter < 2 * k + 10; ++iter) {
      const int q = rotate_about(x, yv, k, tau, p, work, slope);
      if (q < 0) return std::numeric_limits<double>::quiet_NaN();
      if (q == prev) break;
      prev = p;
      p = q;
    }
    const double b = yv[p] - slope * x[p];
    const double tol = 1e-9 * (1.0 + ymax + std::abs(slope) * xmax);
    int next = -1;
    for (int l = 0; l < k && next < 0; ++l) {
      if (std::abs(yv[l] - b - slope * x[l]) <= tol &&
          rotation_improves(x, yv, k, tau, l, b, slope, tol)) {
        next = l;
      }
    }
    if (next < 0) break;
    p = next;
  }
  pivot = p;
  return slope;
}

// R's quantile(type = 7) of sorted s.
double quantile7(const std::vector<double>& s, double prob) {
  const int n = static_cast<int>(s.size());
  const double index = 1.0 + (n - 1) * prob;
  const int lo = static_cast<int>(std::floor(index));
  const int hi = static_cast<int>(std::ceil(index));
  const double qs = s[lo - 1];
  const double h = index - lo;
  if (!(index > lo && s[hi - 1] != qs)) return qs;
  return (1.0 - h) * qs + h * s[hi - 1];
}

// The quantile t-ratio of Wu, Shi & Wu (2025, eq. 18) on the levels
// y[0..m-1]: the regression of y_t on (1, y_{t-1}) at quantile tau, with the
// density of the first differences at their tau-quantile estimated by a
// Gaussian kernel with R's bw.nrd0() bandwidth.
// `pivot` passes a starting point to qr_slope() and back.
double quantile_window_stat(const double* y, int m, double tau, std::vector<double>& u,
                            std::vector<std::pair<double, double>>& work, int& pivot) {
  const int k = m - 1;
  const double alpha = qr_slope(y, y + 1, k, tau, work, pivot);
  u.resize(k);
  double mu = 0.0, mx = 0.0;
  for (int t = 0; t < k; ++t) {
    u[t] = y[t + 1] - y[t];
    mu += u[t];
    mx += y[t];
  }
  mu /= k;
  mx /= k;
  double ss = 0.0, ypy = 0.0;
  for (int t = 0; t < k; ++t) {
    ss += (u[t] - mu) * (u[t] - mu);
    ypy += (y[t] - mx) * (y[t] - mx);
  }
  const double sd = std::sqrt(ss / (k - 1));
  std::vector<double>& s = u;
  std::sort(s.begin(), s.end());
  const double b_tau = quantile7(s, tau);
  double lo = std::min(sd, (quantile7(s, 0.75) - quantile7(s, 0.25)) / 1.34);
  if (lo == 0.0) lo = sd;
  if (lo == 0.0) lo = std::abs(y[1] - y[0]);
  if (lo == 0.0) lo = 1.0;
  const double h = 0.9 * lo * std::pow(static_cast<double>(k), -0.2);
  constexpr double inv_sqrt_2pi = 0.398942280401432677939946059934;
  double f = 0.0;
  for (int t = 0; t < k; ++t) {
    const double z = (b_tau - s[t]) / h;
    f += inv_sqrt_2pi * std::exp(-0.5 * z * z);
  }
  f = f / k / h;
  return f / std::sqrt(tau * (1.0 - tau)) * std::sqrt(ypy) * (alpha - 1.0);
}

// QPWY (qpsy = false) or QPSY path on y[0..n-1]; entry hi - min_win is the
// statistic of the windows that end at pair hi (see quantile_stat_path()).
arma::vec quantile_path(const double* y, int n, double tau, int min_win, bool qpsy, int nthreads) {
  const int np = n - 1;
  arma::vec out(np - min_win + 1);
  parallel_for(np - min_win + 1, nthreads, [&](int j) {
    const int hi = min_win + j;
    std::vector<double> u;
    std::vector<std::pair<double, double>> work;
    double best = -std::numeric_limits<double>::infinity();
    const int lo_max = qpsy ? hi - min_win : 0;
    int start = -1;  // a solution point of the last window, as an index into y
    for (int lo = 0; lo <= lo_max; ++lo) {
      int pivot = start - lo;  // negative when it left the window
      const double t = quantile_window_stat(y + lo, hi - lo + 1, tau, u, work, pivot);
      start = lo + pivot;
      if (std::isnan(t)) {
        best = t;
        break;
      }
      if (t > best) best = t;
    }
    out(j) = best;
  });
  return out;
}

void check_quantile_args(int n, int min_win, double tau) {
  if (min_win < 2 || min_win > n - 1) {
    throw std::invalid_argument("min_win must be at least 2 and at most n - 1");
  }
  if (!(tau > 0.0 && tau < 1.0)) throw std::invalid_argument("tau must lie in (0, 1)");
}

}  // namespace

arma::mat radf_mc(int n, int min_win, int nrep, int lag, std::uint64_t seed, int nthreads) {
  check_reps(nrep);
  check_length(n, min_win, lag);
  arma::mat out(2 * (n - min_win - lag) + 3, nrep);
  parallel_for(nrep, nthreads, [&](int i) {
    Rng rng(seed, i);
    arma::vec y(n);
    double level = 0.0;
    for (int t = 0; t < n; ++t) y(t) = level += rng.normal();
    out.col(i) = radf(unroot(y, lag), min_win, lag);
  });
  return out;
}

arma::mat radf_wb(const arma::vec& y, int min_win, int nboot, int dist, std::uint64_t seed,
                  int nthreads) {
  check_reps(nboot);
  if (dist < 0 || dist > 2) throw std::invalid_argument("dist must be 0, 1 or 2");
  const int n = static_cast<int>(y.n_elem);
  check_length(n, min_win, 0);
  const arma::vec dy = arma::diff(y);
  arma::mat out(2 * (n - min_win) + 3, nboot);
  parallel_for(nboot, nthreads, [&](int i) {
    Rng rng(seed, i);
    arma::vec ystar(n);
    ystar(0) = 0.0;
    for (int t = 1; t < n; ++t) {
      double w;
      if (dist == 1) {
        w = rng.unif() < 0.5 ? -1.0 : 1.0;
      } else if (dist == 2) {
        const double u = rng.normal();
        const double v = rng.normal();
        w = u / std::sqrt(2.0) + (v * v - 1.0) / 2.0;
      } else {
        w = rng.normal();
      }
      ystar(t) = ystar(t - 1) + w * dy(t - 1);
    }
    out.col(i) = radf(unroot(ystar, 0), min_win, 0);
  });
  return out;
}

arma::mat radf_wb_ps(const arma::vec& y, const arma::vec& phi, const arma::vec& eps, int tb,
                     int min_win, int lag, int nboot, std::uint64_t seed, int nthreads) {
  check_reps(nboot);
  const int n = tb > 0 ? tb : static_cast<int>(y.n_elem);
  check_length(n, min_win, lag);
  const int p = static_cast<int>(phi.n_elem);
  const int nr = n - 1;  // number of bootstrap differences
  if (eps.n_elem == 0) throw std::invalid_argument("eps must not be empty");
  if (p >= nr || p > static_cast<int>(y.n_elem) - 1) {
    throw std::invalid_argument("the null model has more lags than the series has differences");
  }
  const arma::vec dy = arma::diff(y);
  arma::mat out(2 * (n - min_win - lag) + 3, nboot);
  parallel_for(nboot, nthreads, [&](int i) {
    Rng rng(seed, i);
    std::vector<double> dyb(nr);
    for (int t = 0; t < p; ++t) dyb[t] = dy(t);
    for (int t = p; t < nr; ++t) {
      double ar = 0.0;
      for (int k = 1; k <= p; ++k) ar += phi(k - 1) * dyb[t - k];
      const double e = eps(rng.index(eps.n_elem));
      dyb[t] = ar + rng.normal() * e;
    }
    arma::vec ystar(n);
    ystar(0) = y(0);
    for (int t = 1; t < n; ++t) ystar(t) = ystar(t - 1) + dyb[t - 1];
    out.col(i) = radf(unroot(ystar, lag), min_win, lag);
  });
  return out;
}

arma::mat radf_sb(const arma::mat& y, const arma::mat& res, const arma::mat& coef,
                  const arma::mat& init, int min_win, int lag, int nboot, std::uint64_t seed,
                  int nthreads, bool center) {
  check_reps(nboot);
  const int nr = static_cast<int>(y.n_rows);
  const int nc = static_cast<int>(y.n_cols);
  check_length(nr, min_win, lag);
  const int q = static_cast<int>(coef.n_cols) - 1;  // order of the sieve autoregression
  const int nres = nr - 1 - q;
  if (q < 0 || nres < 1) throw std::invalid_argument("coef must have 1 to nrow(y) - 1 columns");
  if (nc < 1) throw std::invalid_argument("y must have at least one column");
  if (static_cast<int>(res.n_rows) != nres || static_cast<int>(res.n_cols) != nc) {
    throw std::invalid_argument("res must be (nrow(y) - ncol(coef)) x ncol(y)");
  }
  if (static_cast<int>(coef.n_rows) != nc) {
    throw std::invalid_argument("coef must have ncol(y) rows");
  }
  if (static_cast<int>(init.n_rows) != nc || static_cast<int>(init.n_cols) != q) {
    throw std::invalid_argument("init must be ncol(y) x (ncol(coef) - 1)");
  }
  const int total = nr - min_win - lag;
  arma::mat out(total, nboot);
  parallel_for(nboot, nthreads, [&](int i) {
    Rng rng(seed, i);
    std::vector<arma::uword> idx(nres);
    for (auto& k : idx) k = rng.index(nres);
    arma::vec panel(total, arma::fill::zeros);
    std::vector<double> dyb(q + nres);
    arma::vec yb(nr);
    for (int j = 0; j < nc; ++j) {
      double mean = 0.0;
      if (center) {
        for (int s = 0; s < nres; ++s) mean += res(idx[s], j);
        mean /= nres;
      }
      for (int k = 0; k < q; ++k) dyb[k] = init(j, q - 1 - k);  // oldest first
      for (int s = 0; s < nres; ++s) {
        const int t = q + s;
        double v = coef(j, 0) + res(idx[s], j) - mean;
        for (int k = 1; k <= q; ++k) v += coef(j, k) * dyb[t - k];
        dyb[t] = v;
      }
      yb(0) = y(0, j);
      for (int t = 1; t < nr; ++t) yb(t) = yb(t - 1) + dyb[t - 1];
      const arma::vec stat = radf(unroot(yb, lag), min_win, lag);
      panel += stat.rows(total + 3, 2 * total + 2);
    }
    out.col(i) = panel / nc;
  });
  return out;
}

arma::mat radf_gls_mc(int n, int min_win, int nrep, int transform, std::uint64_t seed,
                      int nthreads) {
  check_reps(nrep);
  if (transform < 0 || transform > 2) throw std::invalid_argument("transform must be 0, 1 or 2");
  if (min_win < 2 || min_win >= n - 1) {
    throw std::invalid_argument("min_win must be at least 2 and smaller than n - 1");
  }
  arma::mat out(2 * (n - min_win) + 3, nrep);
  parallel_for(nrep, nthreads, [&](int i) {
    Rng rng(seed, static_cast<std::uint64_t>(i));
    arma::vec y(n);
    double level = 0.0;
    for (int t = 0; t < n; ++t) y(t) = level += rng.normal();
    if (transform > 0) {
      arma::vec c(n);
      c(0) = 0.0;
      double signs = 0.0;
      for (int t = 1; t < n; ++t) {
        const double d = y(t) - y(t - 1);
        const double s = (d > 0) - (d < 0);
        signs += s;
        c(t) = c(t - 1) + (transform == 1 ? s : s - signs / t);
      }
      y = c;
    }
    out.col(i) = radf_gls(y, min_win);
  });
  return out;
}

arma::mat radf_wb_wls(const arma::vec& y, const arma::vec& sigma2, int min_win, int nboot,
                      bool with_sadf, std::uint64_t seed, int nthreads) {
  check_reps(nboot);
  const int n = static_cast<int>(y.n_elem);
  if (min_win < 2 || min_win >= n - 1) {
    throw std::invalid_argument("min_win must be at least 2 and smaller than length(y) - 1");
  }
  if (static_cast<int>(sigma2.n_elem) != n - 1) {
    throw std::invalid_argument("sigma2 must have length(y) - 1 elements");
  }
  const arma::vec dy = arma::diff(y);
  const int total = n - min_win;
  const int rows = 2 * total + 3;
  arma::mat out(rows + (with_sadf ? 1 : 0), nboot);
  parallel_for(nboot, nthreads, [&](int i) {
    Rng rng(seed, static_cast<std::uint64_t>(i));
    const arma::vec ystar = wb_normal_path(dy, rng);
    out.col(i).head(rows) = radf_wls(ystar, sigma2, min_win);
    if (with_sadf) out(rows, i) = radf(unroot(ystar, 0), min_win, 0)(total + 1);
  });
  return out;
}

arma::mat radf_common_mc(int n, int N, int min_win, int nrep, std::uint64_t seed,
                         int nthreads) {
  check_reps(nrep);
  check_length(n, min_win, 0);
  if (N < 2) throw std::invalid_argument("N must be at least 2");
  arma::mat out(2 * (n - min_win) + 3, nrep);
  parallel_for(nrep, nthreads, [&](int i) {
    Rng rng(seed, static_cast<std::uint64_t>(i));
    arma::mat panel(n, N);
    for (int j = 0; j < N; ++j) {
      double level = 0.0;
      for (int t = 0; t < n; ++t) panel(t, j) = level += rng.normal();
    }
    out.col(i) = radf(unroot(first_pc(panel), 0), min_win, 0);
  });
  return out;
}

arma::mat quantile_boundary_mc(int n, int min_win, int nrep, const arma::vec& delta, bool qpsy,
                               std::uint64_t seed, int nthreads) {
  check_reps(nrep);
  const int np = n - 1;  // regression pairs (y_{t-1}, dy_t)
  if (min_win < 2 || min_win > np) {
    throw std::invalid_argument("min_win must be at least 2 and at most n - 1");
  }
  if (delta.n_elem == 0) throw std::invalid_argument("delta must not be empty");
  for (double d : delta) {
    if (!(d >= -1.0 && d <= 1.0)) throw std::invalid_argument("delta must lie in [-1, 1]");
  }
  const arma::uword nd = delta.n_elem;
  arma::vec root(nd);
  for (arma::uword j = 0; j < nd; ++j) root(j) = std::sqrt(1.0 - delta(j) * delta(j));
  const double ninf = -std::numeric_limits<double>::infinity();
  arma::mat out(nd, nrep);
  parallel_for(nrep, nthreads, [&](int i) {
    Rng rng(seed, static_cast<std::uint64_t>(i));
    std::vector<double> e(np), v(np);
    for (auto& z : e) z = rng.normal();
    for (auto& z : v) z = rng.normal();
    // Prefix sums over pairs; x_k = sum_{s < k} e_s is y_{t-1}.
    std::vector<double> cx(np + 1, 0.0), cxx(np + 1, 0.0), cxe(np + 1, 0.0), ce(np + 1, 0.0),
        cxv(np + 1, 0.0), cv(np + 1, 0.0);
    double x = 0.0;
    for (int k = 0; k < np; ++k) {
      cx[k + 1] = cx[k] + x;
      cxx[k + 1] = cxx[k] + x * x;
      cxe[k + 1] = cxe[k] + x * e[k];
      ce[k + 1] = ce[k] + e[k];
      cxv[k + 1] = cxv[k] + x * v[k];
      cv[k + 1] = cv[k] + v[k];
      x += e[k];
    }
    std::vector<double> best(nd, ninf);
    for (int hi = min_win; hi <= np; ++hi) {
      const int lo_max = qpsy ? hi - min_win : 0;
      for (int lo = 0; lo <= lo_max; ++lo) {
        const double len = hi - lo;
        const double sx = cx[hi] - cx[lo];
        const double sxx = (cxx[hi] - cxx[lo]) - sx * sx / len;
        const double root_sxx = std::sqrt(sxx);
        const double q = ((cxe[hi] - cxe[lo]) - sx * (ce[hi] - ce[lo]) / len) / root_sxx;
        const double z = ((cxv[hi] - cxv[lo]) - sx * (cv[hi] - cv[lo]) / len) / root_sxx;
        for (arma::uword j = 0; j < nd; ++j) {
          const double u = delta(j) * q + root(j) * z;
          if (u > best[j]) best[j] = u;
        }
      }
    }
    for (arma::uword j = 0; j < nd; ++j) out(j, i) = best[j];
  });
  return out;
}

arma::vec quantile_stat_path(const arma::vec& y, double tau, int min_win, bool qpsy,
                             int nthreads) {
  const int n = static_cast<int>(y.n_elem);
  check_quantile_args(n, min_win, tau);
  return quantile_path(y.memptr(), n, tau, min_win, qpsy, nthreads);
}

arma::vec quantile_boundary_boot(const arma::vec& y, double tau, int min_win, int nboot,
                                 bool qpsy, std::uint64_t seed, int nthreads) {
  check_reps(nboot);
  const int n = static_cast<int>(y.n_elem);
  check_quantile_args(n, min_win, tau);
  arma::vec u = arma::diff(y);
  u -= arma::mean(u);
  const int nu = static_cast<int>(u.n_elem);
  arma::vec out(nboot);
  parallel_for(nboot, nthreads, [&](int i) {
    Rng rng(seed, static_cast<std::uint64_t>(i));
    std::vector<double> ystar(n);
    ystar[0] = 0.0;
    for (int t = 1; t < n; ++t) {
      int idx = static_cast<int>(rng.unif() * nu);
      if (idx >= nu) idx = nu - 1;
      ystar[t] = ystar[t - 1] + u(idx);
    }
    const arma::vec path = quantile_path(ystar.data(), n, tau, min_win, qpsy, 1);
    double best = -std::numeric_limits<double>::infinity();
    for (double v : path) {
      if (std::isnan(v)) {
        best = v;
        break;
      }
      if (v > best) best = v;
    }
    out(i) = best;
  });
  return out;
}

}  // namespace exubercore
