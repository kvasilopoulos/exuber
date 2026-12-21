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
                  int nthreads) {
  check_reps(nboot);
  const int nr = static_cast<int>(y.n_rows);
  const int nc = static_cast<int>(y.n_cols);
  check_length(nr, min_win, lag);
  const int nres = nr - 2 - lag;
  const int q = lag + 1;  // order of the sieve autoregression
  if (nc < 1) throw std::invalid_argument("y must have at least one column");
  if (static_cast<int>(res.n_rows) != nres || static_cast<int>(res.n_cols) != nc) {
    throw std::invalid_argument("res must be (nrow(y) - 2 - lag) x ncol(y)");
  }
  if (static_cast<int>(coef.n_rows) != nc || static_cast<int>(coef.n_cols) != q + 1) {
    throw std::invalid_argument("coef must be ncol(y) x (lag + 2)");
  }
  if (static_cast<int>(init.n_rows) != nc || static_cast<int>(init.n_cols) != q) {
    throw std::invalid_argument("init must be ncol(y) x (lag + 1)");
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
      for (int s = 0; s < nres; ++s) mean += res(idx[s], j);
      mean /= nres;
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

}  // namespace exubercore
