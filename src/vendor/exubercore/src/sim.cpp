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

#include <algorithm>
#include <atomic>
#include <cmath>
#include <exception>
#include <mutex>
#include <stdexcept>
#include <thread>
#include <vector>

namespace exubercore {

namespace {

std::uint64_t mix64(std::uint64_t z) {  // the SplitMix64 finaliser
  z = (z ^ (z >> 30)) * 0xBF58476D1CE4E5B9ULL;
  z = (z ^ (z >> 27)) * 0x94D049BB133111EBULL;
  return z ^ (z >> 31);
}

// xoshiro256** (Blackman & Vigna 2018), seeded by SplitMix64 from
// (seed, stream) so that each replication has a stream of its own.
class Rng {
 public:
  Rng(std::uint64_t seed, std::uint64_t stream) {
    std::uint64_t x = mix64(seed) ^ mix64(stream + 0x9E3779B97F4A7C15ULL);
    for (auto& w : s_) {
      x += 0x9E3779B97F4A7C15ULL;
      w = mix64(x);
    }
  }

  std::uint64_t next() {
    const std::uint64_t out = rotl(s_[1] * 5, 7) * 9;
    const std::uint64_t t = s_[1] << 17;
    s_[2] ^= s_[0];
    s_[3] ^= s_[1];
    s_[1] ^= s_[2];
    s_[0] ^= s_[3];
    s_[2] ^= t;
    s_[3] = rotl(s_[3], 45);
    return out;
  }

  double unif() { return static_cast<double>(next() >> 11) * 0x1.0p-53; }  // [0, 1)

  // An index in [0, k). The bias of the floor is below k / 2^53.
  arma::uword index(arma::uword k) { return static_cast<arma::uword>(unif() * k); }

  double normal() {  // Marsaglia's polar method, keeping the second draw
    if (has_spare_) {
      has_spare_ = false;
      return spare_;
    }
    double u, v, s;
    do {
      u = 2.0 * unif() - 1.0;
      v = 2.0 * unif() - 1.0;
      s = u * u + v * v;
    } while (s >= 1.0 || s == 0.0);
    const double m = std::sqrt(-2.0 * std::log(s) / s);
    spare_ = v * m;
    has_spare_ = true;
    return u * m;
  }

 private:
  static std::uint64_t rotl(std::uint64_t x, int k) { return (x << k) | (x >> (64 - k)); }
  std::uint64_t s_[4];
  double spare_ = 0.0;
  bool has_spare_ = false;
};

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

}  // namespace exubercore
