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

#include "exubercore/radf.hpp"

#include <algorithm>
#include <cmath>
#include <limits>
#include <stdexcept>
#include <vector>

#if defined(__SSE2__) || defined(_M_X64)
#define EXUBERCORE_SSE2
#include <emmintrin.h>
#endif

// The loops over window ends only reach full speed when these helpers are
// inlined and the loops over regressors unrolled, which GCC does not do by
// itself at -O2, R's default.
#if defined(__GNUC__)
#define EXUBERCORE_INLINE inline __attribute__((always_inline))
#else
#define EXUBERCORE_INLINE inline
#endif
#if defined(__GNUC__) && !defined(__clang__)
#define EXUBERCORE_UNROLL _Pragma("GCC unroll 8")
#else
#define EXUBERCORE_UNROLL
#endif

namespace exubercore {

using namespace arma;

namespace {

// Inverse of the small symmetric positive-definite matrix a (n x n, both
// triangles filled) through its Cholesky factor, written into g. l and m are
// n x n workspace. Plain loops
// keep LAPACK out of radf(): the simulation loops call radf() from several
// threads at once, and not every LAPACK build is safe for that (vcpkg's
// OpenBLAS on Windows reported well-conditioned matrices as singular).
void inv_spd(const double* a, int n, double* g, double* l, double* m) {
  // l: lower Cholesky factor
  for (int i = 0; i < n; ++i) {
    for (int j = 0; j <= i; ++j) {
      double s = a[i * n + j];
      for (int k = 0; k < j; ++k) s -= l[i * n + k] * l[j * n + k];
      if (i == j) {
        if (!(s > 0)) throw std::runtime_error("radf(): X'X is singular or not positive definite");
        l[i * n + i] = std::sqrt(s);
      } else {
        l[i * n + j] = s / l[j * n + j];
      }
    }
  }
  // m: L^-1, by forward substitution
  for (int c = 0; c < n; ++c) {
    for (int i = c; i < n; ++i) {
      double s = i == c ? 1.0 : 0.0;
      for (int k = c; k < i; ++k) s -= l[i * n + k] * m[k * n + c];
      m[i * n + c] = s / l[i * n + i];
    }
  }
  for (int a2 = 0; a2 < n; ++a2) {  // (X'X)^-1 = L^-T L^-1
    for (int c = 0; c < n; ++c) {
      double s = 0;
      for (int k = std::max(a2, c); k < n; ++k) s += m[k * n + a2] * m[k * n + c];
      g[a2 * n + c] = s;
    }
  }
}

// Two doubles that advance together. x86-64 always has SSE2, whichever the
// compiler; other targets (ARM) use the plain version, which gives the same
// values. AVX2 is left out on purpose: GCC on Windows does not align the
// stack for it and the code crashes.
#ifdef EXUBERCORE_SSE2
struct Pair {
  __m128d v;
  Pair() = default;
  Pair(double a) : v(_mm_set1_pd(a)) {}
  Pair(double a, double b) : v(_mm_set_pd(b, a)) {}
  Pair(__m128d a) : v(a) {}
  double first() const { return _mm_cvtsd_f64(v); }
  double second() const { return _mm_cvtsd_f64(_mm_unpackhi_pd(v, v)); }
};
EXUBERCORE_INLINE Pair operator+(Pair a, Pair b) { return _mm_add_pd(a.v, b.v); }
EXUBERCORE_INLINE Pair operator-(Pair a, Pair b) { return _mm_sub_pd(a.v, b.v); }
EXUBERCORE_INLINE Pair operator*(Pair a, Pair b) { return _mm_mul_pd(a.v, b.v); }
EXUBERCORE_INLINE Pair operator/(Pair a, Pair b) { return _mm_div_pd(a.v, b.v); }
EXUBERCORE_INLINE Pair root(Pair a) { return _mm_sqrt_pd(a.v); }
#else
struct Pair {
  double a, b;
  Pair() = default;
  Pair(double s) : a(s), b(s) {}
  Pair(double s, double t) : a(s), b(t) {}
  double first() const { return a; }
  double second() const { return b; }
};
EXUBERCORE_INLINE Pair operator+(Pair x, Pair y) { return Pair(x.a + y.a, x.b + y.b); }
EXUBERCORE_INLINE Pair operator-(Pair x, Pair y) { return Pair(x.a - y.a, x.b - y.b); }
EXUBERCORE_INLINE Pair operator*(Pair x, Pair y) { return Pair(x.a * y.a, x.b * y.b); }
EXUBERCORE_INLINE Pair operator/(Pair x, Pair y) { return Pair(x.a / y.a, x.b / y.b); }
EXUBERCORE_INLINE Pair root(Pair x) { return Pair(std::sqrt(x.a), std::sqrt(x.b)); }
#endif
EXUBERCORE_INLINE double root(double a) { return std::sqrt(a); }

// The two sequences radf() keeps: badf (windows from the first observation)
// and the running maximum over window starts, bsadf. Window start 0 must come
// first. A NaN there stays, and a NaN from any later start is skipped.
struct Maxima {
  double* badf;
  double* bsadf;
  EXUBERCORE_INLINE void add(int j, int i, double t) {
    if (j == 0) {
      badf[i] = bsadf[i] = t;
    } else if (t > bsadf[i]) {
      bsadf[i] = t;
    }
  }
  EXUBERCORE_INLINE void add(int j, int i, Pair t) {
    add(j, i, t.first());
    add(j + 1, i, t.second());
  }
  void finish(int) {}
  void finish_pair(int) {}
};

// What radf_nested() keeps. The windows of sample size n are those that end
// by its last observation and are at least minw(n) long, so its gsadf can be
// read off the running maximum over starts at the moment the last start that
// qualifies is done. i counts window ends from the end of the first window.
struct NestedMaxima {
  const arma::ivec& minw;
  int n_obs, mmin;
  int first_end;               // last observation of the smallest sample size
  arma::ivec sizes;            // distinct minimum windows, ascending
  std::vector<double> badf, over_starts;
  std::vector<double> before;  // over_starts without the second start of a pair
  std::vector<double> bsadf_max;  // per size: maximum of its bsadf so far
  std::vector<double> gsadf;

  NestedMaxima(const arma::ivec& minw_, int n_obs_, int first_end_)
      : minw(minw_), n_obs(n_obs_), mmin(minw_.min()), first_end(first_end_),
        sizes(arma::unique(minw_)),
        badf(n_obs_ - mmin + 1), over_starts(badf.size(), -arma::datum::inf),
        before(over_starts), bsadf_max(sizes.n_elem, -arma::datum::inf),
        gsadf(minw_.n_elem, -arma::datum::inf) {}

  EXUBERCORE_INLINE void add(int j, int i, double t) {
    if (j == 0) badf[i] = t;
    if (t > over_starts[i]) over_starts[i] = t;
    if (j % 2 == 0) before[i] = over_starts[i];
  }
  EXUBERCORE_INLINE void add(int j, int i, Pair t) {
    const double a = t.first(), b = t.second();
    if (j == 0) badf[i] = a;
    double m = over_starts[i];
    m = a > m ? a : m;
    before[i] = m;
    over_starts[i] = b > m ? b : m;
  }
  void finish(int j) { settle(j, over_starts); }
  void finish_pair(int j) {
    settle(j, before);
    settle(j + 1, over_starts);
  }

  // Start j is the last one whose window ending at e = j + size - 1 is at
  // least size long, so bsadf(e) for that size is final.
  void settle(int j, const std::vector<double>& maxima) {
    for (arma::uword a = 0; a < sizes.n_elem; ++a) {
      const int size = static_cast<int>(sizes(a)), e = j + size - 1;
      if (e >= n_obs) break;
      if (maxima[e - mmin + 1] > bsadf_max[a]) bsadf_max[a] = maxima[e - mmin + 1];
      const int k = e - first_end;
      if (k >= 0 && k < static_cast<int>(minw.n_elem) && minw(k) == size) gsadf[k] = bsadf_max[a];
    }
  }
};

// Running sums of the lag == 0 regression of d on (1, x), for one window
// start (S = double) or two neighbouring ones (S = Pair).
template <class S>
struct Sums {
  S sx, sd, sxx, sxd, sdd;
  EXUBERCORE_INLINE void add(double x, double d) {
    sx = sx + x;
    sd = sd + d;
    sxx = sxx + x * x;
    sxd = sxd + x * d;
    sdd = sdd + d * d;
  }
  EXUBERCORE_INLINE S tstat(S T) const {
    const S sxx_c = sxx - sx * sx / T;
    const S sxd_c = sxd - sx * sd / T;
    const S sdd_c = sdd - sd * sd / T;
    const S gamma = sxd_c / sxx_c;
    const S ssr = sdd_c - gamma * sxd_c;
    return gamma / root(ssr / (T - 2.0) / sxx_c);
  }
};

template <class Out>
void windows_lag0(const double* x, const double* d, int start, int total, Out& out) {
  const int n = start + total - 1;
  // Window start j, for window ends e < end.
  const auto single = [&](int j, int end) {
    Sums<double> s{0, 0, 0, 0, 0};
    for (int e = j; e < j + start - 1; ++e) s.add(x[e], d[e]);
    for (int e = j + start - 1; e < end; ++e) {
      s.add(x[e], d[e]);
      out.add(j, e - start + 1, s.tstat(e - j + 1));
    }
    return s;
  };
  int j = 0;
  for (; j + 1 < total; j += 2) {
    // Both starts have a full window from end j + start on.
    const Sums<double> a = single(j, j + start), b = single(j + 1, j + start);
    Sums<Pair> s{{a.sx, b.sx}, {a.sd, b.sd}, {a.sxx, b.sxx}, {a.sxd, b.sxd}, {a.sdd, b.sdd}};
    Pair T(start + 1, start);
    for (int e = j + start; e < n; ++e, T = T + 1.0) {
      s.add(x[e], d[e]);
      out.add(j, e - start + 1, s.tstat(T));
    }
    out.finish_pair(j);
  }
  if (j < total) {
    single(j, n);
    out.finish(j);
  }
}

// State of the lag > 0 regression for one or two window starts: the inverse
// g = (X'X)^-1, of which only the upper triangle is used, X'y and y'y. nc is
// a template parameter so that the compiler can unroll the small loops.
template <class S, int nc>
struct Regression {
  S g[nc][nc], xty[nc], yty;

  EXUBERCORE_INLINE S inverse(int a, int c) const { return c < a ? g[c][a] : g[a][c]; }

  // Sherman-Morrison rank-1 update for the new row (xe, ye).
  EXUBERCORE_INLINE void add(const double* xe, double ye) {
    S gx[nc], denom = 1.0;
    EXUBERCORE_UNROLL
    for (int a = 0; a < nc; ++a) {
      S acc = 0.0;
      EXUBERCORE_UNROLL
      for (int c = 0; c < nc; ++c) acc = acc + inverse(a, c) * xe[c];
      gx[a] = acc;
      denom = denom + acc * xe[a];
    }
    EXUBERCORE_UNROLL
    for (int a = 0; a < nc; ++a) xty[a] = xty[a] + xe[a] * ye;
    yty = yty + ye * ye;
    EXUBERCORE_UNROLL
    for (int a = 0; a < nc; ++a) {
      EXUBERCORE_UNROLL
      for (int c = 0; c < nc; ++c) {
        if (c >= a) g[a][c] = g[a][c] - gx[a] * gx[c] / denom;
      }
    }
  }

  EXUBERCORE_INLINE S tstat(S T) const {
    S ssr = yty, b1 = 0.0;
    EXUBERCORE_UNROLL
    for (int a = 0; a < nc; ++a) {
      S acc = 0.0;
      EXUBERCORE_UNROLL
      for (int c = 0; c < nc; ++c) acc = acc + inverse(a, c) * xty[c];
      if (a == 1) b1 = acc;
      ssr = ssr - acc * xty[a];
    }
    return b1 / root(ssr / (T - double(nc)) * g[1][1]);
  }
};

template <int nc, class Out>
void windows_lag(const arma::mat& yxmat, const double* y, int start, int total, Out& out) {
  const int n = start + total - 1;
  const double* x[nc];
  for (int a = 0; a < nc; ++a) x[a] = yxmat.colptr(a + 1);

  const auto single = [&](int j, int end) {
    double xtx[nc * nc] = {}, inv[nc * nc], l[nc * nc], m[nc * nc], xe[nc];
    Regression<double, nc> s;
    for (int a = 0; a < nc; ++a) s.xty[a] = 0;
    s.yty = 0;
    for (int e = j; e < j + start; ++e) {
      EXUBERCORE_UNROLL
      for (int a = 0; a < nc; ++a) {
        s.xty[a] += x[a][e] * y[e];
        EXUBERCORE_UNROLL
        for (int c = 0; c < nc; ++c) xtx[a * nc + c] += x[a][e] * x[c][e];
      }
      s.yty += y[e] * y[e];
    }
    inv_spd(xtx, nc, inv, l, m);
    for (int a = 0; a < nc; ++a) {
      for (int c = 0; c < nc; ++c) s.g[a][c] = inv[a * nc + c];
    }
    out.add(j, j, s.tstat(start));
    for (int e = j + start; e < end; ++e) {
      for (int a = 0; a < nc; ++a) xe[a] = x[a][e];
      s.add(xe, y[e]);
      out.add(j, e - start + 1, s.tstat(e - j + 1));
    }
    return s;
  };
  int j = 0;
  for (; j + 1 < total; j += 2) {
    // Both starts have a full window from end j + start on.
    const Regression<double, nc> a = single(j, j + start + 1), b = single(j + 1, j + start + 1);
    Regression<Pair, nc> s;
    for (int r = 0; r < nc; ++r) {
      s.xty[r] = Pair(a.xty[r], b.xty[r]);
      for (int c = 0; c < nc; ++c) s.g[r][c] = Pair(a.g[r][c], b.g[r][c]);
    }
    s.yty = Pair(a.yty, b.yty);
    Pair T(start + 2, start + 1);
    double xe[nc];
    for (int e = j + start + 1; e < n; ++e, T = T + 1.0) {
      EXUBERCORE_UNROLL
      for (int r = 0; r < nc; ++r) xe[r] = x[r][e];
      s.add(xe, y[e]);
      out.add(j, e - start + 1, s.tstat(T));
    }
    out.finish_pair(j);
  }
  if (j < total) {
    single(j, n);
    out.finish(j);
  }
}

// The same for any number of regressors, one window start at a time.
template <class Out>
void windows_any_lag(const arma::mat& yxmat, const double* y, int start, int total, Out& out) {
  const int nc = yxmat.n_cols - 1;
  const arma::mat x = yxmat.cols(1, nc);
  std::vector<double> xtx(nc * nc), xty(nc), g(nc * nc), l(nc * nc), m(nc * nc), b(nc), gx(nc), xe(nc);

  for (int j = 0; j < total; ++j) {
    std::fill(xtx.begin(), xtx.end(), 0.0);
    std::fill(xty.begin(), xty.end(), 0.0);
    double yty = 0;
    for (int e = j; e < start + total - 1; ++e) {
      for (int a = 0; a < nc; ++a) xe[a] = x(e, a);
      const double ye = y[e];
      for (int a = 0; a < nc; ++a) xty[a] += xe[a] * ye;
      yty += ye * ye;
      const int T = e - j + 1;
      if (T <= start) {
        for (int a = 0; a < nc; ++a) {
          for (int c = 0; c < nc; ++c) xtx[a * nc + c] += xe[a] * xe[c];
        }
        if (T < start) continue;
        inv_spd(xtx.data(), nc, g.data(), l.data(), m.data());
      } else {
        // Sherman-Morrison rank-1 update of (X'X)^-1 for the new row.
        double denom = 1.0;
        for (int a = 0; a < nc; ++a) {
          double acc = 0;
          for (int c = 0; c < nc; ++c) acc += g[a * nc + c] * xe[c];
          gx[a] = acc;
          denom += xe[a] * acc;
        }
        for (int a = 0; a < nc; ++a)
          for (int c = 0; c < nc; ++c) g[a * nc + c] -= gx[a] * gx[c] / denom;
      }
      double ssr = yty;
      for (int a = 0; a < nc; ++a) {
        double acc = 0;
        for (int c = 0; c < nc; ++c) acc += g[a * nc + c] * xty[c];
        b[a] = acc;
        ssr -= acc * xty[a];
      }
      out.add(j, T - start + j, b[1] / std::sqrt(ssr / (T - nc) * g[1 * nc + 1]));
    }
    out.finish(j);
  }
}

// The t-statistic of every window [j, e] with at least start observations.
// Running cross-products make each window cost O(1) (lag == 0) or O(nc^2)
// (lag > 0), the residual vector is never re-formed, and the whole grid
// takes O(n^2) where refitting every window takes O(n^3).
template <class Out>
void all_windows(const arma::mat& yxmat, int start, int lag, Out& out) {
  const int total = static_cast<int>(yxmat.n_rows) - start + 1;
  // Every regression has an intercept, so measuring the level from the first
  // observation leaves the t-statistics unchanged. Without it the sums of
  // squares lose the digits that the level takes up.
  if (lag == 0) {
    const arma::vec d = yxmat.col(0) - yxmat.col(1);  // regress dy on (1, y_{t-1}): t on gamma = beta - 1
    const arma::vec x = yxmat.col(1) - yxmat(0, 1);
    windows_lag0(x.memptr(), d.memptr(), start, total, out);
    return;
  }
  // Regress dy on (1, y_{t-1}, dy lags). The t-statistic is the same as
  // for y on the same regressors (gamma = beta - 1), but SSR = dy'dy - b'X'dy
  // is no longer a difference of two nearly equal O(y^2) sums when y has
  // large levels.
  const arma::vec y = yxmat.col(0) - yxmat.col(2);
  arma::mat z = yxmat;
  z.col(2) -= yxmat(0, 2);
  switch (yxmat.n_cols - 1) {  // regressors (the first column is y): lags 1 to 4
    case 3: windows_lag<3>(z, y.memptr(), start, total, out); break;
    case 4: windows_lag<4>(z, y.memptr(), start, total, out); break;
    case 5: windows_lag<5>(z, y.memptr(), start, total, out); break;
    case 6: windows_lag<6>(z, y.memptr(), start, total, out); break;
    default: windows_any_lag(z, y.memptr(), start, total, out);
  }
}

}  // namespace

arma::vec radf(const arma::mat& yxmat, int min_win, int lag) {
  if (lag < 0) {
    throw std::invalid_argument("lag must be non-negative");
  }
  if (min_win < 2 || min_win > static_cast<int>(yxmat.n_rows)) {
    throw std::invalid_argument("min_win must be between 2 and nrow(yxmat)");
  }
  if (lag > 0 && static_cast<int>(yxmat.n_cols) < lag + 2) {
    throw std::invalid_argument("yxmat must have at least lag + 2 columns when lag > 0");
  }

  const int total = static_cast<int>(yxmat.n_rows) - min_win + 1;
  arma::vec badf(total), bsadf(total);
  bsadf.fill(-arma::datum::inf);
  Maxima out{badf.memptr(), bsadf.memptr()};
  all_windows(yxmat, min_win, lag, out);

  arma::vec results(2*total+3);
  results.rows(0, total-1) = badf;
  results(total) = badf(total-1);
  results(total+1) = max(badf);
  results(total+2) = max(bsadf);
  results.rows(total+3,2*total+2)=bsadf;
  return results;
}

arma::vec radf_nested(const arma::mat& yxmat, const arma::ivec& minw, int n_min, int lag) {
  if (lag < 0) throw std::invalid_argument("lag must be non-negative");
  const int K = static_cast<int>(minw.n_elem);
  if (K < 1) throw std::invalid_argument("minw must be non-empty");
  const int R = static_cast<int>(yxmat.n_rows);
  const int N = n_min + K - 1;
  if (R != N - 1 - lag) {
    throw std::invalid_argument("nrow(yxmat) must equal n_min + length(minw) - 2 - lag");
  }
  const int nc = static_cast<int>(yxmat.n_cols) - 1;  // regressors
  if (lag > 0 && nc < lag + 2) {
    throw std::invalid_argument("yxmat must have at least lag + 2 columns when lag > 0");
  }
  const int mmin = minw.min();
  const int need = (lag == 0) ? 3 : nc + 1;  // T - (#params) >= 1 for the variance
  if (mmin < need) throw std::invalid_argument("min(minw) is too small for the regression");
  for (int k = 0; k < K; ++k) {
    const int Rn = n_min + k - 1 - lag;
    if (minw(k) < mmin || Rn - minw(k) < 0) {
      throw std::invalid_argument("minw[k] must leave at least one window inside n = n_min + k");
    }
  }

  NestedMaxima maxima(minw, R, n_min - 2 - lag);
  all_windows(yxmat, mmin, lag, maxima);

  arma::vec out(R + K);
  out.head(mmin - 1).fill(arma::datum::nan);  // no window ends this early
  std::copy(maxima.badf.begin(), maxima.badf.end(), out.begin() + mmin - 1);
  std::copy(maxima.gsadf.begin(), maxima.gsadf.end(), out.begin() + R);
  return out;
}

// A line-for-line port of exuber's R gls_dfstat_grid() (R/radf_tt.R at
// exuber 1bb11d7), whose output is frozen in tests/fixtures/golden/gls_*.
arma::vec radf_gls(const arma::vec& y, int min_win) {
  const int n = static_cast<int>(y.n_elem);
  const int n1 = n - 1;
  if (min_win < 2 || min_win >= n1) {
    throw std::invalid_argument("min_win must be at least 2 and smaller than length(y) - 1");
  }
  // Prefix sums of y_{t-1}^2, y_{t-1} dy_t and dy_t^2, y demeaned by y(0).
  std::vector<double> cxx(n1 + 1, 0.0), cxy(n1 + 1, 0.0), cyy(n1 + 1, 0.0);
  for (int t = 0; t < n1; ++t) {
    const double ylag = y(t) - y(0);
    const double dy = (y(t + 1) - y(0)) - ylag;
    cxx[t + 1] = cxx[t] + ylag * ylag;
    cxy[t + 1] = cxy[t] + ylag * dy;
    cyy[t + 1] = cyy[t] + dy * dy;
  }

  const int total = n1 - min_win + 1;
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const double ninf = -std::numeric_limits<double>::infinity();
  arma::vec out(2 * total + 3);
  double sadf = ninf, gsadf = ninf;
  for (int i = 0; i < total; ++i) {
    const int b = min_win + i;  // window end, 1-based as in the R code
    double badf = nan, bsadf = ninf;
    for (int a = 1; a <= b - min_win + 1; ++a) {
      const double sxx = cxx[b] - cxx[a - 1];
      const double sxy = cxy[b] - cxy[a - 1];
      const double syy = cyy[b] - cyy[a - 1];
      const double len = b - a + 1;
      const double beta = sxy / sxx;
      const double sigma2 = (syy - beta * sxy) / (len - 1);
      const double t = sxy / std::sqrt(sigma2 * sxx);
      if (!std::isfinite(t)) continue;
      if (a == 1) badf = t;
      if (t > bsadf) bsadf = t;
    }
    out(i) = badf;
    out(total + 3 + i) = bsadf;
    if (badf > sadf) sadf = badf;  // NaN compares false, as na.rm = TRUE
    if (bsadf > gsadf) gsadf = bsadf;
  }
  out(total) = out(total - 1);
  out(total + 1) = sadf;
  out(total + 2) = gsadf;
  return out;
}

arma::vec radf_wls(const arma::vec& y, const arma::vec& sigma2, int min_win) {
  const int n = static_cast<int>(y.n_elem);
  const int n1 = n - 1;
  if (min_win < 2 || min_win >= n1) {
    throw std::invalid_argument("min_win must be at least 2 and smaller than length(y) - 1");
  }
  if (static_cast<int>(sigma2.n_elem) != n1) {
    throw std::invalid_argument("sigma2 must have length(y) - 1 elements");
  }
  // Prefix sums of w_t y_{t-1}^2 and w_t y_{t-1} dy_t, w_t = 1 / sigma2_t,
  // y demeaned by y(0).
  std::vector<double> cxx(n1 + 1, 0.0), cxy(n1 + 1, 0.0);
  for (int t = 0; t < n1; ++t) {
    const double w = 1.0 / sigma2(t);
    const double ylag = y(t) - y(0);
    const double dy = (y(t + 1) - y(0)) - ylag;
    cxx[t + 1] = cxx[t] + w * (ylag * ylag);
    cxy[t + 1] = cxy[t] + w * (ylag * dy);
  }

  const int total = n1 - min_win + 1;
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const double ninf = -std::numeric_limits<double>::infinity();
  arma::vec out(2 * total + 3);
  double sadf = ninf, gsadf = ninf;
  for (int i = 0; i < total; ++i) {
    const int b = min_win + i;
    double badf = nan, bsadf = ninf;
    for (int a = 1; a <= b - min_win + 1; ++a) {
      const double t = (cxy[b] - cxy[a - 1]) / std::sqrt(cxx[b] - cxx[a - 1]);
      if (!std::isfinite(t)) continue;
      if (a == 1) badf = t;
      if (t > bsadf) bsadf = t;
    }
    out(i) = badf;
    out(total + 3 + i) = bsadf;
    if (badf > sadf) sadf = badf;
    if (bsadf > gsadf) gsadf = bsadf;
  }
  out(total) = out(total - 1);
  out(total + 1) = sadf;
  out(total + 2) = gsadf;
  return out;
}

} // namespace exubercore
