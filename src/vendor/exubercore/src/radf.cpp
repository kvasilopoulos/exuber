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

namespace exubercore {

using namespace arma;

namespace {

// Inverse of the small symmetric positive-definite matrix a (n x n, both
// triangles filled) through its Cholesky factor, written into g. Plain loops
// keep LAPACK out of radf(): the simulation loops call radf() from several
// threads at once, and not every LAPACK build is safe for that (vcpkg's
// OpenBLAS on Windows reported well-conditioned matrices as singular).
void inv_spd(const std::vector<double>& a, int n, std::vector<double>& g) {
  std::vector<double> l(n * n, 0.0);  // lower Cholesky factor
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
  std::vector<double> m(n * n, 0.0);  // L^-1, by forward substitution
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

  int start = min_win;
  int end = yxmat.n_rows;
  int total = end - start + 1;

  arma::mat tstat = zeros<mat>(total, total);
  tstat.fill(arma::datum::nan);

  // Both branches keep running cross-products, so each window costs O(1)
  // (lag == 0) or O(nc^2) (lag > 0) and the residual vector is never
  // re-formed. This is the same closed-form SSR that radf_nested() uses, and
  // it brings the whole grid from O(n^3) down to O(n^2).
  if (lag == 0) {
    const arma::vec x = yxmat.col(1);
    const arma::vec d = yxmat.col(0) - x;  // regress dy on (1, y_{t-1}): t on gamma = beta - 1

    for (int j = 0; j < total; ++j) {
      double sx = 0, sd = 0, sxx = 0, sxd = 0, sdd = 0;
      for (int e = j; e < j + start - 1; ++e) {
        sx += x(e); sd += d(e); sxx += x(e) * x(e); sxd += x(e) * d(e); sdd += d(e) * d(e);
      }
      for (int i = j; i < total; ++i) {
        const int e = start + i - 1;  // last observation of window [j, e]
        sx += x(e); sd += d(e); sxx += x(e) * x(e); sxd += x(e) * d(e); sdd += d(e) * d(e);
        const int T = start + i - j;
        const double sxx_c = sxx - sx * sx / T;
        const double sxd_c = sxd - sx * sd / T;
        const double sdd_c = sdd - sd * sd / T;
        const double gamma = sxd_c / sxx_c;
        const double ssr = sdd_c - gamma * sxd_c;
        tstat(i, j) = gamma / std::sqrt(ssr / (T - 2) / sxx_c);
      }
    }
  } else {
    const int nc = yxmat.n_cols - 1;  // regressors (the first column is y)
    const arma::mat x = yxmat.cols(1, nc);
    // Regress dy on (1, y_{t-1}, dy lags). The t-statistic is the same as
    // for y on the same regressors (gamma = beta - 1), but SSR = dy'dy - b'X'dy
    // is no longer a difference of two nearly equal O(y^2) sums when y has
    // large levels.
    const arma::vec y = yxmat.col(0) - yxmat.col(2);
    std::vector<double> xtx(nc * nc), xty(nc), g(nc * nc), b(nc), gx(nc), xe(nc);

    for (int j = 0; j < total; ++j) {
      std::fill(xtx.begin(), xtx.end(), 0.0);
      std::fill(xty.begin(), xty.end(), 0.0);
      double yty = 0;
      for (int e = j; e < j + start - 1; ++e) {
        const double ye = y(e);
        for (int a = 0; a < nc; ++a) {
          xty[a] += x(e, a) * ye;
          for (int c = 0; c < nc; ++c) xtx[a * nc + c] += x(e, a) * x(e, c);
        }
        yty += ye * ye;
      }
      for (int i = j; i < total; ++i) {
        const int e = start + i - 1;
        for (int a = 0; a < nc; ++a) xe[a] = x(e, a);
        const double ye = y(e);
        for (int a = 0; a < nc; ++a) {
          xty[a] += xe[a] * ye;
          for (int c = 0; c < nc; ++c) xtx[a * nc + c] += xe[a] * xe[c];
        }
        yty += ye * ye;
        const int T = start + i - j;
        if (i == j) {
          inv_spd(xtx, nc, g);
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
        tstat(i, j) = b[1] / std::sqrt(ssr / (T - nc) * g[1 * nc + 1]);
      }
    }
  }

  double adf = tstat(total-1, 0);
  arma::vec badf = tstat.col(0);
  double sadf = max(badf);
  arma::colvec bsadf = max(tstat, 1);
  double gsadf = max(bsadf);

  arma::vec results(2*total+3);
  results.rows(0, total-1) = badf;
  results.row(total)=adf;
  results.row(total+1)=sadf;
  results.row(total+2)=gsadf;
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

  // Distinct window sizes, so that the prefix maximum for each m is tracked
  // only once.
  arma::ivec ms = arma::unique(minw);
  const int M = static_cast<int>(ms.n_elem);
  std::vector<int> m_index(minw.max() + 1, -1);
  for (int a = 0; a < M; ++a) m_index[ms(a)] = a;

  arma::vec w0(R);  w0.fill(arma::datum::nan);
  // pmax(e) = max over starts j' <= j (so far) of W(j', e).
  arma::vec pmax(R);  pmax.fill(-arma::datum::inf);
  // gm(a, e) = W with window >= ms(a) ending at e, maximised over starts,
  // which is the bsadf sequence for window ms(a).
  arma::mat gm(M, R);  gm.fill(-arma::datum::inf);

  if (lag == 0) {
    // Same parametrisation as radf(): dy on the regressors, with the
    // t-statistic on gamma = beta - 1.
    const arma::vec x = yxmat.col(1);
    const arma::vec y = yxmat.col(0) - x;
    for (int j = 0; j + mmin - 1 < R; ++j) {
      double sx = 0, sy = 0, sxx = 0, sxy = 0, syy = 0;
      for (int e = j; e < R; ++e) {
        sx += x(e); sy += y(e); sxx += x(e) * x(e); sxy += x(e) * y(e); syy += y(e) * y(e);
        const int T = e - j + 1;
        if (T < mmin) continue;
        const double sxx_c = sxx - sx * sx / T;
        const double sxy_c = sxy - sx * sy / T;
        const double syy_c = syy - sy * sy / T;
        const double gamma = sxy_c / sxx_c;
        const double ssr = syy_c - gamma * sxy_c;
        const double t = gamma / std::sqrt(ssr / (T - 2) / sxx_c);
        if (j == 0) w0(e) = t;
        if (t > pmax(e)) pmax(e) = t;
      }
      for (int a = 0; a < M; ++a) {
        const int e = j + ms(a) - 1;
        if (e < R) gm(a, e) = pmax(e);
      }
    }
  } else {
    // We use plain arrays and hand-written nc x nc updates. The work per
    // window is a handful of tiny matrix-vector products, and the heap
    // allocations and BLAS calls of Armadillo temporaries cost more than the
    // arithmetic itself.
    const arma::mat x = yxmat.cols(1, nc);
    const arma::vec y = yxmat.col(0) - yxmat.col(2);  // dy, as in radf()
    std::vector<double> xtx(nc * nc), xty(nc), g(nc * nc), b(nc), gx(nc), xe(nc);
    for (int j = 0; j + mmin - 1 < R; ++j) {
      std::fill(xtx.begin(), xtx.end(), 0.0);
      std::fill(xty.begin(), xty.end(), 0.0);
      double yty = 0;
      for (int e = j; e < R; ++e) {
        for (int a = 0; a < nc; ++a) xe[a] = x(e, a);
        const double ye = y(e);
        for (int a = 0; a < nc; ++a) {
          xty[a] += xe[a] * ye;
          for (int c = 0; c < nc; ++c) xtx[a * nc + c] += xe[a] * xe[c];
        }
        yty += ye * ye;
        const int T = e - j + 1;
        if (T < mmin) continue;
        if (T == mmin) {
          inv_spd(xtx, nc, g);
        } else {
          // Sherman-Morrison rank-1 update of (X'X)^-1, as radf() does.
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
        const double t = b[1] / std::sqrt(ssr / (T - nc) * g[1 * nc + 1]);
        if (j == 0) w0(e) = t;
        if (t > pmax(e)) pmax(e) = t;
      }
      for (int a = 0; a < M; ++a) {
        const int e = j + ms(a) - 1;
        if (e < R) gm(a, e) = pmax(e);
      }
    }
  }

  // gsadf for n is the supremum, over ends e <= R_n - 1, of the window-m(n)
  // bsadf.
  for (int a = 0; a < M; ++a) {
    for (int e = 1; e < R; ++e) {
      if (gm(a, e - 1) > gm(a, e)) gm(a, e) = gm(a, e - 1);
    }
  }
  arma::vec out(R + K);
  out.rows(0, R - 1) = w0;
  for (int k = 0; k < K; ++k) {
    const int Rn = n_min + k - 1 - lag;
    out(R + k) = gm(m_index[minw(k)], Rn - 1);
  }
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
