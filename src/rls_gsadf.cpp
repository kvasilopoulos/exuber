//' @export
// [[Rcpp::depends(RcppArmadillo)]]
#include <RcppArmadillo.h>
#include "vendor/exubercore/include/exubercore/radf.hpp"
#include "vendor/exubercore/include/exubercore/sim.hpp"

// [[Rcpp::export]]
arma::vec rls_gsadf(const arma::mat & yxmat, int min_win, int lag = 0) {
  try {
    return exubercore::radf(yxmat, min_win, lag);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::vec rls_nested(const arma::mat & yxmat, const arma::ivec & minw, int n_min, int lag = 0) {
  try {
    return exubercore::radf_nested(yxmat, minw, n_min, lag);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::vec radf_gls_cpp(const arma::vec & y, int min_win) {
  try {
    return exubercore::radf_gls(y, min_win);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// Simulation loops of the critical values (exubercore/sim.hpp). The seed
// arrives as a double holding a whole number below 2^53, drawn from R's RNG
// by sim_seed(), so set.seed() keeps the results reproducible.

// [[Rcpp::export]]
arma::mat radf_mc_cpp(int n, int min_win, int nrep, int lag, double seed, int nthreads) {
  try {
    return exubercore::radf_mc(n, min_win, nrep, lag, static_cast<std::uint64_t>(seed), nthreads);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::mat radf_wb_cpp(const arma::vec& y, int min_win, int nboot, int dist, double seed,
                      int nthreads) {
  try {
    return exubercore::radf_wb(y, min_win, nboot, dist, static_cast<std::uint64_t>(seed), nthreads);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::mat radf_wb_ps_cpp(const arma::vec& y, const arma::vec& phi, const arma::vec& eps, int tb,
                         int min_win, int lag, int nboot, double seed, int nthreads) {
  try {
    return exubercore::radf_wb_ps(y, phi, eps, tb, min_win, lag, nboot,
                                  static_cast<std::uint64_t>(seed), nthreads);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::mat radf_sb_cpp(const arma::mat& y, const arma::mat& res, const arma::mat& coef,
                      const arma::mat& init, int min_win, int lag, int nboot, double seed,
                      int nthreads, bool center) {
  try {
    return exubercore::radf_sb(y, res, coef, init, min_win, lag, nboot,
                               static_cast<std::uint64_t>(seed), nthreads, center);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::mat radf_gls_mc_cpp(int n, int min_win, int nrep, int transform, double seed,
                          int nthreads) {
  try {
    return exubercore::radf_gls_mc(n, min_win, nrep, transform,
                                   static_cast<std::uint64_t>(seed), nthreads);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::vec radf_wls_cpp(const arma::vec& y, const arma::vec& sigma2, int min_win) {
  try {
    return exubercore::radf_wls(y, sigma2, min_win);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::mat radf_wb_wls_cpp(const arma::vec& y, const arma::vec& sigma2, int min_win, int nboot,
                          bool with_sadf, double seed, int nthreads) {
  try {
    return exubercore::radf_wb_wls(y, sigma2, min_win, nboot, with_sadf,
                                   static_cast<std::uint64_t>(seed), nthreads);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::mat radf_common_mc_cpp(int n, int N, int min_win, int nrep, double seed, int nthreads) {
  try {
    return exubercore::radf_common_mc(n, N, min_win, nrep, static_cast<std::uint64_t>(seed),
                                      nthreads);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::mat quantile_boundary_mc_cpp(int n, int min_win, int nrep, const arma::vec& delta,
                                   bool qpsy, double seed, int nthreads) {
  try {
    return exubercore::quantile_boundary_mc(n, min_win, nrep, delta, qpsy,
                                            static_cast<std::uint64_t>(seed), nthreads);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::vec quantile_stat_path_cpp(const arma::vec& y, double tau, int min_win, bool qpsy,
                                 int nthreads) {
  try {
    return exubercore::quantile_stat_path(y, tau, min_win, qpsy, nthreads);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}

// [[Rcpp::export]]
arma::vec quantile_boundary_boot_cpp(const arma::vec& y, double tau, int min_win, int nboot,
                                     bool qpsy, double seed, int nthreads) {
  try {
    return exubercore::quantile_boundary_boot(y, tau, min_win, nboot, qpsy,
                                              static_cast<std::uint64_t>(seed), nthreads);
  } catch (const std::exception& e) {
    Rcpp::stop(e.what());
  }
}
