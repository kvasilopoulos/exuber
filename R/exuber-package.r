#' @section Package options:
#' \code{exuber.ncores}
#' - The number of threads on which \code{radf_mc_cv()}, \code{radf_wb_cv()},
#'   \code{radf_wb_ps_cv()}, \code{radf_sb_cv()} and their \code{_distr()} versions,
#'   \code{radf_recovery_cv()}, \code{radf_tt_cv()}, \code{radf_sign_cv()},
#'   \code{radf_sign_dm_cv()}, \code{radf_sbz_cv()}, \code{radf_sbz_union()},
#'   \code{radf_common_cv()}, \code{quantile_test()} and \code{monitor_quantile()} run
#'   their replications and quantile-regression fits in C++. Threads start at no
#'   noticeable cost, and the results of these functions do not depend on the number
#'   of threads. Default: the number of system cores minus 1 (2 in a non-interactive
#'   session), capped by the \code{MC_CORES} environment variable when it is set.
#'
#' \code{exuber.global_seed}
#' - When set, the seed feeds automatically into all functions that generate random
#'   numbers. A function that calls other simulations, such as
#'   \code{sim_coexplosive()}, sets the seed once when it starts. Default: NA
#'
#' @name exuber
#' @useDynLib exuber, .registration = TRUE
#' @importFrom Rcpp evalCpp
#' @importFrom lifecycle badge
#' @importFrom stats setNames approx qcauchy lm.fit
#' @docType package
#' @keywords internal
"_PACKAGE"
