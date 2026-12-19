#' @section Package options:
#' \code{exuber.show_progress}
#' - Should lengthy operations such as \code{radf_recovery_cv()} show a progress
#'   bar? Default: TRUE. The simulations that run in C++ (see
#'   \code{exuber.ncores}) show none.
#'
#' \code{exuber.parallel}
#' - Should lengthy operations run on parallel worker processes? Default: TRUE in
#'   an interactive session and FALSE otherwise (scripts, knitr and R CMD check),
#'   because starting workers costs a few seconds. Set it to TRUE in a script to opt
#'   in. The worker cluster is started once per session and reused. The
#'   simulations of \code{radf_recovery_cv()} and \code{radf_common_cv()} honor
#'   the option. The standalone tests and monitors
#'   run serially regardless.
#'
#' \code{exuber.ncores}
#' - How many cores to use. It is the number of worker processes when
#'   \code{exuber.parallel} is TRUE. It is also, always, the number of threads on
#'   which \code{radf_mc_cv()}, \code{radf_wb_cv()}, \code{radf_wb_ps_cv()},
#'   \code{radf_sb_cv()} and their \code{_distr()} versions, \code{radf_recovery_cv()},
#'   \code{radf_tt_cv()}, \code{radf_sign_cv()} and \code{radf_sign_dm_cv()} run their replications in C++. Threads start
#'   at no noticeable cost, and the results of these functions do not depend on
#'   the number of threads. Default: the number of system cores minus 1 (2 in a
#'   non-interactive session), capped by the \code{MC_CORES} environment variable
#'   when it is set.
#'
#' \code{exuber.global_seed}
#' - When set, the seed feeds automatically into all functions that generate random
#'   numbers. Default: NA
#'
#' @name exuber
#' @useDynLib exuber, .registration = TRUE
#' @importFrom Rcpp evalCpp
#' @importFrom lifecycle badge
#' @importFrom stats setNames approx qcauchy lm.fit
#' @docType package
#' @keywords internal
"_PACKAGE"
