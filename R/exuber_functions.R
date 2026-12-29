# Queryable function registry -- added 2026-08-18 in response to feedback
# that naming conventions alone (radf_/_test/dating_/monitor_, see
# vignette("naming-and-analysis")) are too easy to misremember or disagree
# about (monitor() vs. radf_monitor() being exactly that argument).
# This is the actual, checkable source of truth: update this table whenever
# an exported test/procedure function is added, renamed, or reclassified --
# same as _pkgdown.yml/NEWS.md/CLAUDE.md/the vignette already need updating.
#
# `family` is a comma-separated string, not a list-column, so a function
# belonging to more than one family (monitor() is both "adf" and
# "monitor") is one row, filtered with grepl() rather than needing a second
# join table for what are, so far, three multi-family cases (radf_sbz_union()
# and radf_kp_union() are the others: radf_-prefixed and built on the
# recursive DF grid, but bundled statistic-plus-critical-value tests).
exuber_registry <- function() {
  tibble::tribble(
    ~name              , ~family       , ~description                                                                                                                                                           ,
    "radf"             , "adf"         , "The recursive ADF/SADF/GSADF/BSADF statistic (Phillips, Shi & Yu 2015)."                                                                                              ,
    "radf_mc_cv"       , "adf"         , "Monte Carlo critical values for radf()."                                                                                                                              ,
    "radf_wb_cv"       , "adf"         , "Wild bootstrap critical values for radf() (heteroskedasticity-robust)."                                                                                               ,
    "radf_wb_ps_cv"    , "adf"         , "Phillips & Shi (2020) wild bootstrap critical values with a training-window boundary, used by monitor()."                                                             ,
    "radf_sb_cv"       , "adf"         , "Panel sieve bootstrap critical values for radf()."                                                                                                                    ,
    "radf_tt"          , "adf"         , "Time-transformed test (STADF/GSTADF), bootstrap-free heteroskedasticity robustness."                                                                                  ,
    "radf_tt_cv"       , "adf"         , "Pivotal asymptotic critical values for radf_tt()."                                                                                                                    ,
    "radf_sign"        , "adf"         , "Sign-based sPWY/sPSY test, exactly invariant to heteroskedasticity."                                                                                                  ,
    "radf_sign_cv"     , "adf"         , "Critical values for radf_sign()."                                                                                                                                     ,
    "radf_sign_dm"     , "adf"         , "Recursively demeaned sign-based test, robust to deterministic level shifts too."                                                                                      ,
    "radf_sign_dm_cv"  , "adf"         , "Critical values for radf_sign_dm()."                                                                                                                                  ,
    "radf_common"      , "adf"         , "Common-bubble detection via PCA + radf() on the leading factor."                                                                                                      ,
    "radf_common_cv"   , "adf"         , "Panel-width-specific critical values for radf_common()."                                                                                                              ,
    "radf_kp"          , "adf"         , "Kernel-purge heteroskedasticity-robust test; purges volatility, then radf() with or without intercept."                                                               ,
    "radf_kp_cv"       , "adf"         , "Critical values for radf_kp(); radf_mc_cv() with an intercept, the no-intercept null without."                                                                        ,
    "radf_kp_union"    , "adf,test"    , "Union of the kernel-purge tests with and without intercept (UPSY); bundles statistics and their purged Monte Carlo critical values."                                  ,
    "radf_recovery"    , "adf"         , "Reverse-regression crisis-origination/recovery dating."                                                                                                               ,
    "radf_recovery_cv" , "adf"         , "Critical values for radf_recovery() (its own null, not radf_mc_cv()'s)."                                                                                              ,
    "monitor"          , "adf,monitor" , "Real-time monitoring (Family A); reuses radf()'s badf/bsadf directly."                                                                                                ,
    "lbi_test"         , "test"        , "Locally best invariant test for a bubble spanning the whole sample (Breitung & Diegel 2025)."                                                                         ,
    "ssu_test"         , "test"        , "Stochastic explosive-coefficient tests SSU/GSSU on squared first differences, optional UR/GUR union with SADF/GSADF (Kurozumi & Nishi 2025)."                         ,
    "cusum_test"       , "test"        , "Retrospective CUSUM and CUSUM-of-squares bubble tests (Kurozumi & Nishi 2025)."                                                                                       ,
    "quantile_test"    , "test"        , "Quantile-regression global test, an alternative to the mean-regression ADF family."                                                                                   ,
    "cobubble_test"    , "test"        , "KPSS-type co-explosive test between two series (Evripidou, Harvey, Leybourne & Sollis 2022)."                                                                         ,
    "radf_sbz"         , "adf"         , "SBZ WLS/kernel-volatility-weighted recursive statistic (supBZ), heteroskedasticity-robust."                                                                           ,
    "radf_sbz_cv"      , "adf"         , "Wild bootstrap critical values for radf_sbz()."                                                                                                                       ,
    "radf_sbz_union"   , "adf,test"    , "SBZ union-of-rejections test (supDF and supBZ, paired bootstrap); bundles statistic and critical value because U's definition requires it."                           ,
    "dating_hls"       , "dating"      , "SSR/BIC single-bubble dating (Harvey, Leybourne & Sollis 2017); no critical value needed."                                                                            ,
    "dating_hlw"       , "dating"      , "SSR/BIC multi-bubble dating, wraps dating_hls() per detected episode."                                                                                                ,
    "dating_knp"       , "dating"      , "Bias-corrected SSR dating, one or several bubbles via dynamic programming (Kejriwal, Nguyen & Perron 2025)."                                                          ,
    "dating_pdc"       , "dating"      , "Sequential sample-splitting regime dating."                                                                                                                           ,
    "monitor_cusum"    , "monitor"     , "CUSUM/CUSUMV real-time monitoring, closed-form boundary, no bootstrap."                                                                                               ,
    "monitor_lbi"      , "monitor"     , "Sequential extension of lbi_test(), weighted or constant boundary."                                                                                                   ,
    "monitor_quantile" , "monitor"     , "QPWY/QPSY recursive quantile-regression monitoring."                                                                                                                  ,
    "rootstamp"        , "root"        , "Confidence interval + doubling time on the magnitude of the explosive root; default method fits a single sub-sample, radf_obj method runs every datestamp() episode." ,
    "contagion_reg"    , "regression"  , "Bubble contagion regression (Greenaway-McGrevy & Phillips 2016); point estimation, no test."
  )
}

#' Look Up exuber's Test/Procedure Functions by Family
#'
#' The naming conventions (\code{radf_}, \code{_test}, \code{dating_} and
#' \code{monitor_}, see \code{vignette("naming-and-analysis")}) are a guide and not
#' a contract. They are easy to misremember, and they are occasionally traded off
#' deliberately: \code{monitor()} uses the ADF family internally but is named after
#' what it does. This function is the queryable source of truth for which of the
#' package's test, dating, monitoring and root-inference functions belong to which
#' family.
#'
#' @param family One of \code{"adf"} (built on the recursive ADF core),
#' \code{"test"} (a standalone hypothesis test), \code{"dating"} (point estimation
#' or model selection, with no formal test), \code{"monitor"} (real-time or
#' sequential), \code{"root"} (confidence-interval inference on the explosive root),
#' \code{"regression"} (point estimation, no test) or \code{NULL} (default) for
#' every function. A function can belong to more than one family: \code{monitor()}
#' is both \code{"adf"} and \code{"monitor"}.
#'
#' @return A tibble with the columns \code{name}, \code{family} and
#' \code{description}, and one row for each function.
#'
#' @seealso \code{vignette("naming-and-analysis", package = "exuber")} for the full
#' naming scheme and for which functions work with \code{summary()},
#' \code{\link{datestamp}}, \code{tidy} and \code{autoplot}.
#'
#' @examples
#' exuber_functions()
#' exuber_functions(family = "monitor")
#' exuber_functions(family = "test")
#'
#' @export
exuber_functions <- function(family = NULL) {
  reg <- exuber_registry()
  if (is.null(family)) {
    return(reg)
  }
  valid <- c("adf", "test", "dating", "monitor", "root", "regression")
  if (!family %in% valid) {
    stop_glue(
      "'family' must be one of {paste(valid, collapse = ', ')}, not '{family}'."
    )
  }
  reg[grepl(family, reg$family, fixed = TRUE), ]
}
