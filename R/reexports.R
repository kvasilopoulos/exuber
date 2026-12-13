#' @importFrom ggplot2 fortify
#' @seealso \code{\link{fortify.radf_obj}}
#' \code{\link{fortify.ds_radf}}
#' @export
ggplot2::fortify

#' @importFrom ggplot2 autoplot
#' @seealso \code{\link{autoplot.radf_obj}}
#' \code{\link{autoplot.ds_radf}}
#' @export
ggplot2::autoplot

#' Create a complete ggplot appropriate to a particular data type
#'
#' `autoplot_series()` draws the series of an object with its shaded episodes,
#' in place of the test statistic that `autoplot()` draws. It is the S3
#' generic that other classes and packages can extend.
#'
#' @param object an object, whose class will determine the behaviour of autoplot_series
#' @param ... other arguments passed to specific methods
#'
#' @keywords internal
#' @return A \code{\link[ggplot2]{ggplot}} object, produced by the method.
#' @export
#' @seealso `autoplot()`
autoplot_series <- function(object, ...) {
  UseMethod("autoplot_series")
}

# ggplot2::autolayer

#' @importFrom generics tidy
#' @seealso \code{\link{tidy.radf_obj}}
#'  \code{\link{tidy.radf_cv}}
#'  \code{\link{tidy.radf_distr}}
#' @export
generics::tidy

#' @importFrom generics augment
#' @seealso \code{\link{augment.radf_obj}}
#'  \code{\link{augment.radf_cv}}
#' @export
generics::augment

#' Pipe operator
#'
#' @name %>%
#' @rdname pipe
#' @keywords internal
#' @export
#' @importFrom dplyr %>%
#' @usage lhs \%>\% rhs
NULL
