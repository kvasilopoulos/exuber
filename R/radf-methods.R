# summary -----------------------------------------------------------------

#' Summarizing `radf` models
#'
#' \code{summary} method for radf models, which consist of a `radf_obj` and a `radf_cv`.
#'
#' @param object An object of class `radf_obj`. The output of \code{\link{radf}}.
#' @param cv An object of class `radf_cv`. The output of \code{\link{radf_mc_cv}},
#'   \code{\link{radf_wb_cv}} or \code{\link{radf_sb_cv}}.
#' @param ... Further arguments passed to methods. Not used.
#'
#' @return A list of summary statistics, which includes the estimated ADF, SADF and
#' GSADF test statistics and the corresponding critical values.
#'
#' @importFrom tidyr pivot_wider
#' @importFrom dplyr filter select
#' @importFrom rlang is_logical
#' @name summary.radf_obj
#' @examples
#' \donttest{
#' # Simulate bubble processes, compute the test statistics and critical values
#' rsim_data <- radf(sim_data)
#'
#' # Summary, diagnostics and datestamp (default)
#' summary(rsim_data)
#'
#' # Summary, diagnostics and datestamp (wild bootstrap critical values)
#'
#' wb <- radf_wb_cv(sim_data)
#'
#' summary(rsim_data, cv = wb)
#'
#' # summary() reports the same numbers autoplot() draws
#' autoplot(rsim_data, cv = wb)
#' }
#' @export
summary.radf_obj <- function(object, cv = NULL, ...) {
  cv <- cv %||% retrieve_crit(object)
  assert_class(cv, "radf_cv")
  assert_match(object, cv)
  ret <- summary_radf(cv, object, ...)

  ret %>%
    add_attr(
      minw = get_minw(object),
      lag = get_lag(object),
      method = get_method(cv),
      iter = get_iter(cv)
    ) %>%
    add_class("sm_radf")
}

summary_radf <- function(cv, ...) {
  UseMethod("summary_radf")
}

#' @export
summary_radf.mc_cv <- summary_radf.wb_cv <- function(cv, object, ...) {
  ret <- list()
  snames <- series_names(object)
  sm <- tidy_join(object, cv) %>%
    pivot_wider(names_from = sig, values_from = crit)
  for (nms in snames) {
    ret[[nms]] <- filter(sm, id == nms) %>%
      select(-id)
  }
  ret
}

#' @export
summary_radf.sb_cv <- function(cv, object, ...) {
  ret <- list()
  ret[["panel"]] <- tidy_join(object, cv, panel = TRUE) %>%
    pivot_wider(names_from = sig, values_from = crit) %>%
    select(-id)
  ret
}

#' @importFrom glue glue
#' @export
print.sm_radf <- function(x, ...) {
  # a summary keeps the cv's method but not its class
  iter_char <- if (identical(get_method(x), "Monte Carlo")) "nrep" else "nboot"
  cat_line()
  cat_rule(
    left = glue("Summary (minw = {get_minw(x)}, lag = {get_lag(x) %||% 0L})"),
    right = glue("{get_method(x)} ({iter_char} = {get_iter(x)})")
  )
  cat_line()
  print.listof(x, ...)
}

# diagnostics -------------------------------------------------------------

#' Diagnostics on hypothesis testing
#'
#' Reports whether the null hypothesis of a unit root is rejected against the
#' alternative of explosive behavior, for each series in a dataset.
#'
#' @param object  An object of class `obj`.
#' @param cv An object of class `cv`.
#' @param ... Further arguments passed to methods.
#'
#' @return A list with the series that reject the null hypothesis (positive) and the
#' series that do not (negative), together with the significance level.
#'
#' @details
#' \code{diagnostics} also stores a vector that takes the value 1 when there is a
#' period of explosive behavior and 0 otherwise.
#'
#' @export
diagnostics <- function(object, cv = NULL, ...) {
  UseMethod("diagnostics", object)
}

#' @rdname diagnostics
#' @importFrom dplyr case_when
#' @param option Whether to apply the "gsadf" or "sadf" methodology (default = "gsadf").
#' @param sig_lvl Significance level, one of 90, 95 or 99, that decides whether a
#' series counts as "positive" (rejects the null). It does not depend on the test
#' statistic chosen with \code{option}.
#' @export
#' @examples
#' \donttest{
#' # The default `cv` is fetched from the shared critical-value store
#' # (network on first use); pass `cv = radf_mc_cv(nrow(sim_data))` to stay offline
#' rsim_data <- radf(sim_data)
#' diagnostics(rsim_data)
#'
#' diagnostics(rsim_data, option = "sadf")
#'
#' # Gate on the 90% critical value instead of the 95% default
#' diagnostics(rsim_data, sig_lvl = 90)
#' }
diagnostics.radf_obj <- function(
  object,
  cv = NULL,
  option = c("gsadf", "sadf"),
  sig_lvl = 95,
  ...
) {
  # assert_class(object, "radf")
  cv <- cv %||% retrieve_crit(object)
  assert_class(cv, "radf_cv")
  assert_match(object, cv)
  option <- match.arg(option)
  assert_sig_lvl(sig_lvl)

  if (option == "sadf" && is_sb(cv)) {
    stop_glue("argument 'option' cannot  be be set to 'sadf' when cv is of class 'sb_cv'")
  }
  snames <- series_names(object)
  if (is_sb(cv)) {
    option <- "gsadf_panel"
  }
  out <- tidy_join(object, cv) %>%
    pivot_wider(names_from = sig, values_from = crit, names_prefix = "cv") %>%
    filter(stat == option)
  cv_col <- out[[paste0("cv", sig_lvl)]]
  # in case of simulation exercises
  dummy <- case_when(
    out$tstat < cv_col ~ 0,
    out$tstat >= cv_col ~ 1
  )
  sig <- case_when(
    out$tstat < out$cv90 ~ "Reject",
    out$tstat >= out$cv90 & out$tstat < out$cv95 ~ "10%",
    out$tstat >= out$cv95 & out$tstat < out$cv99 ~ "5%",
    out$tstat >= out$cv99 ~ "1%"
  )
  dummy_lgl <- as.logical(dummy)
  if (is_sb(cv)) {
    positive <- ifelse(dummy_lgl, "panel", NA)
    negative <- ifelse(dummy_lgl, NA, "panel")
  } else {
    positive <- snames[as.logical(dummy_lgl)]
    negative <- snames[!as.logical(dummy_lgl)]
  }
  list(
    positive = positive,
    negative = negative,
    sig = sig,
    dummy = dummy
  ) %>%
    add_attr(
      panel = is_sb(cv),
      series_names = if (!is_sb(cv)) snames,
      method = get_method(cv),
      option = option,
      sig_lvl = sig_lvl
    ) %>%
    add_class("dg_radf")
}

#' @export
tidy.dg_radf <- function(x, ...) {
  snames <- if (attr(x, "panel")) "panel" else series_names(x)
  sig <- gsub("%", "", x$sig)
  tibble(
    "series" = snames,
    "positive" = snames %in% x$positive,
    "negative" = snames %in% x$negative,
    "sig" = as.factor(ifelse(sig == "Reject", NA, sig))
  )
}


diagnostics_internal <- function(...) {
  dg <- diagnostics(...)
  if (all(dg$dummy == 0)) {
    test_lvl <- 100 - (attr(dg, "sig_lvl") %||% 95)
    stop_glue("Cannot reject H0 at the {test_lvl}% significance level")
  }
  if (purrr::is_bare_character(dg$positive, n = 0)) {
    stop_glue("Cannot reject H0")
  }
  unclass(dg)
}


#' @importFrom cli cat_line cat_rule
#' @importFrom glue glue
#' @importFrom rlang is_bare_character
#' @importFrom tibble tibble
#' @export
print.dg_radf <- function(x, ...) {
  cli::cat_line()
  cli::cat_rule(
    left = glue('Diagnostics (option = {attr(x, "option")})'),
    right = get_method(x)
  )
  cli::cat_line()
  if (attr(x, "panel")) {
    if (x$sig == "Reject") {
      cat(" Cannot reject H0 \n")
    } else {
      cat(" Rejects H0 at the", cli::col_red(x$sig), "significance level\n")
    }
  } else {
    width <- nchar(series_names(x))
    ngaps <- max(8, width) - width
    for (i in seq_along(series_names(x))) {
      cat(series_names(x)[i], ":", rep(" ", ngaps[i]), sep = "")
      if (x$sig[i] == "Reject") {
        cat(" Cannot reject H0 \n")
      } else {
        cat(" Rejects H0 at the", cli::col_red(x$sig[i]), "significance level\n")
      }
    }
  }
  cli::cat_line()
}

# datestamp ---------------------------------------------------------------

#' Date-stamping periods of mildly explosive behavior
#'
#' Computes the origination, termination and duration of the episodes in which a
#' time series shows explosive dynamics.
#'
#' @inheritParams diagnostics
#' @param min_duration The minimum duration of an explosive period for it to be
#' reported. The default is 0, and \code{log(n)} (\code{\link{psy_ds}}) with
#' \code{option = "svadf"}. With
#' \code{option = "svadf"} it applies both to the run above the origination
#' threshold and to the run below the collapse threshold.
#' @param nonrejected logical. Whether to return a table for every series, also
#' for those that do not reject the null hypothesis. A series that does not
#' reject has no episodes, so its table is empty: without evidence of explosive
#' behaviour over the whole sample, the crossings of the date-by-date critical
#' value are taken as chance, unless \code{require_rejection = FALSE}. It is
#' ignored when \code{option = "svadf"}.
#' @param sig_lvl Significance level, one of 90, 95 or 99. It is ignored when
#' \code{option = "svadf"}.
#' @param option One of \code{"gsadf"} or \code{"sadf"}, which date episodes
#' (PWY/PSY) against the critical values in \code{cv}, or \code{"svadf"}, the SV-ADF
#' asymmetric-threshold dating of Sarkar & Wells (2026). The \code{"svadf"} option
#' compares the coefficient statistic \eqn{\tau(\hat\rho - 1)} of an expanding
#' window of \eqn{\tau} observations with two closed-form thresholds that depend
#' only on the sample size, \code{log(tau)/10} for origination and
#' \code{log(tau)/2} for collapse, so it needs no \code{cv}. It computes the
#' statistic from the data in \code{object}, without lags, and takes only the
#' first window from it. See Caveats.
#' @param require_rejection logical. Whether to date a series only when its overall
#' statistic (GSADF or SADF) rejects the null hypothesis (default \code{TRUE}).
#' With \code{FALSE} every run above the critical values is dated, as Phillips,
#' Shi & Yu (2015) do together with a minimum duration. It is ignored when
#' \code{option = "svadf"}. See the section on differences from the paper.
#' @param ... Further arguments passed to methods.
#'
#' @section Differences from the paper:
#' Phillips, Shi & Yu (2015) date every period in which the statistic is above its
#' critical value for at least \code{log(n)} periods. The default first asks that
#' the overall statistic (GSADF or SADF) rejects the null hypothesis, and has no
#' minimum duration. A note says so the first time you call the function in an R
#' session. Use \code{require_rejection = FALSE, min_duration = psy_ds(n)} for the
#' rule of the paper. The date-by-date critical values hold the error rate at one date and
#' not over the whole sample, so some protection is needed: with neither rule, 39%
#' of random walks of 100 observations get at least one episode at the 5% level.
#' The default brings this to 5.0% and the rule of the paper to 4.8%. The
#' default finds more bubbles, 90% against 87% in the same simulation (3000
#' series, a root of 1.05 for 20 periods), because it keeps short episodes.
#'
#' The other settings agree with the paper: the 5% level, critical values from 2000
#' Monte Carlo replications at the length of the sample and, in
#' \code{\link{radf}}, no lags and a minimum window of
#' \code{0.01 + 1.8 / sqrt(n)} of the sample. The paper lets the minimum duration
#' depend on the frequency of the data, as \code{delta * log(n)}. Use
#' \code{min_duration = psy_ds(n, delta = )} for a value of \code{delta} other than 1.
#'
#' @return A list of class \code{ds_radf} with one table for each series that has
#' at least one episode. With a panel \code{cv} from \code{\link{radf_sb_cv}} there
#' is a single table named \code{"panel"}, which has no \code{Peak} or
#' \code{Signal} column. Each row of a table is one episode:
#'
#' \itemize{
#'  \item Start: the first date at which the statistic exceeds its critical value
#'  (for \code{"svadf"}, the origination threshold).
#'  \item Peak: the date at which the statistic reaches its highest value within
#'  the episode.
#'  \item End: the first date at which the statistic is back below its critical
#'  value (for \code{"svadf"}, the collapse date). For an episode that is still
#'  running at the end of the sample, it is the last date of the sample.
#'  \item Duration: the number of periods in the episode, from \code{Start} up to
#'  the period before \code{End}. An ongoing episode counts its last date too.
#'  \item Signal: the direction of the explosive move. It is \code{"positive"}
#'  when the series is higher at \code{Peak} than in the period just before
#'  \code{Start}, which is an explosive rise, and \code{"negative"} when it is
#'  lower, which is an explosive fall. The test statistic is the same for a series
#'  and its negative, so only \code{Signal} tells the two apart.
#'  \item Ongoing: \code{TRUE} when the episode is still running at the end of the
#'  sample.
#' }
#'
#' With \code{nonrejected = TRUE} each table also has a \code{Nonrejected} column,
#' which is \code{TRUE} for a series that does not reject the null hypothesis.
#' @details
#' \code{datestamp} also stores a matrix in the attribute \code{"dummy"}, with one
#' column for each series that was dated. It is 1 in the periods of the reported
#' episodes and 0 otherwise, so it follows \code{min_duration}, and it is
#' \code{NA} over the padded region of an uneven panel. You can use it as a dummy
#' variable for the occurrence of exuberance.
#'
#' @section Caveats:
#' \code{option = "svadf"}: `r lifecycle::badge("experimental")`
#' Sarkar & Wells (2026) is published, but the asymptotic theory it relies on
#' is in a companion paper (arXiv:2512.06823) that has not been peer reviewed,
#' which is a weaker standard of evidence than for every other source this
#' package implements. The function emits the same note as a message the first time you
#' call it with this option in an R session. It detects at most one origination and collapse pair per series, as
#' the procedure of the paper does, and it does not find every recurring episode as
#' \code{"gsadf"} and \code{"sadf"} do. The statistic, the two thresholds and the gap of
#' \code{log(n)} periods before the search for a collapse are those of the paper.
#'
#' The rule does not control the share of series that get an episode by chance.
#' With the default minimum duration of \code{log(n)} periods, 12% of random walks of
#' 100 observations and 22% of 300 observations get one. With
#' \code{min_duration = 0} the shares are 38% and 46%.
#'
#' With daily data the paper dates an origination only when the statistic stays above
#' its threshold for at least two calendar months, and a collapse only when it stays
#' below its threshold for one month. \code{min_duration} applies one length to
#' both, so the two rules together are not available.
#'
#' @references Phillips, P. C. B., Shi, S., & Yu, J. (2015). Testing for
#' Multiple Bubbles: Historical Episodes of Exuberance and Collapse in the
#' S&P 500. International Economic Review, 56(4), 1043-1078.
#' \doi{10.1111/iere.12132}
#' @references Sarkar, A., & Wells, M. T. (2026). Is there an AI bubble?
#' Robust date-stamping for periods of exuberance. Frontiers of Mathematical
#' Finance, 10, 1-42. \doi{10.3934/fmf.2026005}
#'
#' @export
datestamp <- function(object, cv = NULL, min_duration = NULL, ...) {
  UseMethod("datestamp")
}

#' @rdname datestamp
#' @inheritParams diagnostics.radf_obj
#' @importFrom rlang sym !! %||%
#' @importFrom dplyr filter pull
#' @importFrom purrr map map_lgl
#' @export
#'
#' @examples
#' rsim_data <- radf(sim_data)
#'
#' # SV-ADF asymmetric-threshold dating (no critical values needed)
#' datestamp(rsim_data, option = "svadf")
#'
#' \donttest{
#' # The default `cv` is fetched from the shared critical-value store
#' # (network on first use); pass `cv = radf_mc_cv(nrow(sim_data))` to stay offline
#' ds_data <- datestamp(rsim_data)
#' ds_data
#'
#' # Choose minimum window
#' datestamp(rsim_data, min_duration = psy_ds(nrow(sim_data)))
#'
#' autoplot(ds_data)
#' }
datestamp.radf_obj <- function(
  object,
  cv = NULL,
  min_duration = NULL,
  sig_lvl = 95,
  option = c("gsadf", "sadf", "svadf"),
  nonrejected = FALSE,
  require_rejection = TRUE,
  ...
) {
  option <- match.arg(option)
  stopifnot(isTRUE(require_rejection) || isFALSE(require_rejection))
  min_duration <- min_duration %||% if (option == "svadf") psy_ds(get_n(object)) else 0L
  assert_positive_int(min_duration, strictly = FALSE)

  if (option == "svadf") {
    return(datestamp_svadf(object, min_duration))
  }
  if (require_rejection) {
    departure_note(
      "datestamp",
      "Phillips, Shi & Yu (2015)",
      "It dates a series only if the overall test rejects, and by default sets no minimum duration.",
      "In our simulations this has the same false-dating rate as their rule and finds more bubbles.",
      "require_rejection = FALSE, min_duration = psy_ds(n)"
    )
  }

  # assert_class(object, "radf")
  cv <- cv %||% retrieve_crit(object)
  assert_class(cv, "radf_cv")
  assert_sig_lvl(sig_lvl)
  assert_match(object, cv)

  is_panel <- is_sb(cv)

  snames <- series_names(object)
  pos <- if (isTRUE(nonrejected) || !require_rejection) {
    if (is_panel) "panel" else snames
  } else {
    diagnostics_internal(object, cv, option = option, sig_lvl = sig_lvl)$positive # internal to make the check here
  }

  filter_option <- if (option == "gsadf") c("bsadf_panel", "bsadf") else c("bsadf_panel", "badf")
  ds_tbl <- augment_join(object, cv) %>%
    filter(sig == sig_lvl, stat %in% filter_option) %>% # either {bsadf, badf} or bsadf_panel
    mutate(ds_lgl = tstat >= crit) # same rule as diagnostics()

  ds_basic <- map(
    pos,
    ~ filter(ds_tbl, id == .x) %>%
      pull(ds_lgl) %>%
      which()
  )
  if (isTRUE(nonrejected)) {
    dg <- diagnostics(object, cv, option = option, sig_lvl = sig_lvl)$negative
    # a series that does not reject the null has no evidence of explosive
    # behaviour, so its crossings of the date-by-date critical value are not episodes
    if (require_rejection) ds_basic[pos %in% dg] <- list(integer(0))
  }
  # drop short runs before stamping, so the episode table and the dummy agree
  ds_basic <- map(ds_basic, drop_short_runs, min_duration)
  ds_stamp <- map(ds_basic, ~ stamp(.x) %>% as.matrix())

  if (!is_panel) {
    tstat <- map2(pos, ds_stamp, ~ filter(ds_tbl, id == .x) %>% pull(tstat))
    mat <- map(pos, ~ mat(object)[, .x])
    ds_stamp <- purrr::pmap(list(ds_stamp, tstat, mat, get_trunc(object)), add_peak)
  }

  # The dates come from the object, for a panel too. assert_match() has
  # checked that minw, n and (for a panel) lag agree, so the truncated indices
  # line up row for row. A panel cv built from undated data would otherwise
  # date the episodes by row number.
  idx <- index(object)
  idx_trunc <- index(object, trunc = TRUE)
  ds_stamp_index <- map(ds_stamp, stamp_to_index, idx_trunc, cv)
  ds_full <- purrr::map(ds_stamp_index, add_ongoing, idx, cv)

  if (isTRUE(nonrejected)) {
    ds_full <- map2(ds_full, pos %in% dg, ~ mutate(.x, Nonrejected = .y))
  }

  # nonrejected = TRUE keeps every series, with or without episodes
  min_reject <- map_lgl(ds_full, ~ nrow(.x) == 0 && !isTRUE(nonrejected))
  res <- ds_full[!min_reject]
  names(res) <- pos[!min_reject]
  if (length(res) == 0) {
    warning_glue(
      if (require_rejection) {
        "Argument 'min_duration' excludes all explosive periods"
      } else {
        "No series is above its critical values for {min_duration} periods or more"
      }
    )
  }

  # store to dummy {0, 1}
  idx <- index(object)
  reps <- if (is_panel) 1 else match(pos, series_names(object))
  dms <- list(seq_along(idx), if (is_panel) "panel" else snames[reps])
  dummy <- matrix(0, nrow = length(idx), ncol = length(pos), dimnames = dms)
  zadj <- get_minw(object) + get_lag(object)
  for (z in seq_along(pos)) {
    dummy[ds_basic[[z]] + zadj, z] <- 1
  }

  valid_range <- get_valid_range(object)
  if (!is_panel && !is.null(valid_range)) {
    for (z in seq_along(pos)) {
      nm <- pos[z]
      if (nm %in% colnames(valid_range)) {
        start <- valid_range["start", nm]
        end <- valid_range["end", nm]
        if (start > 1) {
          dummy[1:(start - 1), z] <- NA_real_
        }
        if (end < length(idx)) dummy[(end + 1):length(idx), z] <- NA_real_
      }
    }
  }

  structure(
    res,
    dummy = dummy,
    index = idx,
    series_names = snames,
    minw = get_minw(object),
    lag = get_lag(object),
    n = get_n(object),
    panel = is_panel,
    min_duration = min_duration,
    option = option,
    sig_lvl = sig_lvl,
    method = get_method(cv),
    valid_range = valid_range,
    # how far the statistic is above its critical value at each date, for
    # autoplot(<ds_radf>, style = "heatmap")
    exceedance = data.frame(
      index = ds_tbl$index,
      id = as.character(ds_tbl$id),
      gap = ds_tbl$tstat - ds_tbl$crit
    ),
    class = c("ds_radf", "list")
  )
}

# option = "svadf" ----------------------------------------------------------
#
# Sarkar & Wells (2026)'s asymmetric-threshold dating: unlike gsadf/sadf,
# origination and collapse compare `badf` against two DIFFERENT closed-form
# thresholds (their Remark 1), so it doesn't reduce to the shared
# `tstat > crit` boolean this function's cv-based branch is built around.
# Detects at most one origination/collapse pair per series, reusing
# stamp()/add_peak()/stamp_to_index()/add_ongoing() the same way the
# cv-based branch does so the two options return the same `ds_radf` shape.
datestamp_svadf <- function(object, min_duration) {
  message_once(svadf_caveat)

  snames <- series_names(object)
  pos <- snames
  x <- mat(object)
  trunc_n <- get_trunc(object)
  pointer <- nrow(x) - trunc_n
  ranges <- na_edges(x)

  no_episode <- matrix(
    numeric(0),
    nrow = 0,
    ncol = 3,
    dimnames = list(NULL, c("Start", "End", "Duration"))
  )
  ds_basic <- ds_stamp <- tstat <- vector("list", length(pos))
  for (j in seq_along(pos)) {
    # Row k of the statistic is the window that ends at observation trunc_n + k,
    # and tau counts the observations of its regression.
    first <- ranges["start", j]
    last <- ranges["end", j]
    n_j <- last - first + 1L
    tau <- trunc_n + seq_len(n_j - trunc_n) - 1L
    rows <- first - 1L + seq_along(tau)
    stat <- orig_thresh <- coll_thresh <- rep(NA_real_, pointer)
    stat[rows] <- svadf_stat(as.numeric(x[first:last, j]))[tau]
    orig_thresh[rows] <- svadf_threshold(tau, "origination")
    coll_thresh[rows] <- svadf_threshold(tau, "collapse")
    tstat[[j]] <- stat

    above_idx <- which(stat > orig_thresh)
    if (length(above_idx) == 0L) {
      ds_basic[[j]] <- integer(0)
      ds_stamp[[j]] <- no_episode
      next
    }
    runs <- stamp(above_idx)
    runs <- runs[runs$Duration >= min_duration, ]
    if (nrow(runs) == 0L) {
      ds_basic[[j]] <- integer(0)
      ds_stamp[[j]] <- no_episode
      next
    }
    start_row <- runs$Start[1]

    # the collapse search starts log(n) periods after the origination (eq. 13)
    below_idx <- which(stat < coll_thresh)
    below_idx <- below_idx[below_idx >= start_row + log(n_j)]
    # one past pointer when no collapse is found -- stamp_to_index() then
    # indexes out of bounds (NA), and add_ongoing() picks that up, exactly
    # how the gsadf/sadf branch marks an episode still running at n.
    end_row <- pointer + 1L
    if (length(below_idx) > 0L) {
      runs2 <- stamp(below_idx)
      runs2 <- runs2[runs2$Duration >= min_duration, ]
      if (nrow(runs2) > 0L) end_row <- runs2$Start[1]
    }

    ds_basic[[j]] <- start_row:(end_row - 1L)
    ds_stamp[[j]] <- matrix(
      c(start_row, end_row, end_row - start_row),
      nrow = 1,
      dimnames = list(NULL, c("Start", "End", "Duration"))
    )
  }

  mat_l <- map(pos, ~ x[, .x])
  ds_stamp <- purrr::pmap(list(ds_stamp, tstat, mat_l, trunc_n), add_peak)

  idx <- index(object)
  idx_trunc <- index(object, trunc = TRUE)
  ds_stamp_index <- map(ds_stamp, stamp_to_index, idx_trunc, object) # is_sb(object) is always FALSE
  ds_full <- purrr::map(ds_stamp_index, add_ongoing, idx, object) # get_n(object) works the same as get_n(cv)

  # min_duration is already enforced on both the origination and collapse
  # detection runs above; unlike gsadf/sadf, `Duration` here is the
  # origination-to-collapse span, a different quantity, so it is not
  # re-filtered by min_duration again.
  no_episode_idx <- map_lgl(ds_full, ~ nrow(.x) == 0)
  res <- ds_full[!no_episode_idx]
  names(res) <- pos[!no_episode_idx]

  dms <- list(seq_along(idx), snames)
  dummy <- matrix(0, nrow = length(idx), ncol = length(pos), dimnames = dms)
  for (z in seq_along(pos)) {
    dummy[ds_basic[[z]] + trunc_n, z] <- 1
  }

  valid_range <- get_valid_range(object)
  if (!is.null(valid_range)) {
    for (z in seq_along(pos)) {
      nm <- pos[z]
      if (nm %in% colnames(valid_range)) {
        start <- valid_range["start", nm]
        end <- valid_range["end", nm]
        if (start > 1) {
          dummy[1:(start - 1), z] <- NA_real_
        }
        if (end < length(idx)) dummy[(end + 1):length(idx), z] <- NA_real_
      }
    }
  }

  structure(
    res,
    dummy = dummy,
    index = idx,
    series_names = snames,
    minw = get_minw(object),
    lag = get_lag(object),
    n = get_n(object),
    panel = FALSE,
    min_duration = min_duration,
    option = "svadf",
    method = "SV-ADF (Sarkar & Wells 2026)",
    valid_range = valid_range,
    caveat = svadf_caveat,
    class = c("ds_radf", "list")
  )
}


stamp <- function(x) {
  if (length(x) == 0) {
    return(tibble("Start" = integer(0), "End" = numeric(0), "Duration" = numeric(0)))
  }
  start <- x[c(TRUE, diff(x) != 1)] # diff reduces length by 1
  end <- x[c(diff(x) != 1, TRUE)] + 1
  duration <- end - start
  tibble("Start" = start, "End" = end, "Duration" = duration)
}

# Keep only the indices that belong to runs of at least `min_duration`.
drop_short_runs <- function(x, min_duration) {
  if (length(x) == 0) {
    return(x)
  }
  runs <- stamp(x)
  keep <- runs$Duration >= min_duration
  as.integer(unlist(map2(runs$Start[keep], runs$End[keep] - 1, seq)))
}

stamp_to_index <- function(x, idx, cv) {
  if (is_sb(cv)) {
    if (is.null(x)) {
      return(data.frame(Start = idx[0], End = idx[0], Duration = numeric(0)))
    }

    data.frame(
      "Start" = idx[x[, "Start"]],
      "End" = idx[x[, "End"]],
      "Duration" = x[, "Duration"],
      row.names = NULL
    )
  } else {
    if (is.null(x)) {
      # typed like a non-empty table, so tidy() can bind it to the others
      return(data.frame(
        Start = idx[0],
        Peak = idx[0],
        End = idx[0],
        Duration = numeric(0),
        Signal = character(0)
      ))
    }

    data.frame(
      "Start" = idx[x[, "Start"]],
      "Peak" = idx[x[, "Peak"]],
      "End" = idx[x[, "End"]],
      "Duration" = x[, "Duration"],
      "Signal" = x[, "Signal"],
      row.names = NULL
    )
  }
}

# Signal compares the series at the peak with the last observation before the
# episode starts. Measuring from Start itself would compare Peak with itself
# in a one-period episode and always report "positive".
add_peak <- function(ds, tstat, mat, minw) {
  if (nrow(ds) == 0) {
    return(NULL)
  }
  start <- ds[, "Start"]
  end <- ds[, "End"]
  np <- length(start)
  signal <- peak <- numeric(np)
  for (i in seq_len(np)) {
    ival <- start[i]:(end[i] - 1)
    tstat_ival <- tstat[ival]
    peak[i] <- start[i] + which.max(tstat_ival) - 1
    base <- mat[minw + start[i] - 1]
    if (is.na(base)) {
      # the episode starts at the first valid observation of an uneven panel
      base <- mat[minw + start[i]]
    }
    diff_peak <- mat[minw + peak[i]] - base
    signal[i] <- ifelse(diff_peak >= 0, "positive", "negative")
  }
  data.frame(
    Start = start,
    Peak = peak,
    End = end,
    Duration = ds[, "Duration"],
    Signal = signal
  )
}

# Ongoing is only meaningful per series; for a panel cv the End column is
# NA-free by construction, so every episode comes back Ongoing = FALSE.
add_ongoing <- function(ds, idx, cv) {
  n <- get_n(cv)
  # an episode still running at the last observation has End out of bounds (NA)
  ongoing <- is.na(ds[, "End"])
  ds[ongoing, "End"] <- idx[n]
  data.frame(ds, Ongoing = ongoing)
}


#' @export
print.ds_radf <- function(x, ...) {
  if (length(x) == 0) {
    return(invisible(NULL))
  }
  cli::cat_line()
  cli::cat_rule(
    left = glue("Datestamp (min_duration = {get_min_dur(x)})"),
    right = get_method(x)
  )
  cli::cat_line()
  cat_caveat(x)
  print.listof(x)
}


#' Tidy a `ds_radf` object
#'
#' Summarizes information about `ds_radf` object.
#'
#' @param x An object of class `ds_radf`.
#' @param ... Further arguments passed to methods. Not used.
#'
#' @return A [tibble::tibble()] with one row for each dated episode and the
#'   columns `id`, `Start`, `Peak`, `End`, `Duration`, `Signal` and `Ongoing`.
#'   A panel result has no `Peak` or `Signal`. With no episodes the table has
#'   these columns and no rows.
#'
#' @importFrom tibble as_tibble
#' @importFrom dplyr bind_rows
#' @importFrom rlang !!!
#'
#' @examples
#' \donttest{
#' rsim_data <- radf(sim_data)
#' ds_data <- datestamp(rsim_data)
#'
#' # One row per detected explosive episode, across all series
#' tidy(ds_data)
#'
#' # Pass the table to ggplot2 if the default layout of autoplot() does not suit you
#' library(ggplot2)
#' tidy(ds_data) %>%
#'   ggplot(aes(y = id)) +
#'   geom_segment(aes(x = Start, xend = End, yend = id), linewidth = 3)
#' }
#'
#' @export
tidy.ds_radf <- function(x, ...) {
  fct_lvls <- if (attr(x, "panel")) "panel" else series_names(x)
  if (length(x) == 0) {
    # min_duration removed every episode: return the usual columns with no rows
    idx0 <- index(x)[0]
    ds <- tibble(
      id = factor(character(0), levels = fct_lvls),
      Start = idx0,
      Peak = idx0,
      End = idx0,
      Duration = numeric(0),
      Signal = character(0),
      Ongoing = logical(0)
    )
    if (attr(x, "panel")) {
      ds <- ds[setdiff(names(ds), c("Peak", "Signal"))]
    }
    return(ds)
  }
  ds <- bind_rows(!!!x, .id = "id") %>%
    as_tibble() %>%
    mutate(id = factor(id, levels = fct_lvls))
  ds
}
