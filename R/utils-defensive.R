# defensive programming ---------------------------------------------------

warning_glue <- function(..., .sep = "", .envir = parent.frame(), call. = FALSE, .domain = NULL) {
  warning(
    glue(..., .sep = .sep, .envir = .envir),
    call. = call.,
    domain = .domain
  )
}

stop_glue <- function(..., .sep = "", .envir = parent.frame(), call. = FALSE, .domain = NULL) {
  stop(
    glue(..., .sep = .sep, .envir = .envir),
    call. = call.,
    domain = .domain
  )
}

message_glue <- function(..., .sep = "", .envir = parent.frame(), call. = FALSE, .domain = NULL) {
  message(
    glue(..., .sep = .sep, .envir = .envir),
    domain = .domain
  )
}

# Notices that do not depend on the data (caveats, "using precomputed ...")
# are shown once per R session, so loops and simulations print them once.
# The text is the key: a different message is still shown.
message_once <- function(..., .sep = "", .envir = parent.frame(), .domain = NULL) {
  msg <- glue(..., .sep = .sep, .envir = .envir)
  if (isTRUE(.pkgenv$shown[[msg]])) {
    return(invisible())
  }
  .pkgenv$shown[[msg]] <- TRUE
  message(msg, domain = .domain)
}

# A default that departs from the paper is measured, justified in the help
# page and announced once per session. `how` is the call that gives the paper's
# version, which prints no note.
departure_note <- function(fun, paper, what, why, how) {
  message_once(
    "Note: `{fun}()` departs from {paper}. {what} {why} ",
    "Use `{how}` for the published version, and see `?{fun}`."
  )
}

# asserts ------ ------------------------------------------------------

assert_positive_int <- function(arg, strictly = TRUE, greater_than = NULL) {
  level <- deparse(substitute(arg))
  if (strictly) {
    if (arg != trunc(arg) || arg <= 0) {
      stop(sprintf("Argument '%s' should be a positive integer", level), call. = FALSE)
    }
  } else {
    if (arg != trunc(arg) || arg < 0L) {
      stop(sprintf("Argument '%s' should be a non-negative integer", level), call. = FALSE)
    }
  }
  if (!is.null(greater_than)) {
    if (arg <= greater_than) {
      stop(
        sprintf(
          "Argument '%s' should be greater than '%d'",
          level,
          greater_than
        ),
        call. = FALSE
      )
    }
  }
}

# Package-wide significance-level convention: `sig_lvl` is on the 0-100 scale
# (95 = a 5% test / 95% confidence), as in datestamp()/autoplot(). `choices`
# restricts to a tabulated set; NULL allows any value strictly inside (0, 100).
assert_sig_lvl <- function(sig_lvl, choices = c(90, 95, 99)) {
  if (length(sig_lvl) != 1L || !is.numeric(sig_lvl)) {
    stop_glue("Argument 'sig_lvl' should be a single number on the 0-100 scale")
  }
  if (is.null(choices)) {
    if (sig_lvl < 50 || sig_lvl >= 100) {
      stop_glue(
        "Argument 'sig_lvl' is on the 0-100 scale (e.g. 95, not 0.95) and should be in [50, 100)"
      )
    }
  } else if (!any(abs(sig_lvl - choices) < 1e-8)) {
    stop_glue("Argument 'sig_lvl' should be one of {paste(choices, collapse = ', ')}")
  }
  invisible(sig_lvl)
}

# Shared by every monitor: `r_star` is a fraction of the sample (< 1) or an
# observation count (>= 1); returns the training-window length T*, which
# must be at least `min_len` and leave at least one monitoring observation.
training_window <- function(r_star, n, min_len = 3L) {
  T_star <- if (r_star < 1) round(r_star * n) else as.integer(r_star)
  if (T_star < min_len) {
    stop_glue("Training window ('r_star') is too short: needs at least {min_len} observations.")
  }
  if (T_star >= n) {
    stop_glue("Training window ('r_star') must leave at least one monitoring observation.")
  }
  T_star
}

assert_between <- function(x, arg1, arg2) {
  xname <- enexpr(x)
  if (!dplyr::between(x, arg1, arg2)) {
    stop_glue("Argument '{xname}' should be a be between '{arg1}' and '{arg2}'")
  }
}

# A kernel spot variance is 0 where the series does not move over a whole
# kernel window, for example a run of unchanged prices. The volatility-robust
# statistics divide by its square root, and the NaN or Inf that follows would
# corrupt every later value without an error.
assert_spot_vol <- function(sigma2) {
  n_zero <- sum(sigma2 <= 0, na.rm = TRUE)
  if (n_zero > 0L) {
    stop_glue(
      "The kernel estimate of the variance is 0 at {n_zero} points, because the ",
      "series does not change over a whole kernel window (a run of repeated ",
      "values). The statistic would divide by zero. Use a wider bandwidth or ",
      "the Gaussian kernel, or remove the repeated values."
    )
  }
  invisible(sigma2)
}

#'@importFrom rlang enexpr
assert_class <- function(x, klass) {
  quas <- enexpr(x)
  if (!inherits(x, klass)) {
    stop_glue("Argument '{quas}' should be of class '{klass}'")
  }
}

assert_na <- function(x) {
  if (anyNA(x)) {
    stop_glue("rls estimation cannot handle NA")
  }
}

# Per-column [start, end] row range of non-NA data, allowing NA only as a
# contiguous run at the beginning and/or end of a column (an uneven/
# unbalanced panel where series enter/exit the sample at different times).
# Errors on an interior NA -- a genuine gap this package doesn't interpolate
# or skip over. Returns a 2 x ncol(x) matrix (rows "start", "end").
na_edges <- function(x) {
  out <- vapply(
    seq_len(ncol(x)),
    function(i) {
      col <- x[, i]
      valid <- unname(which(!is.na(col))) # names would otherwise leak into the start/end rownames
      if (length(valid) == 0) {
        stop_glue("series '{colnames(x)[i]}' is entirely NA")
      }
      start <- valid[1L]
      end <- valid[length(valid)]
      if (anyNA(col[start:end])) {
        stop_glue(
          "series '{colnames(x)[i]}' has an interior NA; NA values are only ",
          "supported as leading/trailing padding (an uneven panel)"
        )
      }
      c(start = start, end = end)
    },
    numeric(2)
  )
  colnames(out) <- colnames(x)
  out
}

# quantile(), but NA/NaN inputs (e.g. a zero-run in the data causing
# division by zero in the underlying statistic) are dropped instead of
# propagating to a NA critical value -- with a warning naming how many
# replicates were lost, so a degenerate simulation stays visible instead of
# silently returning a critical value estimated from a handful of survivors.
quantile_narm <- function(x, probs, ...) {
  n_bad <- sum(is.na(x))
  if (n_bad > 0) {
    warning_glue(
      "{n_bad} of {length(x)} replicate(s) produced NA/NaN and were dropped ",
      "before computing the critical value; treat the result with caution ",
      "if this is a large share of replicates."
    )
  }
  stats::quantile(x, probs = probs, na.rm = TRUE, ...)
}


# Model matching ----------------------------------------------------------

assert_n <- function(x) {
  if (!is_n(x)) {
    # case of providiing data in 'n'
    stop_glue("Argument 'n' should be a positive integer")
  }
}

assert_match <- function(x, y, panel = FALSE) {
  attr_x <- attributes(x)
  attr_y <- attributes(y)
  if (attr_x$minw != attr_y$minw) {
    stop_glue("minimum window does not match")
  }
  if (attr_x$n != attr_y$n) {
    stop_glue("sample size does not match")
  }
  # The wild bootstrap of Harvey et al. (2016) records no lag: its bootstrap
  # statistics have none, and the paper pairs them with a lagged statistic.
  lag_x <- attr_x$lag %||% 0
  lag_y <- attr_y$lag
  if (!is.null(lag_y) && lag_x != lag_y) {
    if (is_sb(y)) {
      stop_glue("lag value does not match")
    }
    warning_glue(
      "The critical values were simulated with lag {lag_y} and the statistics ",
      "use lag {lag_x}, so the test does not have its nominal size. Simulate ",
      "the critical values with lag {lag_x}."
    )
  }
}

# assert_model <- function(x, y) {
#   assert_class(x, "obj") # is this necessay since s3
#   assert_class(y, "cv")
#   assert_match(x, y)
# }

# predicates --------------------------------------------------------------

#' @importFrom rlang is_bare_numeric
is_n <- function(x) {
  is_scalar_atomic(x) && is_bare_numeric(x) && x == trunc(x) && x > 0
}
