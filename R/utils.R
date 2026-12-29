`%NA%` <- function(x, y) {
  if (is.na(x)) {
    y
  } else {
    x
  }
}


`%NULL%` <- function(cond, x) {
  if (isTRUE(cond)) {
    x
  } else {
    NULL
  }
}

"%ni%" <- Negate("%in%")

# For simulation ----------------------------------------------------------

get_rng <- function(seed) {
  if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    runif(1)
  }
  if (is.null(seed)) {
    rng_state <- get(".Random.seed", envir = .GlobalEnv)
  } else {
    r_seed <- get(".Random.seed", envir = .GlobalEnv)
    rng_state <- structure(seed, kind = as.list(RNGkind()))
    on.exit(assign(".Random.seed", r_seed, envir = .GlobalEnv))
  }
  rng_state
}

get_global_rng <- function() {
  option_seed <- getOption("exuber.global_seed")
  if (!is.null(option_seed) && !is.na(option_seed)) {
    option_seed
  } else {
    NULL
  }
}

# A seed, local or global, is set by the outermost call only. A function that
# calls other simulations, such as sim_coexplosive(), would otherwise reset the
# generator to the global seed in each of them and draw the same numbers twice.
# The flag is cleared when the function that set the seed returns.
set_rng <- function(seed) {
  if (is.null(seed) && isTRUE(.pkgenv$seeded)) {
    return(get_rng(seed))
  }
  super <- seed %||% get_global_rng() # local supersedes global
  rng_state <- super %||% get_rng(seed)
  if (!is.null(super)) {
    set.seed(super)
    if (!isTRUE(.pkgenv$seeded)) {
      .pkgenv$seeded <- TRUE
      do.call(
        on.exit,
        list(quote(.pkgenv$seeded <- FALSE), add = TRUE),
        envir = parent.frame()
      )
    }
  }
  rng_state
}

get_rng_state <- function(seed) {
  seed %||%
    get_global_rng() %||%
    get_rng(seed)
}

# The simulation loops of radf_mc_cv(), radf_wb_cv(), radf_wb_ps_cv() and
# radf_sb_cv() run in exubercore with their own random-number streams. Their
# seed is drawn from R's generator after set_rng(), so set.seed() and the
# `seed` argument keep the results reproducible. Call it once per loop.
sim_seed <- function() {
  floor(stats::runif(1, 0, 2^31))
}

# Threads for those loops. The result does not depend on the number.
sim_threads <- function() {
  as.integer(getOption("exuber.ncores") %||% 1L)
}

# get crit data --------------------------------------------------------

retrieve_crit <- function(x) {
  nr <- NROW(index(x))
  lag <- get_lag(x) %||% 0

  memo <- .pkgenv$crit[[sprintf("lag%d-n%d", lag, nr)]]
  if (!is.null(memo)) {
    return(memo)
  }
  if (nr > 4000 || lag > 4) {
    return(simulate_crit(nr, lag, "the precomputed store covers only n <= 4000 and lag <= 4"))
  }
  cv <- tryCatch(fetch_crit_bucket(nr, lag = lag), error = function(e) e)
  if (inherits(cv, "error")) {
    return(simulate_crit(nr, lag, "the critical-value store cannot be reached"))
  }
  if (is.null(cv)) {
    return(simulate_crit(nr, lag, "the precomputed store has no table for them"))
  }
  message_once("Using precomputed critical values for `cv`.")
  cv
}

# The default `cv` when the store cannot supply it: the same Monte Carlo as
# the store (2000 replications, default minw), memoised for the session under
# the store's key. The fixed seed makes the default the same in every session,
# and the caller's random-number stream is restored afterwards.
simulate_crit <- function(n, lag, reason) {
  message_glue(
    "Simulating critical values for n = {n}, lag = {lag} with 2000 Monte Carlo ",
    "replications, because {reason}. At n = 2000 this takes about 4 minutes on ",
    "2 threads and 1 minute on 16, and the time grows with the square of n. The ",
    "option `exuber.ncores` sets the number of threads ({sim_threads()} now). ",
    "Pass `cv` to supply your own."
  )
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv)
  }
  on.exit(
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  )
  cv <- radf_mc_cv(n, nrep = 2000L, seed = 1L, lag = lag)
  .pkgenv$crit[[sprintf("lag%d-n%d", lag, n)]] <- cv
  cv
}


# tidy --------------------------------------------------------------------

array_to_list <- function(x, var) {
  itnames <- pluck(x, var) %>%
    dimnames() %>%
    pluck(3)
  iter <- length(itnames)

  out <- vector("list", length = iter)
  for (i in 1:iter) {
    out[[i]] <- pluck(x, var)[,, i]
  }
  out
}

#' @importFrom tibble add_column tibble
add_key <- function(x, attr_from, trunc = FALSE) {
  nkey <- get_trunc(attr_from)
  if (trunc) {
    key_tbl <- tibble(key = (nkey + 1):(nrow(x) + nkey))
    wkey <- add_column(x, key_tbl)
  } else {
    key_tbl <- tibble(key = seq_len(nrow(x)))
    wkey <- add_column(x, key_tbl)
  }
  wkey
}

na_pad_minw <- function(x, attr_from) {
  trunc <- get_trunc(attr_from)
  cx <- x[1:trunc, ]
  cx[1:trunc, ] <- NA
  bind_rows(cx, x)
}

add_index <- function(x, attr_from, trunc = FALSE) {
  idx <- index(attr_from, trunc = trunc)
  idx_tbl <- tibble(index = idx)
  add_column(x, idx_tbl)
}


# predicates --------------------------------------------------------------

#' @importFrom rlang %||%
is_mc <- function(y) {
  inherits(y, "mc_cv")
}

is_wb <- function(y) {
  get_method(y) %||% FALSE == "Wild Bootstrap"
}

is_sb <- function(y) {
  startsWith(get_method(y) %||% "", "Sieve Bootstrap")
}
