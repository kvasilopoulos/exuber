.pkgenv <- new.env(parent = emptyenv())
.pkgenv$crit <- list() # per-session cache of parsed critical-value tables
.pkgenv$shown <- list() # notices already shown by message_once()

.onLoad <- function(libname, pkgname) {
  op <- options()

  mc_cores <- Sys.getenv("MC_CORES") # caps exuber.ncores; CRAN sets it to 2
  sys_cores <- if (interactive()) parallel::detectCores() - 1 else 2
  # not possible to use more than system cores
  ncores <- if (mc_cores == "") sys_cores else min(as.numeric(mc_cores), sys_cores)

  op.exuber <- list(
    exuber.show_progress = TRUE,
    exuber.parallel = interactive(), # workers cost seconds to start; opt in from scripts
    exuber.ncores = ncores,
    exuber.global_seed = NA
  )
  toset <- !(names(op.exuber) %in% names(op))
  if (any(toset)) {
    options(op.exuber[toset])
  }

  invisible(NULL)
}

.onUnload <- function(libpath) {
  if (!is.null(.pkgenv$cluster)) parallel::stopCluster(.pkgenv$cluster)
}

# Set Global Variables to avoid NOTES in cmdchecks
if (getRversion() >= "2.15.1") {
  utils::globalVariables(
    c(
      "adf",
      "sadf",
      "gsadf",
      "badf",
      "bsadf",
      "bsadf_panel",
      "gsadf_panel",
      "Distribution",
      ".",
      "crit",
      "top",
      "i",
      "id",
      "name",
      "sig",
      "key",
      "tstat",
      "value",
      "value_x",
      "value_y",
      "stat",
      "pval",
      "panel",
      "End",
      "Duration",
      "ds_lgl",
      "rev_badf",
      "rev_bsadf",
      "rev_bsadf_panel",
      "tstat_crit",
      "data",
      "Signal",
      "Ongoing",
      "Start",
      "Peak",
      "reject",
      # autoplot()/tidy() column names used via NSE in the newer methods
      "at",
      "label",
      "series",
      "xmin",
      "xmax",
      "mid",
      "r",
      "delta2",
      "origination",
      "collapse",
      "recovery",
      "rho",
      "rho_lower",
      "rho_upper",
      # autoplot() episode bands, highlights and datestamp styles; radf_tt() join key
      "episode",
      "from",
      "gap",
      "hi",
      "lo",
      "x",
      "key_tt"
    )
  )
}

# citation ----------------------------------------------------------------

# .onAttach <-
#   function(libname, pkgname) {
#     packageStartupMessage("\nPlease cite as:\n",
#                           " Vasilopoulos, Pavlidis and Spavound (2018): exuber\n",
#                           " R package version 0.1.0. https://CRAN.R-project.org/package=exuber \n")
#   }
