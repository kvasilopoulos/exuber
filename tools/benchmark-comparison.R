# Speed comparison: exuber::radf() vs. every alternative benchmarked in
# Section 4 of Vasilopoulos, Pavlidis & Martinez-Garcia (2022, JSS) --
# MultipleBubbles (a pure-R GSADF port), psymonitor::PSY(), EViews'
# rtadf, MATLAB's PSY.m, and Stata's simulation.do -- plus exuber itself
# as it was benchmarked in the paper.
#
# Every "exuber (JSS paper)" and competitor number is read straight from
# the paper's own archived benchmark runs (exuber-paper/, read-only --
# that repo is the published paper and is not modified by this script).
# MultipleBubbles/psymonitor are O(T^2) pure-R double loops that already
# take minutes per run at n = 1000 on current hardware, and none of
# these archived numbers depend on the current exuber implementation, so
# none are re-simulated.
#
# The R-package trio (MultipleBubbles/psymonitor/exuber) is read from
# exuber-paper/performance-comparison.RData's `bench` object, NOT from
# the sibling exuber-paper/bench.Rds. Both hold the exact same 10
# microbenchmark blocks, but bench.Rds's list order does not match
# ascending sample size -- its element 2 is actually the n = 1000 block,
# with n = 200..900 shifted down one slot to fill positions 3..10 (cause
# unknown; bench.Rds's own provenance isn't shown in
# performance-comparison.R, it's just read as a pre-existing file).
# performance-comparison.RData's `bench`, by contrast, is saved directly
# inside the script's own loop (`bench[[i]] <- microbenchmark(...)` for
# `i in seq_along(sample_size)`), so its order is unambiguous. Every
# series is smooth and monotonic in that true order -- no anomaly at
# n = 200 or anywhere else. (The paper's own plotting script arrives at
# the same correct order a different way: arrange(exuber) before
# relabeling with sample_size happens to recover it, since exuber's
# timing is genuinely monotonic in n.)
#
# Only the "exuber 2.0.0" series is freshly simulated, against the
# current package version. Output is a long-format table (one row per
# software x sample size) in milliseconds, saved to
# tools/benchmark-comparison.rds and plotted by README.Rmd.
#
# The package must be installed (R CMD INSTALL of the v2.0.0 tag). Do not use
# devtools::load_all() here: it compiles without release optimisation flags
# and made exuber 2.0.0 look several times slower than it is.
#
# Run from the exuber/ package root, with the library that holds 2.0.0:
#   Rscript --no-init-file tools/benchmark-comparison.R <library>

lib <- commandArgs(TRUE)
if (length(lib)) {
  .libPaths(c(lib[1], .libPaths()))
}
stopifnot(packageVersion("exuber") == "2.0.0")
suppressMessages({
  library(microbenchmark)
  library(readxl)
  library(readr)
  library(purrr)
})

options(exuber.show_progress = FALSE)

minw <- 30L
sample_size <- seq(100, 1000, 100)
paper_dir <- "../exuber-paper"

# --- R packages, read verbatim from the paper's own microbenchmark run ----
# (from performance-comparison.RData, not bench.Rds -- see header comment)

paper_bench_env <- new.env()
load(file.path(paper_dir, "performance-comparison.RData"), envir = paper_bench_env)
paper_bench <- paper_bench_env$bench
stopifnot(length(paper_bench) == length(sample_size))

r_pkg_medians <- do.call(
  rbind,
  lapply(seq_along(paper_bench), function(i) {
    d <- as.data.frame(paper_bench[[i]])
    med <- tapply(d$time, d$expr, median) / 1e6 # ns -> ms
    data.frame(
      n = sample_size[i],
      software = c("MultipleBubbles", "psymonitor", "exuber 0.4.1 (JSS paper)"),
      time_ms = c(
        unname(med[grepl("mb_mod", names(med))]),
        unname(med[grepl("psymonitor", names(med))]),
        unname(med[grepl("^exuber", names(med))])
      )
    )
  })
)

# --- EViews / MATLAB / Stata, read verbatim from other-software/ ----------
# Each file is 100 replications (rows) x 10 sample sizes (columns,
# X1 = n=100 ... X10 = n=1000), elapsed seconds; median -> ms.

read_other_software_ms <- function(path, name, reader) {
  d <- reader(path)
  med_s <- map_dbl(d, median, na.rm = TRUE)
  data.frame(n = sample_size, software = name, time_ms = unname(med_s) * 1000)
}

eviews <- read_other_software_ms(
  file.path(paper_dir, "other-software/eviews/elapsed-eviews.xlsx"),
  "EViews (rtadf)",
  function(p) read_excel(p)
)
matlab <- read_other_software_ms(
  file.path(paper_dir, "other-software/matlab/elapsed-matlab3.txt"),
  "MATLAB (PSY)",
  function(p) read_csv(p, col_names = FALSE, show_col_types = FALSE)
)
stata <- read_other_software_ms(
  file.path(paper_dir, "other-software/stata/elapsed-stata.txt"),
  "Stata",
  function(p) read_csv(p, col_names = FALSE, show_col_types = FALSE)
)

# --- current column: exuber 2.0.0, freshly simulated -----------------------
# At small n the call itself is only ~1-3ms, so a single microbenchmark
# block is noisy relative to system scheduler jitter -- a run of
# times = 50 was observed to swing between ~1.5ms and ~3.7ms at n = 100
# across repeated attempts. Using times = 300 and taking the median of
# medians across 5 independent blocks damps that down substantially
# (each block already discards its own outliers via the median). From n = 400
# a call is long enough that 40 runs per block give a stable median.

exuber_medians <- do.call(
  rbind,
  lapply(sample_size, function(n) {
    set.seed(123)
    rw <- cumsum(rnorm(n))
    block_medians <- replicate(5, {
      median(
        microbenchmark(
          exuber::radf(rw, minw = minw, lag = 1),
          unit = "ms",
          times = if (n < 400) 300L else 40L
        )$time
      ) /
        1e6
    })
    t <- median(block_medians)
    message(sprintf(
      "n = %4d   exuber 2.0.0 = %7.3f ms  (5 blocks: %s)",
      n,
      t,
      paste(sprintf("%.3f", block_medians), collapse = ", ")
    ))
    data.frame(n = n, software = "exuber 2.0.0", time_ms = t)
  })
)

bench_tbl <- rbind(r_pkg_medians, eviews, matlab, stata, exuber_medians)
rownames(bench_tbl) <- NULL

saveRDS(bench_tbl, "tools/benchmark-comparison.rds")
print(bench_tbl, digits = 6)
