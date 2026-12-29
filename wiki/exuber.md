---
title: exuber
type: project
status: active
created: 2026-11-29
updated: 2026-12-29
sources: []
tags: [project, tool]
verified_commit: c2e61ee088252c7cade1afce7753c96637e36ae9
files: [DESCRIPTION, R, src, tools/vendor-exubercore.sh, .github/workflows]
---
# exuber

R package on CRAN that tests for periods of explosive dynamics (bubbles) in time series and dates them, with recursive unit root tests for single series and panels.

## Stack
R with Rcpp and RcppArmadillo. The heavy recursions come from the C++ library exubercore, copied into `src/vendor/exubercore/` by `tools/vendor-exubercore.sh`. Packages come from `rv`, formatting from `air` and linting from `jarl`.

## Run and test
`devtools::load_all()`, `devtools::test()` (several minutes), `devtools::check()` and `devtools::document()`. Run one R process against the folder at a time, because they all compile in `src/`. CI runs the check, coverage, lint, HTML5 validation and the pkgdown site (`.github/workflows/`).

## Layout
The repo `CLAUDE.md` has the naming rules, the deprecation policy, the CRAN release steps and the workflow for adding a method.
- `R/` the `radf()` family, other tests, dating, monitoring and simulation. `exuber_functions()` lists the exported functions by family
- `vignettes/` one guide per topic
- `../docs/` in the umbrella repo: the method notes and the replication record

## Critical values
Default critical values are precomputed tables. `R/crit-bucket.R` downloads the one table needed for each sample size and lag from a public proxy and keeps it in the user cache. The tables and the proxy source live in the sibling `exubercrit` repo. When the store cannot supply a table (no network, n above 4000, lag above 4, or a missing combination), `retrieve_crit()` in `R/utils.R` simulates it with `radf_mc_cv()` at 2000 replications and a fixed seed, and keeps it for the session. It does not write it to the disk cache, which holds only tables from the store.

Related: [[projects/exubercore/exubercore]] is the C++ core and [[projects/pyexuber/pyexuber]] the Python version; [[projects/exuber-project/exuber-project]] is the umbrella repo. [[conventions]].
