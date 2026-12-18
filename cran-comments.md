## Release summary

exuber 2.0.0 is a major release. It adds new tests, dating procedures and monitoring procedures, and it changes the default plots. It also replaces the bundled `radf_crit` critical-value dataset with a precomputed store that is fetched on first use and cached with `tools::R_user_dir()`, which is why the package now has `Depends: R (>= 4.0)`. `radf_wb_cv2()`, `radf_wb_distr2()` and `autoplot2()` are deprecated and keep forwarding aliases. NEWS.md has the full details.

## Test environments

* local Windows 11, R 4.6.1 (Rtools45), `devtools::check(cran = TRUE, remote = TRUE)` with `--as-cran --run-donttest`
* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel, release, oldrel-1)
* win-builder: R-devel and R-release
* R-hub: linux, windows (R-devel)

## R CMD check results

0 errors | 0 warnings | 1 note

win-builder (R-devel) reports "Possibly misspelled words in DESCRIPTION: heteroskedasticity". The word is spelled correctly. It is the standard econometric term for a variance that changes over time.

The local Windows run also reports "non-standard things in the check directory: 'NULL'". This is an empty directory that the check process itself creates on this machine, and it does not appear on GitHub Actions, R-hub or win-builder.

## Internet access

The default critical values are downloaded over HTTPS from the package's own store, as one small file for each sample size and lag. They are cached in `tools::R_user_dir("exuber", "cache")`, and a corrupt or missing cache entry is fetched again. When the store cannot be reached, the functions stop with a message that points to the offline alternatives (`radf_mc_cv()` and `radf_wb_cv()`). Across the examples (including `\donttest{}`), the tests and the vignettes, R CMD check downloads exactly one file, the table for n = 100 and lag 0 (1.3 KB).

## Reverse dependencies

There are no reverse dependencies.
