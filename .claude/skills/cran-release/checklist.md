# exuber CRAN release checklist

Consolidated from `usethis::use_release_issue()` (usethis 3.2.1,
`release_checklist("2.0.0", on_cran = TRUE)`), the *R Packages* release
chapter (<https://r-pkgs.org/release.html>), the CRAN Repository Policy
(<https://cran.r-project.org/web/packages/policies.html>), Writing R
Extensions, and this repo's own `CLAUDE.md` "Release process (CRAN)".
Lives inside the `cran-release` skill (`.claude/` is `.Rbuildignore`d);
the skill's release mode runs it and updates the status column in place.

Status column: `[x]` done and verified this release, `[ ]` pending,
`[-]` not applicable, `[!]` needs a human decision.

## 1. Prepare (usethis / r-pkgs.org)

| # | Item | Status | Notes (2.0.0, second pass 2026-12-18; first pass 2026-09-14) |
|---|------|--------|---------------------------|
| 1.1 | `git pull`, with a clean tree in sync with `origin/master` | [x] | 2026-12-18: clean tree, in sync with `origin/main` at 4a53007 before the pass |
| 1.2 | Check [current CRAN check results](https://cran.r-project.org/web/checks/check_results_exuber.html) for the released version | [x] | 2026-12-18: 1.1.0 OK on all 13 flavours (page updated 2026-12-18 11:02 CET) |
| 1.3 | Advance deprecations (`lifecycle` "communicate" article) | [x] | `autoplot2()` newly `.Deprecated()` (shipped in 1.0.0), forwards to `autoplot(display = "series")`; `radf_wb_cv2()`/`radf_wb_distr2()` as before; no removals |
| 1.4 | Polish `NEWS.md` (tidyverse style: user-facing, grouped, top heading = release version) | [x] | 2026-12-18: regrouped by topic (intro first, plotting items out of "Other", `radf_tt()` dating fix into "Bug fixes"), `docs/` reference replaced by the website replication URL, US spelling; every change since 2026-09-14 has an entry |
| 1.5 | `urlchecker::url_check()` | [x] | 2026-12-18: "All URLs are correct" (26 + 4 URLs) |
| 1.6 | `devtools::build_readme()` | [-] | README.Rmd unchanged in this pass |
| 1.7 | `spelling::spell_check_package()` | [x] | 2026-12-18: 27 words flagged; en-GB `colour`/`centred`/`grey`/`labelled` changed to US spelling (Language: en-US), 23 names and terms added to `inst/WORDLIST`; now "No spelling errors found" |
| 1.8 | `devtools::check(remote = TRUE, manual = TRUE)` locally | [x] | see §4 (`manual = FALSE`, no LaTeX here) |
| 1.9 | `devtools::check_win_devel()` + `check_win_release()` | [x] | 2026-12-18, 19efce9: R-devel (2026-12-17 r91109) `Status: OK`, R 4.6.2 `Status: OK`, 0 NOTEs (mails 10:42/10:50 UTC, logs myW4HjkwC5Cl / PJDXG58GITqr) |
| 1.10 | R-hub CRAN platforms (`.github/workflows/rhub.yaml`, manual dispatch) | [ ] | 2026-12-18, 19efce9: run 50275782028 linux and windows R-devel `Status: OK`; its macos job hung in `setup-r` for 45 min and was cancelled; macos-only retry 50283083078 hung in the same step (R-hub infrastructure, not the package). GitHub Actions macOS (release) is green |
| 1.11 | Reverse dependencies: `revdepcheck::revdep_check()` | [-] | no reverse dependencies on CRAN (`tools::package_dependencies(reverse = TRUE, which = "all")`, 2026-12-18) |
| 1.12 | Update `cran-comments.md` with *this* run's environments and NOTEs | [!] | 2026-12-18: draft from this run, uncommitted; gate 2 (maintainer approves) |
| 1.13 | `git push`, CI green (R-CMD-check / test-coverage / pkgdown / html-5-check) | [x] | 2026-12-18: pushed 4a53007..19efce9; R-CMD-check 50275768718 green on all 5 jobs (macOS, Windows, Ubuntu devel/release/oldrel-1), test-coverage, pkgdown, lint, html-5-check green |
| 1.14 | Draft blog post | [-] | not part of this package's release practice |

## 2. Submit

| # | Item | Status | Notes |
|---|------|--------|-------|
| 2.1 | `usethis::use_version('major')`, from `1.1.0` to `2.0.0` | [x] | major: bundled `radf_crit` dataset removed, default `cv` now fetched from the store (needs network first use), `R >= 4.0` |
| 2.2 | `devtools::submit_cran()` (or upload at <https://cran.r-project.org/submit.html> with `cran-comments.md`) | [!] | not run, because the submission is the maintainer's decision |
| 2.3 | Approve the confirmation email | [ ] | |
| 2.4 | `CRAN-SUBMISSION` file is created by `submit_cran()`; already in `.Rbuildignore` | [x] | |

## 3. After acceptance

| # | Item | Status | Notes |
|---|------|--------|-------|
| 3.1 | `usethis::use_github_release()` (tag `v2.0.0`, notes from NEWS); confirm the tag is on GitHub at the `CRAN-SUBMISSION` commit, else tag and push it | [ ] | |
| 3.2 | `usethis::use_dev_version(push = TRUE)` → `2.0.0.9000`, NEWS heading back to `# exuber (development version)` | [x] | done 2026-12-22; until then `main` read 2.1.0 |
| 3.3 | Update `website/` critical-values/suite pages if they quote the CRAN version | [ ] | |

## 4. R CMD check gates (CRAN policy: no ERRORs/WARNINGs, no "significant" NOTEs)

Local: `devtools::check(cran = TRUE, remote = TRUE, manual = FALSE, env_vars = c(NOT_CRAN = "false"))`, R 4.6.1, Windows 11, Rtools45.

| # | Item | Status | Notes |
|---|------|--------|-------|
| 4.1 | 0 ERRORs, 0 WARNINGs | [x] | 2026-12-18 run 1 (tree at 9e89e98): 0 E, 0 W, 2 N (globals NOTE, fixed in 19efce9; local `NULL` dir). Run 2 on 19efce9 with an explicit `--run-donttest`: 0 E, 0 W, 2 N (local `NULL` dir; example timings, which that flag causes because every flagged example is wholly inside `\donttest{}`) |
| 4.2 | NOTEs explained in `cran-comments.md` | [x] | only the local `NULL` NOTE remains, explained in `cran-comments.md` |
| 4.3 | Examples each "no more than a few seconds"; none flagged > 5s | [x] | 2026-12-18: "checking examples ... OK", no timing NOTE. No example outside `\donttest{}` is flagged over 5 s; the longest donttest examples (`autoplot.radf_obj` 29 s, `radf_wb_ps_cv` 27 s, `radf_sign` 19 s) are wrapped |
| 4.4 | `--run-donttest` examples pass (CRAN incoming runs them) | [x] | 2026-12-18: "checking examples with --run-donttest ... [323s] OK" |
| 4.5 | Tests pass with `NOT_CRAN=false` (what CRAN runs) and `NOT_CRAN=true` (CI) | [x] | 2026-12-18: `devtools::test()` (NOT_CRAN=true): 1091 passed, 0 failed, 1 skipped (parallel seed test needs an installed exuber); check tests with NOT_CRAN=false OK [156 s] |
| 4.6 | No stray object files in the source tarball (`src/vendor/**/*.o`) | [x] | We added a `clean:` target to `src/Makevars{,.win}`, because `R CMD build` sweeps only the top-level `src/*.o` |
| 4.7 | No non-standard top-level files/hidden dirs in the tarball | [x] | 2026-12-18: also `^knowledge$` (symlink to the local vault) added to `.Rbuildignore` (fe52f0a) |
| 4.8 | "no visible binding for global variable" NOTE | [x] | 2026-12-18: the new plotting and `radf_tt()` code added 7 NSE names (`episode`, `from`, `gap`, `hi`, `lo`, `x`, `key_tt`); registered in `R/zzz.R` (19efce9) |
| 4.9 | Unstated test dependency (`pkgload`) | [x] | added to `Suggests` |

## 5. CRAN Repository Policy items (package-specific audit)

| # | Policy | Status | Notes |
|---|--------|--------|-------|
| 5.1 | Maintainer is a single person with a working email | [x] | `Authors@R`, `cre` = Kostas Vasilopoulos |
| 5.2 | `Authors@R` roles: `cph` for copyright holders | [!] | no `cph` role declared (same as every prior CRAN release; CRAN has accepted it). Optional: add `role = c("cre", "aut", "cph")` |
| 5.3 | License permits CRAN distribution (`GPL-3`) | [x] | |
| 5.4 | DOIs in `Description` as `<doi:...>`, references in Title Case, no "package" in Title | [x] | |
| 5.5 | Strong deps only from CRAN; Suggests used conditionally | [x] | `requireNamespace()` guards in place; `exuberdata`/`Additional_repositories` gone |
| 5.6 | No Depends/Imports on archived packages | [x] | all Imports on CRAN as of 2026-09-14 |
| 5.7 | Source tarball ≤ 10 MB; data + docs ≤ 5 MB | [x] | 2026-12-18: `exuber_2.0.0.tar.gz` is 0.75 MB (749,952 bytes); no object files, no `knowledge`/`wiki`/`.claude` |
| 5.8 | ≤ 2 threads/cores by default in examples/tests | [x] | no worker processes since 2.1.0; `exuber.ncores` (C++ threads) capped at 2 non-interactively and by `MC_CORES` |
| 5.9 | Writes only to `tempdir()` or `tools::R_user_dir()`; **`R_user_dir` use requires `R (>= 4.0)`** | [x] | crit cache at `R_user_dir("exuber", "cache")` (one ~2–20 KB `.bin.xz` per `(n, lag)` used); `Depends: R (>= 4.0)` raised from 3.2 |
| 5.10 | Cache contents "actively managed", size kept small | [x] | a corrupt file is refetched; `crit_cache_dir()` documents the location |
| 5.11 | Internet resources fail gracefully with an informative message, no check WARNING/ERROR | [!] | see §6. The default-`cv` fetch is the one open CRAN risk |
| 5.12 | HTTPS for downloads, adequate timeout | [x] | `https://exuber.up.railway.app/crit2/<lag>/<n>`; `download.file()` default timeout |
| 5.13 | No `.Internal()`, `:::` on other packages, `q()`/`exit()` in compiled code | [x] | `rg` audit clean |
| 5.14 | No global environment / options modification without restore | [x] | `.onLoad` only sets unset `exuber.*` options |
| 5.15 | No viewers/browsers launched from examples/tests | [x] | |
| 5.16 | Runs on ≥ 2 major platforms | [x] | CI: macOS, Windows, Ubuntu (release/devel/oldrel) |
| 5.17 | Submission cadence: no more than every 1–2 months; wait 48 h after publication before resubmitting | [x] | 1.1.0 is long-published |
| 5.18 | Breaking API change: notify affected maintainers 2 weeks ahead | [-] | no reverse dependencies |

## 6. Open decision: examples/tests that fetch critical values

`summary()`/`datestamp()`/`autoplot()` on a `radf_obj` with no explicit
`cv` fetch one table from the store on first use. Examples, vignettes and
tests exercise that path, so on a check machine without network access
they would ERROR. The `stop()` is informative, but it is still an ERROR, and the
policy asks for a graceful *message*. The check in §4 records which `(n, lag)`
tables were actually pulled: exactly one, `lag0-n100.bin.xz` (1.3 KB). The 2026-12-18 check, run with a fresh `R_USER_CACHE_DIR`, again pulled only `lag0-n100.bin.xz` (1344 bytes) across examples, `--run-donttest`, tests and vignettes. The
test suite itself passes `cv` everywhere and fetches nothing.

Options, cheapest first:

1. **Accept and disclose** in `cran-comments.md` (the check farm has
   network; many API-client packages ship this way). Zero code change.
2. **Ship the handful of tables the checks need as `inst/extdata/crit/`**
   and have `fetch_crit_bucket()` look there before the network. Keeps
   the "no bundled `radf_crit` object" decision, makes every example,
   vignette and test offline-safe. ~3 lines in `R/crit-bucket.R` plus one
   1.3 KB file.
3. **Guard** every network-dependent example/test with
   `\donttest{}` or `skip_if_offline()`. This gives the largest diff, and
   `--as-cran` runs `\donttest` anyway, so it helps only the tests.
