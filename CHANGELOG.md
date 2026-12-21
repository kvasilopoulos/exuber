# Changelog

Open work on exuber. Released changes are in NEWS.md. The Paper fidelity tasks come from the fidelity audit of 2026-12-21: each method gets the paper's algorithm, with options that improve on it.

## Planned

### Paper fidelity
- [ ] #1 [P1 sb review] 2026-12-21 radf_sb_cv: add center and intercept options (centering flag in exubercore sim.cpp) and fix the sieve order, embed(dy, lag + 2) fits lag+1 where Appendix B fits k. Default waits on the owner's rule for badly sized paper versions (variant A vs Appendix B).
- [ ] #2 [P2 wb] 2026-12-21 radf_wb_ps_cv: intercept option in the bootstrap DGP; PS 2020 eq. 19 generates without one, Chen-Phillips-Shi 2023 eq. 6.1 with one.
- [ ] #3 [P2 wb] 2026-12-21 radf_wb_cv: full Hafner (2020) bootstrap (AR(p) with intercept, skewed multiplier on residuals) as a method option; dist_skew only swaps the multiplier in HLST's w * dy.
- [ ] #4 [P2 lbi research] 2026-12-21 lbi_test: weighted (c_bar) mean-adjusted LBI of Breitung-Diegel eq. 12 and 14; the paper's N(0,1) is far too conservative after demeaning (size 0.000-0.018 in our sim), so it needs calibrated critical values or another standardisation.
- [ ] #5 [P2 lbi review] 2026-12-21 monitor_lbi: default c_bar = 2 as the authors recommend, and demean = "recursive" for a trend (BD Section 4.1); NEWS entry for the default change.
- [ ] #6 [P2 cusum] 2026-12-21 monitor_cusum: drift = TRUE with recursive residuals and the finite-sample constants of Homm-Breitung Table 8(ii).
- [ ] #7 [P2 kp] 2026-12-21 radf_kp: PSY*sigma with intercept as in HLTZ 2024, and the union test.
- [ ] #8 [P2 ssu] 2026-12-21 ssu_test and cusum_test: estimate sigma^2 from demeaned differences and use the full window count, then revalidate (ssu size 0.088 at 5%).
- [ ] #9 [P2 datestamp] 2026-12-21 datestamp: document the GSADF gate as a departure from PSY 2015 and add an optional gate argument (default stays gated).
- [ ] #10 [P3 tt] 2026-12-21 radf_tt: leave-one-out cross-validated bandwidth as the default (paper's h in [T^-0.5, T^-0.3]) and lags p > 0.
- [ ] #11 [P3 sign] 2026-12-21 radf_sign: union test and the Section 6 dating procedure.
- [ ] #12 [P3 common] 2026-12-21 radf_common: the paper's factor bootstrap (Chen-Phillips-Shi 2023 Section 6, eq. 6.1, BIC lags up to 4) as a critical-value option.
- [ ] #13 [P3 quantile] 2026-12-21 monitor_quantile(boundary = "bootstrap"): per_date option that recomputes the boundary at every monitoring date (Wu-Shi-Wu Section 4.2).
- [ ] #14 [P3 recovery] 2026-12-21 radf_recovery: sequential extension of eq. 10-11.
- [ ] #15 [P3 rootstamp] 2026-12-21 rootstamp: Phillips-Magdalinos eq. 26 interval (needs an estimate of alpha).
- [ ] #16 [P3 contagion] 2026-12-21 contagion_reg: automatic delay search.
- [ ] #17 [P2 parity] 2026-12-21 pyexuber: port each Paper fidelity option as it lands in exuber, and update docs/parity.md.

