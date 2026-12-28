context("radf_sb_cv")

test_that("radf_sb_cv(type = 'fixed') (the pre-existing default) still runs
  and matches passing `lag` directly, unaffected by the new type/max_lag
  arguments", {
  set.seed(5)
  y <- cumsum(rnorm(80))
  a <- radf_sb_cv(y, lag = 1, nboot = 50, seed = 9)
  b <- radf_sb_cv(y, lag = 1, type = "fixed", nboot = 50, seed = 9)
  expect_equal(a$gsadf_panel_cv, b$gsadf_panel_cv)
})

test_that("radf_sb_cv(type = 'aic'/'bic') selects a lag via lag_select()
  (Pedersen & Schütte 2020's fix for size distortion under a fixed lag)
  instead of using the `lag` argument, and returns a usable radf_cv object", {
  set.seed(6)
  # AR(2)-autocorrelated innovations, so a lag > 0 should actually get picked
  n <- 150
  e <- arima.sim(list(ar = c(0.4, 0.2)), n = n)
  y <- cumsum(as.numeric(e))

  sb_bic <- radf_sb_cv(y, type = "bic", max_lag = 4, nboot = 50, seed = 9)
  expect_s3_class(sb_bic, "radf_cv")
  expect_true(attr(sb_bic, "lag") >= 0)

  sb_aic <- radf_sb_cv(y, type = "aic", max_lag = 4, nboot = 50, seed = 9)
  expect_s3_class(sb_aic, "radf_cv")
})

test_that("radf_sb_cv(type = 'bic') mostly selects a small lag on
  white-noise-differenced data (a random walk in levels), since there's no
  real autocorrelation to pick up -- checked via the modal choice across
  several independent draws rather than asserting exactly 0 on one draw,
  since BIC can pick a nonzero lag by chance in any single finite sample", {
  skip_on_cran()
  lags <- vapply(
    1:8,
    function(s) {
      set.seed(s)
      y <- cumsum(rnorm(100))
      attr(radf_sb_cv(y, type = "bic", max_lag = 6, nboot = 20, seed = 9), "lag")
    },
    integer(1)
  )
  expect_equal(as.integer(names(sort(table(lags), decreasing = TRUE))[1]), 0L)
})

test_that("the bootstrap panel BSADF is the cross-sectional mean of the series' BSADF paths", {
  # Regression test: the bootstrap loop used to overwrite the per-series
  # BSADF instead of summing it, returning (last series' BSADF) / nc. A
  # panel of identical copies shares one bootstrap path per replication
  # (same resampling index for every series), so its panel distribution
  # must equal the single-series one exactly; the bug divided it by nc.
  set.seed(5)
  y <- cumsum(rnorm(80))
  single <- radf_sb_distr(y, nboot = 30, seed = 9)
  triple <- radf_sb_distr(cbind(a = y, b = y, c = y), nboot = 30, seed = 9)
  expect_equal(as.numeric(triple), as.numeric(single))
  cv1 <- radf_sb_cv(y, nboot = 30, seed = 9)
  cv3 <- radf_sb_cv(cbind(a = y, b = y, c = y), nboot = 30, seed = 9)
  expect_equal(cv3$gsadf_panel_cv, cv1$gsadf_panel_cv)
  expect_equal(cv3$bsadf_panel_cv, cv1$bsadf_panel_cv)
})

test_that("bsadf_panel_cv has the full (nr - minw - lag) rows for lag > 0", {
  # Regression test: initmat[j, lag:1] was one column short of the lag + 1
  # values dy_boot needs prepended (R's index-0 drop rule made this
  # accidentally correct only at lag = 0), silently truncating
  # bsadf_panel_cv/gsadf_panel_cv for any lag >= 1 -- including whenever
  # type = "aic"/"bic" selects a nonzero lag, the realistic common case.
  set.seed(42)
  y <- cumsum(rnorm(80))
  minw <- psy_minw(80)
  pointer <- 80 - minw

  for (lag in 0:2) {
    sb <- radf_sb_cv(y, minw = minw, lag = lag, nboot = 50, seed = 1)
    expect_equal(nrow(sb$bsadf_panel_cv), pointer - lag)
  }
})

test_that("the panel sieve-bootstrap test is correctly sized under H0", {
  skip_on_cran()
  set.seed(4)
  n <- 100
  nc <- 5
  rej <- replicate(100, {
    p <- replicate(nc, cumsum(rnorm(n)))
    radf(p)$gsadf_panel > radf_sb_cv(p, nboot = 99)$gsadf_panel_cv["95%"]
  })
  expect_lt(mean(rej), 0.12) # nominal 5%; the buggy version gave 0% for nc = 10 and 8% for nc = 2
  expect_gt(mean(rej), 0.005)
})

test_that("sieve-bootstrap cv with lag > 0 lines up with radf() (no stale +2 offset)", {
  r <- radf(sim_data, lag = 1)
  sb <- radf_sb_cv(sim_data, lag = 1, nboot = 20, seed = 9)
  n <- nrow(sim_data)
  expect_equal(NROW(sb$bsadf_panel_cv), n - attr(sb, "minw") - 1)
  expect_length(index(sb, trunc = TRUE), NROW(sb$bsadf_panel_cv))
  expect_equal(nrow(augment(sb)), 3 * NROW(sb$bsadf_panel_cv))
  expect_error(augment_join(r, sb), NA)
  expect_error(datestamp(r, sb), NA)
  expect_s3_class(autoplot(r, sb), "ggplot")
})

test_that("extra_lag = 0, center = FALSE is Appendix B of Pavlidis et al. (2016)", {
  # sieve of order `lag`, residuals not centered, written out in R
  set.seed(3)
  y <- cumsum(0.1 + rnorm(80))
  paper <- radf_sb_distr(y, lag = 1, nboot = 1000, seed = 1, extra_lag = 0, center = FALSE)
  dy <- diff(y)
  fit <- lm(dy[-1] ~ dy[-79])
  a <- coef(fit)[[1]]
  b <- coef(fit)[[2]]
  set.seed(2)
  boot <- replicate(1000, {
    e <- a + sample(resid(fit), replace = TRUE)
    cumsum(c(y[1], dy[1], stats::filter(e, b, "recursive", init = dy[1])))
  })
  own <- radf(boot, lag = 1)$gsadf
  expect_gt(suppressWarnings(stats::ks.test(as.numeric(paper), own)$p.value), 0.01)

  cv <- radf_sb_cv(y, lag = 1, nboot = 50, seed = 1, extra_lag = 0, center = FALSE)
  expect_error(summary(radf(y, lag = 1), cv = cv), NA)
  expect_error(radf_sb_cv(y, extra_lag = -1), "non-negative integer")
  expect_error(radf_sb_cv(y, center = NA), "center")
})

test_that("the departure from the paper is noted once per session", {
  reset_message_once()
  y <- sim_data[, 1]
  expect_message(radf_sb_cv(y, nboot = 10), "departs from Pavlidis")
  expect_no_message(radf_sb_cv(y, nboot = 10))
  reset_message_once()
  expect_no_message(radf_sb_cv(y, nboot = 10, extra_lag = 0, center = FALSE))
})

test_that("the bootstrap DGP keeps the drift of the data", {
  # Regression test for 2.0.0, which left the estimated intercept out of the
  # bootstrap DGP. A drift raises the panel GSADF of the data, so the bootstrap
  # paths must carry it too; without it the test rejected 69% of drifting
  # random walk panels at the 5% level (5 series, drift 0.2, n = 100).
  set.seed(5)
  y <- apply(matrix(rnorm(80 * 3), 80, 3), 2, cumsum)
  plain <- radf_sb_distr(y, nboot = 50, seed = 9)
  drifted <- radf_sb_distr(y + 5 * seq_len(80), nboot = 50, seed = 9)
  expect_gt(stats::median(drifted) - stats::median(plain), 1)

  # intercept = FALSE leaves the drift out, as Pedersen & Schütte (2020) do
  y2 <- y + 0.5 * seq_len(80)
  with_drift <- radf_sb_distr(y2, nboot = 200, seed = 9)
  without <- radf_sb_distr(y2, nboot = 200, seed = 9, intercept = FALSE)
  expect_gt(stats::median(with_drift) - stats::median(without), 0.3)
  expect_error(radf_sb_cv(y, intercept = NA), "intercept")
})
