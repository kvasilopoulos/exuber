context("radf_kp")

test_that("radf_kp runs on sim_data and returns a standard radf_obj", {
  res <- radf_kp(dta)
  expect_s3_class(res, "radf_obj")
  expect_true(all(is.finite(res$adf)))
  expect_true(all(is.finite(res$gsadf)))
})

test_that("kernel_purge reduces to (approximately) the original series under
  constant volatility, since dividing by a near-constant sigma_hat and
  cumulating first differences approximately recovers the series' own path", {
  set.seed(11)
  y <- cumsum(rnorm(200))
  x <- exuber:::kernel_purge(y)
  # not identical (sigma_hat is estimated, not exactly 1), but should be
  # highly correlated with the (demeaned) original series' increments
  expect_gt(cor(diff(x), diff(y)[-1]), 0.9)
})

test_that("kernel_purge passes a user-supplied bandwidth through unchanged", {
  set.seed(3)
  y <- cumsum(rnorm(150))
  vol <- exuber:::kernel_spot_vol(y, h = 0.05)
  expect_equal(exuber:::kernel_purge(y, h = 0.05), cumsum(diff(y) / sqrt(vol$sigma2)))
  # the default is 0.1 * T^(-0.25), with T the number of first differences
  vol0 <- exuber:::kernel_spot_vol(y, h = 0.1 * 149^(-0.25))
  expect_equal(exuber:::kernel_purge(y), cumsum(diff(y) / sqrt(vol0$sigma2)))
})

test_that("radf_kp's null GSADF distribution is in the published ballpark
  (Harvey, Leybourne, Taylor & Zu 2024, Table I, T = 400, with-intercept
  PSY_sigma: 90/95/99% = 1.712/1.935/2.296) and close to exuber's own
  radf_mc_cv() at a comparable n, per Remark 3.2's claim that the two
  distributions coincide asymptotically", {
  skip_on_cran()

  set.seed(2)
  n <- 300
  gsadf_kp <- replicate(500, max(radf_kp(cumsum(rnorm(n)))$gsadf))
  kp_cv <- quantile(gsadf_kp, c(0.9, 0.95, 0.99))

  mc <- radf_mc_cv(n, seed = 2, nrep = 500)

  # Generous tolerance: radf_kp adds kernel-estimation noise on top of the
  # same finite-T Monte Carlo error that radf_mc_cv already has, so this is
  # necessarily a looser check than the closed-form STADF/SBZ ones.
  expect_equal(unname(kp_cv), unname(mc$gsadf_cv), tolerance = 0.3)

  published_T400 <- c(1.712, 1.935, 2.296)
  expect_equal(unname(kp_cv), published_T400, tolerance = 0.3)
})

test_that("radf_kp(intercept = FALSE) is the no-intercept DF of the paper on the
  raw purged series, window by window (brute force with lm())", {
  set.seed(5)
  y <- cumsum(rnorm(40))
  z <- c(0, exuber:::kernel_purge(y))
  tstat <- function(a, b) {
    xlag <- z[a:b]
    dx <- z[(a + 1):(b + 1)] - xlag
    unname(coef(summary(lm(dx ~ 0 + xlag)))[1, "t value"])
  }
  ends <- 8:(length(z) - 1)
  res <- radf_kp(y, minw = 8, intercept = FALSE)
  expect_s3_class(res, "radf_obj")
  expect_equal(attr(res, "n"), 40L)
  expect_equal(unname(res$badf[, 1]), sapply(ends, function(b) tstat(1, b)), tolerance = 1e-10)
  expect_equal(
    unname(res$bsadf[, 1]),
    sapply(ends, function(b) max(sapply(1:(b - 7), tstat, b = b))),
    tolerance = 1e-10
  )
  expect_error(radf_kp(y, intercept = NA))
})

test_that("radf_kp_cv() is radf_mc_cv() with an intercept and works in the
  pipeline without one", {
  expect_equal(
    radf_kp_cv(60, nrep = 50, seed = 1)$gsadf_cv,
    radf_mc_cv(60, nrep = 50, seed = 1)$gsadf_cv
  )
  y <- sim_psy1(100, seed = 1)
  res <- radf_kp(y, minw = 15, intercept = FALSE)
  cv <- radf_kp_cv(attr(res, "n"), minw = 15, nrep = 100, intercept = FALSE, seed = 1)
  expect_s3_class(cv, "radf_cv")
  expect_s3_class(summary(res, cv = cv), "sm_radf")
})

test_that("the weights of the union Monte Carlo reproduce kernel_spot_vol()", {
  set.seed(3)
  y <- cumsum(rnorm(61))
  for (k in c("gaussian", "uniform")) {
    for (h in c(0.1 * 60^(-0.25), 0.002)) {
      w <- exuber:::kp_weights(60L, k, h)
      expect_equal(
        drop(w %*% diff(y)[-1]^2),
        exuber:::kernel_spot_vol(y, kernel = k, h = h)$sigma2
      )
    }
  }
})

test_that("radf_kp_union() combines its two statistics as in Section 5", {
  y <- sim_psy1(80, seed = 2)
  u <- radf_kp_union(y, minw = 10, nrep = 50, seed = 1)
  expect_s3_class(u, "radf_kp_union_obj")
  expect_equal(u$psy, radf_kp(y, minw = 10)$gsadf, ignore_attr = TRUE)
  expect_equal(u$psy_star, radf_kp(y, minw = 10, intercept = FALSE)$gsadf, ignore_attr = TRUE)
  expect_equal(u$upsy, pmax(attr(u, "ratio") * u$psy, u$psy_star))
  expect_equal(attr(u, "ratio"), unname(u$psy_star_cv[2] / u$psy_cv[2]))
  expect_identical(u, radf_kp_union(y, minw = 10, nrep = 50, seed = 1))
})

test_that("radf_kp_union() reproduces Table I of the paper at T = 200", {
  skip_on_cran()
  u <- radf_kp_union(cumsum(rnorm(200)), minw = 20, nrep = 1000, seed = 42)
  expect_equal(unname(u$psy_cv), c(1.608, 1.789, 2.140), tolerance = 0.1)
  expect_equal(unname(u$psy_star_cv), c(3.226, 3.595, 4.330), tolerance = 0.1)
  expect_equal(unname(u$upsy_cv), c(3.468, 3.804, 4.589), tolerance = 0.1)
})
