context("monitor_cusum")

test_that("cusum_stat_path() matches an independent brute-force loop
  recomputation of Homm & Breitung's eq. 26-29", {
  set.seed(1)
  n <- 80
  T_star <- 40
  y <- cumsum(rnorm(n))
  b_alpha <- 4.6
  res <- exuber:::cusum_stat_path(y, T_star, b_alpha)

  S_brute <- numeric(n - T_star)
  bnd_brute <- numeric(n - T_star)
  for (k in seq_len(n - T_star)) {
    t <- T_star + k
    dy <- diff(y[1:t])
    sigma2_t <- sum(dy^2) / (t - 1)
    S_brute[k] <- (y[t] - y[T_star]) / sqrt(sigma2_t)
    c_t <- sqrt(b_alpha + log(t / T_star))
    bnd_brute[k] <- c_t * sqrt(t)
  }
  expect_equal(res$S, S_brute, tolerance = 1e-10)
  expect_equal(res$boundary, bnd_brute, tolerance = 1e-10)
})

test_that("monitor_cusum runs end to end and returns a well-formed object", {
  set.seed(1)
  y <- cumsum(rnorm(100))
  out <- monitor_cusum(y, r_star = 0.5)
  expect_s3_class(out, "monitor_cusum_obj")
  expect_equal(out$T_star, 50)
  expect_output(print(out), "monitor_cusum")
})

test_that("an alarm, when raised, always falls strictly after T_star", {
  skip_on_cran()
  run_once <- function(seed) {
    set.seed(seed)
    n1 <- 75
    n2 <- 40
    normal_part <- cumsum(rnorm(n1))
    expl_part <- normal_part[n1] * 1.05^(1:n2) + cumsum(rnorm(n2, sd = 0.3))
    y <- c(normal_part, expl_part)
    out <- monitor_cusum(y, r_star = n1 / length(y))
    alarm <- unname(out$alarm)
    if (is.na(alarm)) NA else alarm > out$T_star
  }
  results <- sapply(1:10, run_once)
  expect_true(all(na.omit(results)))
})

test_that("empirical cumulative false-alarm rate under H0 stays well within
  Homm & Breitung's own conservative asymptotic bound -- their eq. 28 is
  an upper bound (via Chu, Stinchcombe & White 1996), not an exact size,
  so a rate comfortably below the nominal level is expected, not just
  tolerated", {
  skip_on_cran()
  run_null <- function(seed) {
    set.seed(seed)
    y <- cumsum(rnorm(150))
    out <- monitor_cusum(y, r_star = 0.5, b_alpha = 4.6)
    !is.na(out$alarm)
  }
  rate <- mean(sapply(1:60, run_null))
  expect_lt(rate, 0.15)
})

test_that("monitor_cusum detects at least some genuine post-training bubbles,
  with a positive alarm delay -- power is expected to be genuinely lower
  than the ADF-family monitor() for this kind of (mid-sample)
  bubble, consistent with the literature's own finding (Kurozumi 2020/
  2021, cited in monitoring.md) that CUSUM-type detectors underperform
  ADF-type ones for middle-to-late bubbles; this is not asserted as high
  power, only as non-degenerate", {
  skip_on_cran()
  run_once <- function(seed) {
    set.seed(seed)
    n1 <- 75
    n2 <- 40
    normal_part <- cumsum(rnorm(n1))
    expl_part <- normal_part[n1] * 1.05^(1:n2) + cumsum(rnorm(n2, sd = 0.3))
    y <- c(normal_part, expl_part)
    out <- monitor_cusum(y, r_star = n1 / length(y))
    c(alarm = unname(out$alarm), true_origination = n1)
  }
  res <- t(sapply(1:30, run_once))
  detected <- !is.na(res[, "alarm"])
  expect_gt(mean(detected), 0.1)
  delay <- res[detected, "alarm"] - res[detected, "true_origination"]
  expect_true(all(delay > 0))
})

test_that("one_sided_kernel_spot_vol() matches an independent brute-force
  loop recomputation of Astill, Harvey, Leybourne, Taylor & Zu's eq. 7 with
  K(0) = K(1) = 0", {
  set.seed(1)
  n <- 60
  dy <- rnorm(n)
  N <- 10
  res <- exuber:::one_sided_kernel_spot_vol(dy, N = N, kernel = "gaussian")

  k <- dnorm((1:(N - 1)) / N)
  sigma2_brute <- rep(NA_real_, n)
  for (j in (N + 1):n) {
    sigma2_brute[j] <- sum(k * dy[j - 1:(N - 1)]^2) / sum(k)
  }
  expect_equal(res, sigma2_brute, tolerance = 1e-10)
  # the current difference gets no weight
  dy2 <- dy
  dy2[n] <- 100
  expect_equal(exuber:::one_sided_kernel_spot_vol(dy2, N = N)[n], res[n])
})

test_that("cusumv_spot_vol() picks the bandwidth that minimises the local
  cross-validation criterion of eq. 9", {
  set.seed(1)
  dy <- rnorm(120) * rep(c(1, 3), each = 60)
  H <- 8
  res <- exuber:::cusumv_spot_vol(dy, H, "gaussian")

  s2 <- function(j, N) {
    k <- dnorm((1:(N - 1)) / N)
    sum(k * dy[j - 1:(N - 1)]^2) / sum(k)
  }
  N_brute <- sigma2_brute <- rep(NA_real_, length(dy))
  for (j in (2 * H):length(dy)) {
    cv <- sapply(2:H, function(N) mean(sapply((j - H + 1):j, function(i) (s2(i, N) - dy[i]^2)^2)))
    N_brute[j] <- (2:H)[which.min(cv)]
    sigma2_brute[j] <- s2(j, N_brute[j])
  }
  expect_equal(res$sigma2, sigma2_brute, tolerance = 1e-10)
  expect_equal(res$N[(2 * H):120], N_brute[(2 * H):120])
})

test_that("cusum_stat_path_kernel() matches an independent brute-force
  recomputation of the CUSUMV statistic (eq. 6)", {
  set.seed(2)
  n <- 100
  T_star <- 50
  y <- cumsum(rnorm(n))
  b_alpha <- 4.6
  res <- exuber:::cusum_stat_path_kernel(y, T_star, b_alpha, H = 20, kernel = "gaussian")

  dy <- diff(y)
  sigma2_dy <- exuber:::cusumv_spot_vol(dy, 20, "gaussian")$sigma2
  SV_brute <- numeric(n - T_star)
  for (k in seq_len(n - T_star)) {
    t <- T_star + k
    js <- (T_star + 1):t
    SV_brute[k] <- sum(dy[js - 1] / sqrt(sigma2_dy[js - 1]))
  }
  expect_equal(res$S, SV_brute, tolerance = 1e-8)
})

test_that("type = 'kernel' runs end to end and returns a well-formed object", {
  set.seed(1)
  y <- cumsum(rnorm(100))
  out <- monitor_cusum(y, r_star = 0.5, type = "kernel")
  expect_s3_class(out, "monitor_cusum_obj")
  expect_true(all(is.finite(out$S)))
})

test_that("type = 'kernel' needs a training window of at least 2 * h", {
  set.seed(1)
  y <- cumsum(rnorm(60, sd = 50))
  expect_error(monitor_cusum(y, r_star = 0.5, type = "kernel"), "at least 2 * h", fixed = TRUE)
  expect_error(
    monitor_cusum(y, r_star = 39, type = "kernel", h = 20),
    "at least 2 * h",
    fixed = TRUE
  )
  expect_error(monitor_cusum(y, r_star = 39, type = "kernel", h = 1), "at least 2")
  # the statistic does not depend on the units of the data
  out <- monitor_cusum(y, r_star = 40, type = "kernel", h = 20)
  out_scaled <- monitor_cusum(y / 50, r_star = 40, type = "kernel", h = 20)
  expect_equal(out$S, out_scaled$S)
})

test_that("type = 'kernel' (CUSUMV) controls the false-alarm rate under
  heteroskedasticity meaningfully better than type = 'standard' -- this
  is Astill, Harvey, Leybourne, Taylor & Zu (2023)'s central claim: the
  standard CUSUM procedure requires homoskedasticity for its own
  size-control result to hold and becomes oversized without it, while
  the kernel-weighted variant stays controlled via the same boundary
  function (their Corollary 1)", {
  skip_on_cran()
  run_null_hetero <- function(seed, type) {
    set.seed(seed)
    n <- 150
    vol <- c(rep(1, 90), rep(8, 60))
    y <- cumsum(rnorm(n) * vol)
    out <- monitor_cusum(y, r_star = 0.5, b_alpha = 4.6, type = type)
    !is.na(out$alarm)
  }
  rate_std <- mean(sapply(1:40, function(s) run_null_hetero(s, "standard")))
  rate_ker <- mean(sapply(1:40, function(s) run_null_hetero(s, "kernel")))
  expect_lte(rate_ker, rate_std)
})

test_that("hb_cusum_finite_q looks up Homm & Breitung (2012) Table 8(i)
  constants exactly", {
  expect_equal(exuber:::hb_cusum_finite_q(95, 100, 2), 1.51)
  expect_equal(exuber:::hb_cusum_finite_q(95, 100, 10), 3.36)
  expect_equal(exuber:::hb_cusum_finite_q(90, 20, 2), 0.81)
  expect_error(exuber:::hb_cusum_finite_q(93, 100, 2))
})

test_that("hb_cusum_finite_q looks up Table 8(ii) with drift = TRUE", {
  expect_equal(exuber:::hb_cusum_finite_q(95, 100, 2, drift = TRUE), 1.45)
  expect_equal(exuber:::hb_cusum_finite_q(99, 50, 10, drift = TRUE), 5.62)
  expect_equal(exuber:::hb_cusum_finite_q(90, 20, 5, drift = TRUE), 1.60)
})

test_that("cusum_stat_path(drift = TRUE) matches a brute-force loop over the
  recursive residuals of Homm & Breitung (p. 212, Section 4.4)", {
  set.seed(2)
  n <- 80
  T_star <- 30
  y <- cumsum(0.3 + rnorm(n))
  res <- exuber:::cusum_stat_path(y, T_star, 4.6, drift = TRUE)

  dy <- diff(y)
  w <- numeric(length(dy))
  for (i in 2:length(dy)) {
    w[i] <- sqrt((i - 1) / i) * (dy[i] - mean(dy[1:(i - 1)]))
  }
  S_brute <- numeric(n - T_star)
  for (k in seq_len(n - T_star)) {
    t <- T_star + k
    S_brute[k] <- sum(w[T_star:(t - 1)]) / sd(dy[1:(t - 1)])
  }
  expect_equal(res$S, S_brute, tolerance = 1e-10)
})

test_that("monitor_cusum(drift = TRUE) does not depend on the drift", {
  set.seed(3)
  y <- cumsum(rnorm(120))
  trend <- 0.5 * seq_along(y)
  a <- monitor_cusum(y, drift = TRUE)
  b <- monitor_cusum(y + trend, drift = TRUE)
  expect_equal(a$S, b$S, tolerance = 1e-10)
  expect_output(print(b), "drift")
  expect_error(monitor_cusum(y, type = "kernel", drift = TRUE), "type = 'standard'")
  expect_equal(
    attr(monitor_cusum(y, r_star = 0.2, boundary = "finite", drift = TRUE), "b_alpha"),
    2.47 # n = 24 snaps to 20, k = 5
  )
})

test_that("monitor_cusum runs end to end with boundary = 'finite', using a
  different (smaller, table-derived) b_alpha than the asymptotic default", {
  set.seed(1)
  y <- cumsum(rnorm(150))
  out <- monitor_cusum(y, r_star = 0.5, boundary = "finite", sig_lvl = 95)

  expect_s3_class(out, "monitor_cusum_obj")
  expect_equal(attr(out, "b_alpha"), 1.43) # n=150/T_star=75 snaps to n=50 (tie with 100), k=2
  expect_true(attr(out, "b_alpha") < 4.6)
  expect_output(print(out), "monitor_cusum")
})

test_that("boundary = 'finite' rejects levels outside its tabulated set", {
  y <- cumsum(rnorm(100))
  expect_error(monitor_cusum(y, r_star = 0.5, boundary = "finite", sig_lvl = 93))
})

test_that("boundary = 'finite' also works with type = 'kernel' (CUSUMV),
  extending Corollary 1's shared-boundary result to the finite-sample
  table", {
  set.seed(1)
  y <- cumsum(rnorm(150))
  out <- monitor_cusum(y, r_star = 0.5, boundary = "finite", type = "kernel")
  expect_s3_class(out, "monitor_cusum_obj")
  expect_equal(attr(out, "b_alpha"), 1.43) # n=150/T_star=75 snaps to n=50 (tie with 100), k=2
})

test_that("boundary = 'finite' gives a false-alarm rate closer to nominal
  (less conservative) than the asymptotic default under H0, and does not
  reduce detection power on a genuine post-training bubble", {
  skip_on_cran()
  run_null <- function(seed, boundary) {
    set.seed(seed)
    y <- cumsum(rnorm(150))
    out <- monitor_cusum(y, r_star = 0.5, boundary = boundary)
    !is.na(out$alarm)
  }
  run_detect <- function(seed, boundary) {
    set.seed(seed)
    n1 <- 75
    n2 <- 40
    normal_part <- cumsum(rnorm(n1))
    expl_part <- normal_part[n1] * 1.05^(1:n2) + cumsum(rnorm(n2, sd = 0.3))
    y <- c(normal_part, expl_part)
    out <- monitor_cusum(y, r_star = n1 / length(y), boundary = boundary)
    !is.na(out$alarm)
  }
  rate_asym <- mean(sapply(1:40, function(s) run_null(s, "asymptotic")))
  rate_fin <- mean(sapply(1:40, function(s) run_null(s, "finite")))
  expect_gte(rate_fin, rate_asym)
  expect_true(rate_fin <= 0.20)

  det_asym <- mean(sapply(1:20, function(s) run_detect(s, "asymptotic")))
  det_fin <- mean(sapply(1:20, function(s) run_detect(s, "finite")))
  expect_gte(det_fin, det_asym)
})
