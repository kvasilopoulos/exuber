context("datestamp option = 'svadf'")

test_that("svadf_threshold matches the paper's own closed-form formulas
  exactly", {
  expect_equal(exuber:::svadf_threshold(100, "origination"), log(100) / 10)
  expect_equal(exuber:::svadf_threshold(100, "collapse"), log(100) / 2)
})

test_that("svadf_stat is tau * (rho_hat - 1) of the regression with an intercept", {
  set.seed(1)
  y <- 50 + cumsum(rnorm(40))
  manual <- vapply(
    3:39,
    function(tau) {
      i <- seq_len(tau)
      tau * (unname(coef(lm(y[i + 1] ~ y[i]))[2]) - 1)
    },
    numeric(1)
  )
  expect_equal(exuber:::svadf_stat(y)[3:39], manual)
})

test_that("the dates follow the paper's rule on the coefficient statistic, for any
  lag of radf() and for a series with NA at both ends", {
  y <- as.numeric(sim_psy1(n = 100, te = 50, tf = 70, seed = 3))
  dates <- function(x, ...) {
    out <- suppressWarnings(datestamp(radf(x, minw = 19, ...), option = "svadf", min_duration = 5))
    out[[1]][, c("Start", "Peak", "End", "Duration")]
  }
  stat <- exuber:::svadf_stat(y)
  run <- function(ok, from) {
    r <- rle(ok[from:99])
    k <- which(r$values & r$lengths >= 5)[1]
    from + sum(r$lengths[seq_len(k - 1)])
  }
  # the statistic with tau regression observations ends at observation tau + 1
  start <- run(stat > log(1:99) / 10, 19)
  end <- run(stat < log(1:99) / 2, ceiling(start + log(100)))
  expect_equal(dates(y)$Start, start + 1)
  expect_equal(dates(y)$End, end + 1)
  expect_equal(dates(y, lag = 1), dates(y))

  padded <- cbind(a = c(NA, NA, y, NA), b = cumsum(c(1, rep(c(1, -1), 51))))
  expect_equal(dates(padded)$Start, dates(y)$Start + 2)
  expect_equal(dates(padded)$End, dates(y)$End + 2)
})

test_that("datestamp(option = 'svadf') runs end to end and returns a
  well-formed ds_radf object", {
  # a plain random walk rarely triggers a detection (see the false-alarm
  # test below) -- use a genuine bubble+collapse DGP so this test reliably
  # exercises the non-empty, printed path.
  set.seed(100)
  n1 <- 60
  y <- 100 + cumsum(rnorm(n1))
  n2 <- 40
  bubble <- y[n1] * 1.04^(1:n2) + cumsum(rnorm(n2, sd = 1))
  n3 <- 40
  collapse <- bubble[n2] - cumsum(abs(rnorm(n3, mean = 3, sd = 1)))
  yy <- c(y, bubble, collapse)

  r <- radf(yy, lag = 0)
  out <- datestamp(r, option = "svadf", min_duration = psy_ds(length(yy)))

  expect_s3_class(out, "ds_radf")
  expect_equal(attr(out, "option"), "svadf")
  expect_match(attr(out, "method"), "SV-ADF")
  expect_gt(length(out), 0)
  expect_output(print(out), "SV-ADF")
  for (nm in names(out)) {
    expect_setequal(colnames(out[[nm]]), c("Start", "Peak", "End", "Duration", "Signal", "Ongoing"))
  }
})

test_that("datestamp(option = 'svadf') has a minimum duration of log(n) by default", {
  r <- radf(sim_data)
  dated <- function(...) suppressMessages(datestamp(r, option = "svadf", ...))
  expect_equal(attr(dated(), "min_duration"), psy_ds(100))
  expect_identical(dated(), dated(min_duration = psy_ds(100)))
  # an explicit value is kept
  expect_equal(attr(dated(min_duration = 0), "min_duration"), 0)
})

test_that("datestamp(option = 'svadf') never dates a collapse before the
  origination date", {
  skip_on_cran()
  set.seed(3)
  for (i in 1:20) {
    yy <- cumsum(rnorm(150))
    r <- radf(yy, lag = 0)
    out <- datestamp(r, option = "svadf", min_duration = psy_ds(150))
    for (nm in names(out)) {
      expect_true(all(out[[nm]]$End > out[[nm]]$Start))
    }
  }
})

test_that("datestamp(option = 'svadf') detects a genuine bubble+collapse
  episode with reasonable dating accuracy", {
  skip_on_cran()
  set.seed(100)
  n1 <- 60
  y <- 100 + cumsum(rnorm(n1))
  n2 <- 40
  bubble <- y[n1] * 1.04^(1:n2) + cumsum(rnorm(n2, sd = 1))
  n3 <- 40
  collapse <- bubble[n2] - cumsum(abs(rnorm(n3, mean = 3, sd = 1)))
  yy <- c(y, bubble, collapse)

  r <- radf(yy, lag = 0)
  out <- datestamp(r, option = "svadf", min_duration = psy_ds(length(yy)))
  expect_length(out, 1)
  expect_lt(abs(out[[1]]$Start - n1), 20)
})

test_that("datestamp(option = 'svadf') has a low false-alarm rate under H0
  (pure random walk, no bubble)", {
  skip_on_cran()
  set.seed(5)
  nrep <- 60
  fa <- mean(vapply(
    seq_len(nrep),
    function(i) {
      set.seed(1000 + i)
      yy <- cumsum(rnorm(150))
      r <- radf(yy, lag = 0)
      out <- datestamp(r, option = "svadf", min_duration = psy_ds(150))
      length(out) > 0
    },
    logical(1)
  ))
  # about 0.18 in docs/replication/volatility-robustness/svadf_dating_validation.py
  expect_lt(fa, 0.35)
})

test_that("the SV-ADF caveat is shown once per session", {
  set.seed(5)
  r <- radf(cumsum(rnorm(100)))
  reset_message_once()
  expect_message(
    datestamp(r, option = "svadf", min_duration = psy_ds(100)),
    "Sarkar & Wells"
  )
  expect_no_message(datestamp(r, option = "svadf", min_duration = psy_ds(100)))
})
