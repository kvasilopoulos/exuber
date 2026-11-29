context("datestamp")

# Flipping the sign of a series leaves every ADF statistic unchanged, so both
# copies date the same episodes and only `Signal` may differ.
set.seed(1)
x_flip <- sim_psy1(100)
suppressMessages({
  radf_flip <- radf(data.frame(up = x_flip, down = -x_flip))
})

test_that("Signal flips with the sign of the series", {
  ds <- datestamp(radf_flip, mc, nonrejected = TRUE)
  expect_equal(ds$up[, c("Start", "End")], ds$down[, c("Start", "End")])
  expect_true(all(ds$up$Signal != ds$down$Signal))
})

test_that("a one-period episode gets the sign of the move into it", {
  ds <- matrix(c(5, 6, 1), nrow = 1, dimnames = list(NULL, c("Start", "End", "Duration")))
  tstat <- rep(0, 10)
  minw <- 2
  expect_equal(exuber:::add_peak(ds, tstat, 12:1, minw)$Signal, "negative")
  expect_equal(exuber:::add_peak(ds, tstat, 1:12, minw)$Signal, "positive")
})
