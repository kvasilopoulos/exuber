context("sim")

test_that("sim_evans", {
  expect_error(sim_evans(100), regexp = NA)
  expect_error(
    sim_evans(100, delta = 1.5),
    message("alpha and delta should satisfy: 0 < delta < (1+r)*alpha")
  )
})

test_that("sim_div", {
  expect_error(sim_div(100, log = TRUE), regexp = NA)
  expect_error(sim_div(100, output = "d"), regexp = NA)

  # West (1988, p. 53): the log dividend has drift 0.013 and variance 0.016
  d <- as.numeric(sim_div(5000, log = TRUE, output = "d", seed = 1))
  pf <- as.numeric(sim_div(5000, log = TRUE, seed = 1))
  g <- exp(0.013 + 0.016 / 2) - 1
  expect_equal(d[1], 1.3 * exp(0.013))
  expect_equal(var(diff(log(d))), 0.016, tolerance = 0.05)
  expect_true(all(pf > 0))
  expect_equal(pf, (1 + g) / (0.05 - g) * d)
  expect_error(sim_div(100, log = TRUE, r = 0.02), "growth rate")
})

test_that("sim_psy1", {
  expect_error(
    sim_psy1(100, te = 120),
    message("Argument 'te' should be a be between '0' and '100' ")
  )
  expect_error(
    sim_psy1(100, tf = 120),
    message("Argument 'tf' should be a be between '0' and '100' ")
  )
})

test_that("sim_psy2", {
  expect_error(
    sim_psy2(100, te1 = 120),
    message("Argument 'te1' should be a be between '0' and '100' ")
  )
  expect_error(
    sim_psy2(100, tf1 = 120),
    message("Argument 'tf' should be a be between '0' and '100' ")
  )
  expect_error(
    sim_psy2(100, alpha = 1.1),
    message("Argument 'alpha' should be a be between '0' and '1' ")
  )
})

test_that("sim_psy1 and sim_psy2 collapse when the default dates are fractional", {
  # n = 150 gives tf = 82.5 and n = 153 gives te1 = 30.6, tf1 = 61.2,
  # te2 = 91.8 and tf2 = 107.1; with sigma = 0 the path is deterministic
  y <- as.numeric(sim_psy1(150, sigma = 0))
  expect_equal(y[83], y[60])
  expect_lt(y[83], y[82])

  y <- as.numeric(sim_psy2(153, sigma = 0))
  expect_equal(y[62], y[30])
  expect_lt(y[62], y[61])
  expect_equal(y[108], y[91])
  expect_lt(y[108], y[107])
})

test_that("sim_ps1", {
  expect_error(
    sim_ps1(100),
    regexp = NA
  )
  expect_error(
    autoplot(sim_ps1(100)),
    regexp = NA
  )
})
