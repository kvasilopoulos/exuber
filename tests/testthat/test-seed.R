context("seed")

test_that("seed reproduces Monte Carlo and bootstrap critical values", {
  skip_on_cran()
  expect_equal(radf_mc_cv(20, nrep = 20, seed = 123), radf_mc_cv(20, nrep = 20, seed = 123))
  expect_equal(radf_wb_cv(dta, nboot = 20, seed = 123), radf_wb_cv(dta, nboot = 20, seed = 123))
})

test_that("the C++ simulation loops give the same result on any number of threads", {
  skip_on_cran()
  run <- function(ncores) {
    withr::local_options(list(exuber.ncores = ncores))
    out <- list(
      mc = radf_mc_cv(40, nrep = 30, lag = 1, seed = 123),
      wb = radf_wb_cv(dta[, 1:2], nboot = 30, dist_rad = TRUE, seed = 123),
      wb_ps = radf_wb_ps_cv(dta[, 1], nboot = 30, adflag = 1, seed = 123),
      sb = radf_sb_cv(dta[, 1:3], nboot = 30, lag = 1, seed = 123),
      recovery = radf_recovery_cv(40, nrep = 30, seed = 123),
      tt = radf_tt_cv(40, nrep = 30, seed = 123),
      sign_dm = radf_sign_dm_cv(40, nrep = 30, seed = 123)
    )
    lapply(out, function(x) `attr<-`(x, "parallel", NULL))
  }
  expect_identical(run(1), run(4))
})

test_that("exuber.global_seed: unset draws differ, set draws repeat, local seed wins", {
  skip_on_cran()
  withr::local_options(list(exuber.global_seed = NA))
  expect_false(isTRUE(all.equal(
    radf_mc_cv(50, nrep = 20)$gsadf_cv,
    radf_mc_cv(50, nrep = 20)$gsadf_cv
  )))

  withr::local_options(list(exuber.global_seed = 124))
  expect_equal(radf_mc_cv(50, nrep = 20)$gsadf_cv, radf_mc_cv(50, nrep = 20)$gsadf_cv)
  expect_equal(
    radf_mc_cv(50, nrep = 20, seed = 123)$gsadf_cv,
    radf_mc_cv(50, nrep = 20, seed = 123)$gsadf_cv
  )
  expect_false(isTRUE(all.equal(
    radf_mc_cv(50, nrep = 20, seed = 123)$gsadf_cv,
    radf_mc_cv(50, nrep = 20, seed = 124)$gsadf_cv
  )))
})
