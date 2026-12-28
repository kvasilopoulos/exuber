context("radf_wb_ps_cv / radf_wb_ps_distr (Phillips & Shi 2020 wild bootstrap)")

test_that("radf_wb_ps_cv returns a well-formed radf_cv/wb_cv object", {
  wb <- radf_wb_ps_cv(dta, nboot = 10)
  expect_s3_class(wb, c("radf_cv", "wb_cv"))
  expect_setequal(names(wb), c("adf_cv", "sadf_cv", "gsadf_cv", "badf_cv", "bsadf_cv"))
})

test_that("radf_wb_ps_distr returns a well-formed radf_distr/wb_distr object", {
  wbd <- radf_wb_ps_distr(dta, nboot = 10)
  expect_s3_class(wbd, c("radf_distr", "wb_distr"))
  expect_setequal(names(wbd), c("adf_distr", "sadf_distr", "gsadf_distr"))
})

test_that("radf_wb_cv2/radf_wb_distr2 are deprecated in favor of
  radf_wb_ps_cv/radf_wb_ps_distr", {
  expect_warning(radf_wb_cv2(dta, nboot = 10), "radf_wb_ps_cv")
  expect_warning(radf_wb_distr2(dta, nboot = 10), "radf_wb_ps_distr")
})

test_that("radf_wb_cv2/radf_wb_distr2 are pure pass-throughs to the renamed
  functions -- identical output for the same seed, not just similar", {
  suppressWarnings({
    old_cv <- radf_wb_cv2(dta, nboot = 10, seed = 1)
    new_cv <- radf_wb_ps_cv(dta, nboot = 10, seed = 1)
    old_distr <- radf_wb_distr2(dta, nboot = 10, seed = 1)
    new_distr <- radf_wb_ps_distr(dta, nboot = 10, seed = 1)
  })
  expect_equal(unclass(old_cv), unclass(new_cv))
  expect_equal(unclass(old_distr), unclass(new_distr))
})

test_that("radf_wb_ps_cv's tb argument (training-window boundary) still works
  post-rename -- this is what monitor() relies on", {
  wb_tb <- radf_wb_ps_cv(dta, nboot = 10, tb = 60)
  expect_equal(dim(wb_tb$badf_cv)[1], nrow(dta) - attr(wb_tb, "minw"))
})

test_that("radf_wb_dgp_ps is eq. 19 of Phillips & Shi (2020): every period is
  drawn, and the residuals come from the whole sample also with tb", {
  # eq. 19 written out independently, drawing indices then multipliers
  by_hand <- function(y, adflag, tb = NULL) {
    fit <- adf_res(y, adflag = adflag)
    phi <- fit$beta[-1]
    dy <- diff(y)
    nr <- if (is.null(tb)) length(dy) else tb - 1
    idx <- sample(seq_along(fit$res), nr - adflag, replace = TRUE)
    w <- rnorm(nr - adflag)
    dyb <- c(dy[seq_len(adflag)], numeric(nr - adflag))
    for (i in (adflag + 1):nr) {
      dyb[i] <- sum(phi * dyb[i - seq_len(adflag)]) +
        w[i - adflag] * fit$res[idx[i - adflag]]
    }
    cumsum(c(y[1], dyb))
  }
  set.seed(4)
  y <- cumsum(rnorm(80))
  for (adflag in c(0, 2)) {
    for (tb in list(NULL, 40)) {
      set.seed(9)
      ours <- radf_wb_dgp_ps(y, adflag = adflag, tb = tb)
      set.seed(9)
      expect_equal(ours, by_hand(y, adflag, tb))
      expect_length(ours, tb %||% length(y))
      expect_false(ours[length(ours)] == ours[length(ours) - 1])
    }
  }
})

test_that("radf_wb_ps_cv computes the bootstrap statistics with adflag lags,
  so its sequences line up with radf(lag = adflag)", {
  minw <- psy_minw(dta)
  wb <- radf_wb_ps_cv(dta[, 1], nboot = 10, adflag = 2, seed = 1)
  rd <- radf(dta[, 1], lag = 2)
  expect_equal(attr(wb, "lag"), 2)
  expect_equal(dim(wb$bsadf_cv)[1], nrow(rd$bsadf))
  expect_equal(dim(wb$badf_cv)[1], nrow(rd$badf))
  expect_no_error(datestamp(rd, cv = wb))

  wb_tb <- radf_wb_ps_cv(dta[, 1], nboot = 10, adflag = 2, tb = 60, seed = 1)
  expect_equal(dim(wb_tb$badf_cv)[1], nrow(rd$badf))
})

test_that("radf_wb_ps_cv runs with aic/bic when the selected lag is below adflag", {
  set.seed(1)
  y <- cumsum(rnorm(100))
  expect_equal(lag_select(y, "bic", 4), 0)
  # every lag is fitted on the same rows, so the units of y do not matter
  expect_equal(lag_select(y * 1000, "bic", 8), lag_select(y, "bic", 8))
  expect_equal(lag_select(y / 1000, "aic", 8), lag_select(y, "aic", 8))
  wb <- radf_wb_ps_cv(y, nboot = 10, adflag = 4, type = "bic", seed = 1)
  expect_s3_class(wb, "wb_cv")
  expect_equal(attr(wb, "lag"), 4)
})
