context("panel")

test_that(": robust lag specification", {
  msg <- "lag value does not match"
  expect_error(summary(radf_dta, sb1), msg)
  expect_error(diagnostics(radf_dta, sb1), msg)
  expect_error(datestamp(radf_dta, sb1), msg)
  expect_error(autoplot(radf_dta, sb1), msg)
  expect_error(summary(radf_dta, sb1), msg)
  expect_error(summary(radf_dta_lag1, sb), msg)
})

test_that("a panel datestamp takes its dates from the object", {
  # sb comes from undated data, radf_dta_wdate from the same data with dates
  ds <- tidy(datestamp(radf_dta_wdate, sb))
  expect_s3_class(ds$Start, "Date")
  expect_true(all(ds$Start %in% index(radf_dta_wdate)))
  expect_true(all(ds$End %in% index(radf_dta_wdate)))
  # the same rows as with the undated object
  expect_equal(
    match(ds$Start, index(radf_dta_wdate)),
    tidy(datestamp(radf_dta, sb))$Start
  )
})
