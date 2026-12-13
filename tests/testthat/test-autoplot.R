context("autoplot")

# skip("need new tests here")

test_that("basic", {
  p <- autoplot(radf_dta, cv = mc)
  expect_error(p, NA)
  expect_s3_class(p, class = c("gg", "ggplot"))
  expect_equal(unique(p$data$index), index(radf_dta, trunc = TRUE))

  # Blanchard
  blan <- radf_dta %>% autoplot(cv = mc, select_series = "blan")
  expect_equal(blan$labels$title, "blan")
  expect_equal(blan$layers %>% length(), 2)

  # Dividends
  div <- radf_dta %>% autoplot(cv = mc, nonrejected = TRUE, select_series = "div")
  expect_equal(div$labels$title, "div")
  expect_equal(div$layers %>% length(), 1) # no geom_rect
})

test_that("shade_exceedance fills only inside dated episodes", {
  p <- autoplot(radf_dta, cv = mc, select_series = "psy1", shade_opt = shade_exceedance())
  rib <- p$layers[[length(p$layers)]]
  expect_s3_class(rib$geom, "GeomRibbon")
  d <- rib$data
  expect_true(all(d$top >= d$crit, na.rm = TRUE))
  expect_true(any(d$top > d$crit, na.rm = TRUE))

  # a min_duration that removes every episode leaves no fill
  p0 <- autoplot(
    radf_dta,
    cv = mc,
    select_series = "psy1",
    min_duration = 1000,
    shade_opt = shade_exceedance()
  )
  d0 <- p0$layers[[length(p0$layers)]]$data
  expect_true(all(d0$top == d0$crit, na.rm = TRUE))

  expect_error(
    autoplot_series(radf_dta, cv = mc, shade_opt = shade_exceedance()),
    "autoplot_series"
  )
})

withr::with_options(
  c(warn = 2),
  test_that("wb", {
    expect_error(autoplot(radf_dta, cv = wb), regexp = NA)
    # TODO when nonrejected = FALSE this test fails
    expect_error(autoplot(radf_dta_lag1, cv = wb, option = "sadf"), NA)
  })
)

test_that("plot warnings & errors", {
  expect_error(autoplot(radf_div, mc), "Cannot reject H0")
})


test_that("panel", {
  expect_error(autoplot(radf_dta, cv = sb), NA)
  expect_error(autoplot(radf_dta_lag1, cv = sb1), NA)
})


# Dates -------------------------------------------------------------------

test_that("dates", {
  dating <- seq(as.Date("1991/10/01"), by = "month", length.out = 100)
  radf_dated <- radf_dta
  index(radf_dated) <- dating
  p <- autoplot(radf_dated, cv = mc)
  expect_true(p$data$index %>% is.Date())
  expect_equal(unique(p$data$index), dating[-c(1:19)])

  # pds <- radf_dta %>% datestamp() %>% autoplot()
  # expect_true(pds$data$Start %>% is.Date())
})
