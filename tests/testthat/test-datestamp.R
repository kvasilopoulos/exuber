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

# `a` rejects under SADF only and `b` under GSADF only (at this cv)
mc_seed1 <- radf_mc_cv(100, nrep = 100, seed = 1)
suppressMessages({
  radf_opt <- radf(data.frame(
    a = sim_psy1(100, te = 50, tf = 60, c = 1, alpha = 0.55, seed = 3),
    b = sim_psy1(100, te = 50, tf = 60, c = 1, alpha = 0.55, seed = 20)
  ))
})

test_that("option = 'sadf' dates the series that reject under SADF", {
  expect_equal(diagnostics(radf_opt, mc_seed1, option = "sadf")$positive, "a")
  expect_equal(diagnostics(radf_opt, mc_seed1)$positive, "b")
  expect_equal(names(datestamp(radf_opt, mc_seed1, option = "sadf")), "a")
  expect_equal(names(datestamp(radf_opt, mc_seed1)), "b")
  ds_all <- datestamp(radf_opt, mc_seed1, option = "sadf", nonrejected = TRUE)
  expect_named(ds_all, c("a", "b"))
  expect_false(ds_all$a$Nonrejected[1])
  expect_equal(nrow(ds_all$b), 0)
  expect_error(autoplot(radf_opt, mc_seed1, option = "sadf"), regexp = NA)
})

test_that("the dummy marks the same periods as the episode table", {
  for (md in c(0, 3, 6)) {
    ds <- suppressWarnings(datestamp(radf_dta, mc, min_duration = md))
    dummy <- attr(ds, "dummy")
    for (nm in colnames(dummy)) {
      n_eps <- if (nm %in% names(ds)) sum(ds[[nm]]$Duration) else 0
      expect_equal(sum(dummy[, nm]), n_eps)
    }
  }
})

test_that("tidy() and autoplot() work when min_duration removes every episode", {
  ds <- suppressWarnings(datestamp(radf_dta, mc, min_duration = 90))
  expect_length(ds, 0)
  td <- tidy(ds)
  expect_equal(nrow(td), 0)
  expect_named(td, names(tidy(datestamp(radf_dta, mc))))
  expect_error(autoplot(ds), regexp = NA)
})

test_that("tidy(diagnostics()) returns the panel row for a panel cv", {
  dg <- diagnostics(radf_dta, sb)
  td <- tidy(dg)
  expect_equal(nrow(td), 1)
  expect_equal(td$series, "panel")
  expect_equal(td$positive, dg$dummy == 1)
})

test_that("shade(fill_ongoing) keeps the positive/negative split", {
  ds_data <- tibble::tibble(
    id = factor("a"),
    Start = c(10, 30, 60),
    End = c(20, 40, 100),
    Duration = c(10, 10, 40),
    Signal = c("positive", "negative", "positive"),
    Ongoing = c(FALSE, FALSE, TRUE)
  )
  layers <- shade(fill_ongoing = "red")(ds_data, 0, FALSE)
  expect_equal(vapply(layers, function(l) nrow(l$data), integer(1)), c(1L, 1L, 1L))
})

test_that("autoplot(<ds_radf>) marks one peak per episode unless col_peak = NULL", {
  ds <- datestamp(radf_dta, mc)
  pts <- Filter(function(l) inherits(l$geom, "GeomPoint"), autoplot(ds)$layers)
  expect_length(pts, 1)
  expect_equal(nrow(pts[[1]]$data), nrow(tidy(ds)))
  no_pts <- autoplot(ds, col_peak = NULL)$layers
  expect_length(Filter(function(l) inherits(l$geom, "GeomPoint"), no_pts), 0)
  expect_error(autoplot(datestamp(radf_dta, sb), col_peak = "black"), regexp = NA)
})

test_that("autoplot(<ds_radf>, style) draws ranges, bars or heatmap cells", {
  ds <- datestamp(radf_dta, mc)
  geoms <- function(p) vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomErrorbar" %in% geoms(autoplot(ds)))
  expect_false("GeomErrorbar" %in% geoms(autoplot(ds, style = "bar")))
  heat <- autoplot(ds, style = "heatmap")
  expect_true("GeomTile" %in% geoms(heat))
  # every date inside an episode gets a cell and none is dropped at the edges
  expect_no_warning(ggplot2::ggplot_build(heat))
  expect_error(autoplot(ds, style = "dots"), "should be one of")
  attr(ds, "exceedance") <- NULL
  expect_error(autoplot(ds, style = "heatmap"), "critical")
})

test_that("autoplot() of a panel datestamp works", {
  expect_error(autoplot(datestamp(radf_dta, sb)), regexp = NA)
  expect_error(autoplot(datestamp(radf_dta, mc), col_ongoing = "red"), regexp = NA)
})

test_that("autoplot() stops when no selected series rejects", {
  dg <- diagnostics(radf_dta, mc)
  neg <- dg$negative[1]
  expect_error(autoplot(radf_dta, mc, select_series = neg), "nonrejected = TRUE")
  expect_error(
    autoplot(radf_dta, mc, select_series = neg, display = "series"),
    "nonrejected = TRUE"
  )
  expect_error(autoplot(radf_dta, mc, select_series = neg, nonrejected = TRUE), regexp = NA)
})

test_that("psy_ds(rule = 2) is the rule-1 minimum as a share of the sample", {
  expect_equal(psy_ds(100, rule = 2), log(100) / 100)
  expect_gt(psy_ds(100, rule = 2, delta = 2), 0)
  expect_equal(psy_ds(100), 5)
})

test_that("nonrejected = TRUE keeps the series that do not reject, with no episodes", {
  neg <- diagnostics(radf_dta, mc)$negative
  ds <- datestamp(radf_dta, mc, nonrejected = TRUE)
  expect_named(ds, series_names(radf_dta))
  for (nm in neg) {
    expect_equal(nrow(ds[[nm]]), 0)
    expect_equal(sum(attr(ds, "dummy")[, nm]), 0)
  }
  td <- tidy(ds)
  expect_false(any(td$id %in% neg))
  expect_false(any(td$Nonrejected))
  expect_error(autoplot(radf_dta, mc, nonrejected = TRUE), regexp = NA)
})

test_that("autoplot(<ds_radf>, style = \"original\") draws the 1.x grey bars", {
  p <- autoplot(datestamp(radf_dta, mc), style = "original")
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomSegment" %in% geoms)
  expect_false(any(c("GeomPoint", "GeomErrorbar", "GeomText") %in% geoms))
  seg <- p$layers[[which(geoms == "GeomSegment")[1]]]
  expect_equal(unique(seg$aes_params$colour), "grey75")
  expect_s3_class(p$theme$panel.border, "element_rect")
})

test_that("require_rejection = FALSE dates every run above the critical values", {
  set.seed(1)
  y <- apply(matrix(rnorm(100 * 60), 100), 2, cumsum)
  r <- radf(y)
  cv <- radf_mc_cv(100, nrep = 500, seed = 1)
  over <- r$bsadf > cv$bsadf_cv[seq_len(nrow(r$bsadf)), "95%"]
  long <- apply(over, 2, function(x) any(with(rle(x), lengths[values] >= 5)))
  # the rule of Phillips, Shi & Yu (2015)
  paper <- datestamp(r, cv, require_rejection = FALSE, min_duration = psy_ds(100))
  expect_equal(names(paper), series_names(r)[long])
  any_run <- datestamp(r, cv, require_rejection = FALSE)
  expect_equal(attr(any_run, "min_duration"), 0)
  expect_equal(names(any_run), series_names(r)[apply(over, 2, any)])
  expect_true(all(names(datestamp(r, cv)) %in% series_names(r)[r$gsadf > cv$gsadf_cv[["95%"]]]))
})

test_that("datestamp() notes its departure from the paper once per session", {
  reset_message_once()
  expect_message(datestamp(radf_dta, mc), "departs from Phillips, Shi & Yu")
  expect_no_message(datestamp(radf_dta, mc))
  reset_message_once()
  expect_no_message(suppressWarnings(datestamp(radf_dta, mc, require_rejection = FALSE)))
})
