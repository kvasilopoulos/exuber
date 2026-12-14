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
  expect_equal(blan$layers %>% length(), 3) # line, shade, highlighted statistic

  # Dividends
  div <- radf_dta %>% autoplot(cv = mc, nonrejected = TRUE, select_series = "div")
  expect_equal(div$labels$title, "div")
  expect_equal(div$layers %>% length(), 1) # no geom_rect
})

highlight_layers <- function(p) {
  Filter(function(l) inherits(l$geom, "GeomLine") && "episode" %in% names(l$data), p$layers)
}

test_that("shade() draws the statistic in color above the critical value", {
  p <- autoplot(radf_dta, cv = mc, select_series = "psy1")
  hl <- highlight_layers(p)
  expect_length(hl, 1)
  expect_identical(hl[[1]]$aes_params$colour, "#c93a1b")
  d <- hl[[1]]$data
  cv_line <- p$data[p$data$tstat_crit == "crit", ]
  crit <- approx(cv_line$index, cv_line$value, d$index)$y
  expect_true(all(d$value >= crit - 1e-8, na.rm = TRUE))

  # the mirror image has the same statistic and a negative Signal
  mirrored <- radf(data.frame(psy1 = 2 * mean(dta$psy1) - dta$psy1))
  pm <- autoplot(mirrored, cv = mc)
  expect_identical(highlight_layers(pm)[[1]]$aes_params$colour, "#3b5b92")

  p0 <- autoplot(radf_dta, cv = mc, select_series = "psy1", shade_opt = shade(highlight = FALSE))
  expect_length(highlight_layers(p0), 0)

  # col and col_negative recolor the statistic and leave the bands alone
  pc <- autoplot(radf_dta, cv = mc, select_series = "psy1", shade_opt = shade(col = "darkgreen"))
  expect_identical(highlight_layers(pc)[[1]]$aes_params$colour, "darkgreen")
  rect <- Filter(function(l) inherits(l$geom, "GeomRect"), pc$layers)
  expect_identical(rect[[1]]$aes_params$fill, "#c93a1b")
  pmc <- autoplot(mirrored, cv = mc, shade_opt = shade(col_negative = "orange"))
  expect_identical(highlight_layers(pmc)[[1]]$aes_params$colour, "orange")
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
    autoplot(radf_dta, cv = mc, display = "series", shade_opt = shade_exceedance()),
    "display"
  )

  # an explosive fall is filled with fill_negative, blue by default
  mirrored <- radf(data.frame(psy1 = 2 * mean(dta$psy1) - dta$psy1))
  pm <- autoplot(mirrored, cv = mc, shade_opt = shade_exceedance())
  ribs <- Filter(function(l) inherits(l$geom, "GeomRibbon"), pm$layers)
  fills <- unname(vapply(ribs, function(l) l$aes_params$fill, ""))
  expect_identical(fills, c("#3b5b92", "#c93a1b"))
  neg <- ribs[[1]]$data
  expect_true(any(neg$top > neg$crit, na.rm = TRUE))
  pos <- ribs[[2]]$data
  expect_true(all(pos$top == pos$crit, na.rm = TRUE))
  pg <- autoplot(mirrored, cv = mc, shade_opt = shade_exceedance(fill_negative = "orange"))
  expect_identical(
    Filter(function(l) inherits(l$geom, "GeomRibbon"), pg$layers)[[1]]$aes_params$fill,
    "orange"
  )
})

test_that("display draws the statistic, the series or both", {
  facets <- function(p) nrow(ggplot2::ggplot_build(p)$layout$layout)
  k <- length(diagnostics(radf_dta, mc)$positive)

  ps <- autoplot(radf_dta, cv = mc, display = "series")
  expect_identical(rlang::as_label(ps$mapping$y), "data")
  expect_equal(facets(ps), k)

  pb <- autoplot(radf_dta, cv = mc, display = "both")
  expect_equal(facets(pb), 2 * k)
  b1 <- autoplot(radf_dta, cv = mc, display = "both", select_series = "psy1")
  expect_equal(facets(b1), 2)
  expect_identical(b1$labels$title, "psy1")

  # the series panel colors the level over each episode, by its direction
  mirrored <- radf(data.frame(psy1 = 2 * mean(dta$psy1) - dta$psy1))
  pm <- autoplot(mirrored, cv = mc, display = "both")
  hl <- highlight_layers(pm)
  expect_setequal(
    vapply(hl, function(l) as.character(l$data$panel[1]), ""),
    c("series", "statistic")
  )
  expect_true(all(vapply(hl, function(l) l$aes_params$colour, "") == "#3b5b92"))

  expect_error(autoplot(radf_dta, cv = sb, display = "both"), "panel")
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

test_that("autoplot(labs) adds labels and none by default", {
  p <- autoplot(radf_dta, mc, labs = list(title = "T", caption = "C", x = "Date"))
  expect_equal(p$labels$title, "T")
  expect_equal(p$labels$caption, "C")
  expect_s3_class(p$theme$axis.title.y, "element_blank")
  expect_null(autoplot(radf_dta, mc)$labels$caption)
  ds <- datestamp(radf_dta, mc)
  expect_equal(autoplot(ds, labs = list(subtitle = "S"))$labels$subtitle, "S")
  expect_null(autoplot(ds)$labels$subtitle)
  expect_error(autoplot(ds, labs = "T"), "named list")
})

test_that("shade() bands run between the crossings of the critical value", {
  pw <- data.frame(id = "a", index = 1:6, tstat = c(-1, 1, 3, 1, -1, -2), crit = 0)
  ds <- data.frame(id = "a", Start = 2L, End = 5L, Duration = 3L, Ongoing = FALSE)
  e <- episode_edges(ds, pw)
  expect_equal(c(e$lo, e$hi), c(1.5, 4.5))
  # no crossing to find: an episode from the first observation to the end
  pw$tstat <- c(2, 1, 3, 1, 1, 2)
  ds_all <- data.frame(id = "a", Start = 1L, End = 6L, Duration = 6L, Ongoing = TRUE)
  e_all <- episode_edges(ds_all, pw)
  expect_equal(c(e_all$lo, e_all$hi), c(1, 6))
  # dates stay dates
  pw$index <- as.Date("2000-01-01") + 0:5
  pw$tstat <- c(-1, 1, 3, 1, -1, -2)
  ds$Start <- pw$index[2]
  ds$End <- pw$index[5]
  expect_s3_class(episode_edges(ds, pw)$hi, "Date")
})

test_that("shade_exceedance() meets the statistic at each crossing", {
  pw <- data.frame(id = "a", index = 1:4, tstat = c(-1, 1, 3, -1), crit = 0)
  out <- with_crossings(pw)
  expect_equal(out$index, c(1, 1.5, 2, 3, 3.75, 4))
  expect_equal(out$tstat[c(2, 5)], c(0, 0))
  expect_equal(out$crit[c(2, 5)], c(0, 0))
})
