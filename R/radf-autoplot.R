#' Plotting `radf` models
#'
#' \code{autoplot.radf_obj} takes a \code{radf_obj} and a \code{radf_cv} and
#' returns a faceted ggplot object. \code{shade} is used as an input to
#' \code{shade_opt}. It modifies the geom_rect layer that marks the exuberance
#' periods.
#'
#' @inheritParams datestamp.radf_obj
#'
#' @param sig_lvl Significance level. It could be one of 90, 95 or 99.
#' @param option Whether to apply the "gsadf" or the "sadf" methodology (default
#' = "gsadf"). Unlike \code{\link{datestamp}}, this function does not support
#' \code{"svadf"}, because that option has no critical-value band to shade.
#' @param display What to draw for each series. \code{"statistic"} (the
#' default) draws the test statistic against its critical value.
#' \code{"series"} draws the series itself, which is often easier to read for a
#' non-technical audience. \code{"both"} draws the series above its statistic,
#' one column per series. Every view shades the same dated episodes, and the
#' series and statistic panels each get their own y scale. A panel from
#' \code{\link{radf_sb_cv}} has no single series, so it allows only
#' \code{"statistic"}.
#' @param nonrejected If TRUE, plot all series, whether or not they reject the null
#' at the level set by \code{sig_lvl}. A series that does not reject is drawn
#' without shading, because \code{\link{datestamp}} gives it no episodes.
#' @param select_series A vector of column names or numbers that specifies the series to plot.
#' The order of the series does not change the order used in the plot.
#' @param shade_opt Shading options, typically set using \code{shade} function.
#' \code{shade_exceedance()} fills the area between the critical value and the
#' statistic instead, only within the dated episodes. It needs the statistic, so
#' it does not work with \code{display = "series"}.
#' @param ... Further arguments passed to \code{ggplot2::facet_wrap} and \code{ggplot2::geom_rect} for \code{shade}.
#' @param trunc Whether to remove the period of the minimum window from the plot (default = TRUE).
#' @param labs A named list of plot labels, passed to \code{\link[ggplot2]{labs}}:
#' \code{title}, \code{subtitle}, \code{caption}, \code{x}, \code{y} and so on.
#' The default \code{NULL} adds none. Axis titles are hidden by
#' \code{theme_exuber()} and appear only for the axes named here.
#' @param include_negative Argument name is deprecated and substituted with `nonrejected`.
#'
#' @return A \link[ggplot2]{ggplot}
#'
#' @importFrom dplyr filter
#' @importFrom tidyr pivot_longer
#' @import ggplot2
#' @importFrom rlang dots_list is_missing is_null
#'
#' @export
#'
#' @examples
#' \donttest{
#' rsim_data <- radf(sim_data_wdate)
#'
#' autoplot(rsim_data)
#'
#' # Modify facet_wrap options through ellipsis
#' autoplot(rsim_data, scales = "free_y", dir = "v")
#'
#' # Modify the shading options
#' autoplot(rsim_data, shade_opt = shade(fill = "pink", opacity = 0.5))
#'
#' # Allow for nonrejected series to be plotted
#' autoplot(rsim_data, nonrejected = TRUE)
#'
#' # Fill the area where the statistic exceeds the critical value
#' autoplot(rsim_data, shade_opt = shade_exceedance())
#'
#' # Remove the shading completely (2 ways)
#' autoplot(rsim_data, shade_opt = NULL)
#' autoplot(rsim_data, shade_opt = shade(opacity = 0))
#'
#' # Plot only the series with the shading options
#' autoplot(rsim_data, display = "series")
#' autoplot(rsim_data, display = "series", trunc = FALSE) # keep the minw period
#'
#' # The series above its statistic
#' autoplot(rsim_data, display = "both")
#'
#' # We will need ggplot2 from here on out
#' library(ggplot2)
#'
#' # Change (overwrite) color, size or linetype
#' autoplot(rsim_data) +
#'   scale_color_manual(values = c("black", "black")) +
#'   scale_linewidth_manual(values = c(0.9, 1)) +
#'   scale_linetype_manual(values = c("solid", "solid"))
#'
#' # Change names through labeller (first way)
#' custom_labels <- c("psy1" = "new_name_for_psy1", "psy2" = "new_name_for_psy2")
#' autoplot(rsim_data, labeller = labeller(.default = label_value, id = as_labeller(custom_labels)))
#'
#' # Change names through labeller (second way)
#' custom_labels2 <- series_names(rsim_data)
#' names(custom_labels2) <- custom_labels2
#' custom_labels2[c(3, 5)] <- c("Evans", "Blanchard")
#' autoplot(rsim_data, labeller = labeller(id = custom_labels2))
#'
#' # Or change names before plotting
#' series_names(rsim_data) <- LETTERS[1:5]
#' autoplot(rsim_data)
#'
#' # Titles and axis labels
#' autoplot(rsim_data, labs = list(
#'   title = "Explosive episodes in the simulated series",
#'   subtitle = "BSADF statistic against its 95% critical value",
#'   x = "Date"
#' ))
#'
#' # Change Theme options
#' autoplot(rsim_data) +
#'   theme(legend.position = "right")
#' }
autoplot.radf_obj <- function(
  object,
  cv = NULL,
  sig_lvl = 95,
  option = c("gsadf", "sadf"),
  min_duration = 0L,
  select_series = NULL,
  nonrejected = FALSE,
  shade_opt = shade(),
  trunc = TRUE,
  display = c("statistic", "series", "both"),
  labs = NULL,
  include_negative = "DEPRECATED",
  ...
) {
  deprecate_arg_warn(include_negative, nonrejected)
  if (!identical(include_negative, "DEPRECATED")) {
    nonrejected <- include_negative
  }
  option <- match.arg(option)
  display <- match.arg(display)
  if (display == "series" && inherits(shade_opt, "exceedance_shade")) {
    stop_glue(
      "shade_exceedance() fills against the critical value, which display = \"series\" ",
      "does not draw; use display = \"statistic\" or \"both\", or shade()."
    )
  }
  sel <- plot_selection(object, cv, sig_lvl, option, select_series, nonrejected)
  cv <- sel$cv
  series <- sel$series
  filter_option <- sel$filter_option
  if (display != "statistic" && is_sb(cv)) {
    stop_glue(
      "A panel has no single series to draw; use display = \"statistic\" ",
      "with panel critical values."
    )
  }

  dots <- rlang::dots_list(...)
  # droplevels: a layer without `panel` (the bands) is crossed with every level
  # of `id` when facets are built, so unused levels would add empty facets
  plot_wide <- augment_join(object, cv, trunc = trunc) %>%
    filter(id %in% series, sig == sig_lvl, stat == filter_option) %>%
    droplevels()
  # In display = "both" every layer carries `panel`, so each one lands in its
  # own row of facets; layers without it (the shaded bands) repeat in both.
  panel_of <- function(d, which) {
    if (display == "both") {
      d$panel <- factor(which, c("series", "statistic"))
    }
    d
  }

  # A single view keeps its data and mapping on the plot itself, so layers
  # added with `+` inherit them; "both" mixes two data sets, one per layer.
  series_data <- panel_of(plot_wide, "series")
  stat_data <- panel_of(
    pivot_longer(plot_wide, cols = c("tstat", "crit"), names_to = "tstat_crit"),
    "statistic"
  )
  stat_aes <- aes(index, value, col = tstat_crit, linewidth = tstat_crit, linetype = tstat_crit)
  series_line <- geom_line(aes(index, data), colour = "#16181b", linewidth = 0.55, na.rm = TRUE)
  gg <- switch(
    display,
    statistic = ggplot(stat_data, stat_aes) + geom_line(),
    series = ggplot(series_data, aes(index, data)) + series_line,
    both = ggplot() +
      geom_line(
        data = series_data,
        aes(index, data),
        colour = "#16181b",
        linewidth = 0.55,
        na.rm = TRUE
      ) +
      geom_line(data = stat_data, stat_aes)
  )
  gg <- gg + scale_exuber_manual() + theme_exuber()

  gg <- gg +
    na_pad_layer(na_pad_rects(get_valid_range(object), index(object, trunc = FALSE), series))

  all_negative <- all(
    series %in% diagnostics(object, cv, option = option, sig_lvl = sig_lvl)$negative
  )
  if (!is.null(shade_opt) && !all_negative) {
    ds_data <- tidy(datestamp(
      object,
      cv,
      sig_lvl = sig_lvl,
      option = option,
      nonrejected = nonrejected
    )) %>%
      filter(id %in% series) %>%
      droplevels()
    gg <- if (inherits(shade_opt, "exceedance_shade")) {
      gg + shade_opt(panel_of(plot_wide, "statistic"), ds_data, min_duration)
    } else {
      gg + shade_opt(ds_data, min_duration, is_sb(cv), plot_wide, display)
    }
  }

  # One y scale for the statistic, so peaks compare across series; series
  # levels differ, so any facet that shows them gets its own y scale.
  scales <- dots$scales %||% if (display == "statistic") "free_x" else "free"
  dots$scales <- NULL
  if (display == "both") {
    stat_name <- c(bsadf = "BSADF", badf = "BADF", bsadf_panel = "Panel BSADF")[[filter_option]]
    one <- length(series) == 1
    labeller <- dots$labeller %||%
      function(labels) {
        id <- if (one) rep("Series", nrow(labels)) else as.character(labels$id)
        list(ifelse(labels$panel == "series", id, stat_name))
      }
    dots$labeller <- NULL
    facets <- if (one) ~panel else ~ id + panel
    # Two rows per series, filled column by column, so each series sits above
    # its statistic. At most three series to a row, spread evenly.
    k <- length(series)
    ncol <- dots$ncol %||% ceiling(k / ceiling(k / 3))
    dots$ncol <- NULL
    dots$nrow <- NULL
    gg <- gg +
      do.call(
        facet_wrap,
        c(
          list(
            facets,
            scales = scales,
            labeller = labeller,
            dir = "v",
            nrow = 2L * ceiling(k / ncol)
          ),
          dots
        )
      )
    if (one) {
      gg <- gg + ggtitle(series)
    }
  } else if (length(series) > 1) {
    gg <- gg + do.call(facet_wrap, c(list(~id, scales = scales), dots))
  } else {
    gg <- gg + ggtitle(series)
  }
  add_labs(gg, labs)
}

add_labs <- function(gg, labs) {
  if (is.null(labs)) {
    return(gg)
  }
  if (!is.list(labs) || is.null(names(labs)) || any(names(labs) == "")) {
    stop_glue("`labs` must be a named list, such as list(title = \"...\", x = \"Date\").")
  }
  # theme_exuber() hides axis titles; show only the ones asked for
  axes <- list(axis.title = element_text(colour = "#555a62", size = rel(0.85)))
  if (is.null(labs$x)) {
    axes$axis.title.x <- element_blank()
  }
  if (is.null(labs$y)) {
    axes$axis.title.y <- element_blank()
  }
  gg <- gg + do.call(ggplot2::labs, labs)
  if (any(c("x", "y") %in% names(labs))) {
    gg <- gg + do.call(theme, axes)
  }
  gg
}

#' @rdname autoplot.radf_obj
#' @inheritParams datestamp
#' @param fill The shade color for the episodes with a positive \code{Signal}, an
#' explosive rise (see \code{\link{datestamp}}). The default is red.
#' @param fill_negative The shade color for the episodes with a negative
#' \code{Signal}, an explosive fall. The default is blue, because the test
#' statistic is the same for a series and its mirror image and the color is the
#' only mark of the direction. A panel has no \code{Signal}, and all its
#' episodes use \code{fill}.
#' @param fill_ongoing The shade color for the episodes that are still running at
#' the end of the sample. When it is \code{NULL} (the default), those episodes
#' take the color of their \code{Signal}.
#'
#' @param opacity The opacity of the shade color (alpha).
#' @param highlight If TRUE (the default), \code{autoplot} also draws the
#' statistic in the color of its episode wherever it is above the critical value
#' inside a dated episode. The color switches at the crossing itself, found by
#' linear interpolation between the two observations around it.
#' With \code{display = "series"} or \code{"both"}, the series is also drawn in
#' that color over the whole episode.
#' @param col The color of the statistic above the critical value inside an
#' episode with a positive \code{Signal}, and of the series over that episode.
#' It is the same red as \code{fill} unless you set it.
#' @param col_negative The same for an episode with a negative \code{Signal}.
#' It follows \code{fill_negative} unless you set it.
#' @export
shade <- function(
  fill = "#c93a1b",
  fill_negative = "#3b5b92",
  fill_ongoing = NULL,
  opacity = 0.1,
  highlight = TRUE,
  col = fill,
  col_negative = fill_negative,
  ...
) {
  force(col)
  force(col_negative)
  function(ds_data, min_duration, is_panel, plot_wide = NULL, display = "statistic") {
    ds_data <- episode_edges(filter(ds_data, Duration >= min_duration), plot_wide)
    hl <- if (highlight && !is.null(plot_wide)) {
      episode_highlight(plot_wide, ds_data, is_panel, col, col_negative, fill_ongoing, display)
    }

    if (is_panel) {
      ds_pos <- ds_data
      ds_neg <- ds_data[0, ]
    } else {
      ds_pos <- filter(ds_data, Signal == "positive")
      ds_neg <- filter(ds_data, Signal == "negative")
    }

    if (!is.null(fill_ongoing)) {
      ds_pos <- filter(ds_pos, !Ongoing)
      ds_neg <- filter(ds_neg, !Ongoing)
    }

    any_pos <- nrow(ds_pos) > 0
    x1 <- ds_pos %>%
      geom_rect(
        data = .,
        inherit.aes = FALSE,
        fill = fill,
        alpha = opacity,
        aes(xmin = lo, xmax = hi, ymin = -Inf, ymax = +Inf),
        ...
      )

    any_neg <- nrow(ds_neg) > 0
    x2 <- ds_neg %>%
      geom_rect(
        data = .,
        inherit.aes = FALSE,
        fill = fill_negative,
        alpha = opacity,
        aes(xmin = lo, xmax = hi, ymin = -Inf, ymax = +Inf),
        ...
      )

    if (!is.null(fill_ongoing)) {
      any_ongoing <- any(ds_data$Ongoing)
      x3 <- filter(ds_data, Ongoing) %>%
        geom_rect(
          data = .,
          inherit.aes = FALSE,
          fill = fill_ongoing,
          alpha = opacity,
          aes(xmin = lo, xmax = hi, ymin = -Inf, ymax = +Inf),
          ...
        )
    } else {
      any_ongoing <- x3 <- NULL
    }

    c(
      list(
        any_pos %NULL% x1,
        any_neg %NULL% x2,
        any_ongoing %NULL% x3
      ),
      hl
    )
  }
}

# The band of an episode runs between the two crossings of the critical value,
# found by the same linear interpolation as the highlight, so it starts and ends
# where the colored statistic does and not at the next whole observation. An
# edge stays on its observation when there is no crossing to find: an episode
# that starts at the first observation, or one still running at the end.
# Adds the columns `lo` and `hi`, in the class of the index.
episode_edges <- function(ds_data, plot_wide) {
  ds_data$lo <- ds_data$Start
  ds_data$hi <- ds_data$End
  if (is.null(plot_wide) || nrow(ds_data) == 0) {
    return(ds_data)
  }
  cross <- function(x0, x1, g0, g1) x0 - g0 * (x1 - x0) / (g1 - g0)
  edges <- vapply(
    seq_len(nrow(ds_data)),
    function(i) {
      g <- plot_wide[
        as.character(plot_wide$id) == as.character(ds_data$id[i]) &
          !is.na(plot_wide$tstat) &
          !is.na(plot_wide$crit),
      ]
      x <- as.numeric(g$index)
      gap <- g$tstat - g$crit
      s <- as.numeric(ds_data$Start[i])
      e <- as.numeric(ds_data$End[i])
      j <- match(s, x)
      k <- match(e, x)
      lo <- if (!is.na(j) && j > 1 && gap[j - 1] <= 0 && gap[j] > 0) {
        cross(x[j - 1], x[j], gap[j - 1], gap[j])
      } else {
        s
      }
      hi <- if (!is.na(k) && k > 1 && gap[k - 1] > 0 && gap[k] <= 0) {
        cross(x[k - 1], x[k], gap[k - 1], gap[k])
      } else {
        e
      }
      c(lo, hi)
    },
    numeric(2)
  )
  as_index <- function(v) {
    if (inherits(plot_wide$index, "Date")) as.Date(v, origin = "1970-01-01") else v
  }
  ds_data$lo <- as_index(edges[1, ])
  ds_data$hi <- as_index(edges[2, ])
  ds_data
}

# The lines drawn in the color of each dated episode: the statistic where it is
# at or above the critical value (display "statistic" or "both"), and the
# series over the whole episode (display "series" or "both"). In the statistic,
# a crossing point is inserted between every pair of observations where
# tstat - crit changes sign, so the colored line starts and ends on the
# critical value rather than at the next observation. One geom_line layer per
# color and panel.
episode_highlight <- function(
  plot_wide,
  ds_data,
  is_panel,
  fill,
  fill_negative,
  fill_ongoing,
  display = "statistic"
) {
  if (nrow(ds_data) == 0) {
    return(NULL)
  }
  col <- if (is_panel) {
    rep(fill, nrow(ds_data))
  } else {
    ifelse(ds_data$Signal == "negative", fill_negative, fill)
  }
  if (!is.null(fill_ongoing)) {
    col[ds_data$Ongoing] <- fill_ongoing
  }
  is_date <- inherits(plot_wide$index, "Date")
  as_index <- function(x) if (is_date) as.Date(x, origin = "1970-01-01") else x

  one_episode <- function(i, which) {
    g <- plot_wide[as.character(plot_wide$id) == as.character(ds_data$id[i]), ]
    x <- as.numeric(g$index)
    start <- as.numeric(ds_data$Start[i])
    end <- as.numeric(ds_data$End[i])
    if (which == "series") {
      # between the edges of the band, with the series interpolated at each edge
      lo <- as.numeric(ds_data$lo[i])
      hi <- as.numeric(ds_data$hi[i])
      ok <- !is.na(g$data)
      xx <- sort(unique(c(lo, x[ok & x > lo & x < hi], hi)))
      yy <- stats::approx(x[ok], g$data[ok], xout = xx)$y
    } else {
      ok <- !is.na(g$tstat) & !is.na(g$crit)
      g <- g[ok, ]
      x <- x[ok]
      gap <- g$tstat - g$crit
      k <- which(sign(gap[-1]) * sign(gap[-length(gap)]) < 0)
      xc <- x[k] - gap[k] * (x[k + 1] - x[k]) / (gap[k + 1] - gap[k])
      yc <- g$crit[k] + (xc - x[k]) * (g$crit[k + 1] - g$crit[k]) / (x[k + 1] - x[k])
      xx <- c(x, xc)
      yy <- c(g$tstat, yc)
      above <- c(gap >= 0, rep(TRUE, length(k)))
      o <- order(xx)
      xx <- xx[o]
      yy <- ifelse(above[o], yy[o], NA)
      # from just after the last observation before Start, so the crossing
      # that opens the episode is kept, to End, the first date back below
      lower <- max(c(-Inf, x[x < start]))
      keep <- xx > lower & xx <= end
      xx <- xx[keep]
      yy <- yy[keep]
    }
    if (length(xx) == 0) {
      return(NULL)
    }
    d <- data.frame(id = ds_data$id[i], index = as_index(xx), value = yy, episode = i, col = col[i])
    if (display == "both") {
      d$panel <- factor(which, c("series", "statistic"))
    }
    d
  }

  which <- switch(
    display,
    statistic = "statistic",
    series = "series",
    both = c("series", "statistic")
  )
  layers <- lapply(which, function(w) {
    hl <- do.call(rbind, lapply(seq_len(nrow(ds_data)), one_episode, which = w))
    if (is.null(hl)) {
      return(NULL)
    }
    lapply(split(hl, hl$col), function(d) {
      geom_line(
        data = d,
        aes(index, value, group = episode),
        inherit.aes = FALSE,
        colour = d$col[1],
        linewidth = 0.8,
        na.rm = TRUE
      )
    })
  })
  unlist(layers, recursive = FALSE)
}

# Adds a row at every point where the statistic crosses the critical value,
# found by linear interpolation between the two observations around it, with
# both set to the value there. A ribbon from the critical value to
# max(statistic, critical value) then meets the statistic line exactly at the
# crossing. Without these rows its top edge runs straight from the critical
# value at the last observation below to the statistic at the first one above,
# and spills outside the two lines.
with_crossings <- function(plot_wide) {
  is_date <- inherits(plot_wide$index, "Date")
  parts <- lapply(split(plot_wide, as.character(plot_wide$id)), function(g) {
    g <- g[order(g$index), ]
    gap <- g$tstat - g$crit
    n <- length(gap)
    k <- which(sign(gap[-1]) * sign(gap[-n]) < 0)
    if (length(k) == 0) {
      return(g)
    }
    x <- as.numeric(g$index)
    f <- gap[k] / (gap[k] - gap[k + 1])
    xc <- x[k] + f * (x[k + 1] - x[k])
    yc <- g$crit[k] + f * (g$crit[k + 1] - g$crit[k])
    add <- g[k, ]
    add$index <- if (is_date) as.Date(xc, origin = "1970-01-01") else xc
    add$tstat <- yc
    add$crit <- yc
    out <- rbind(g, add)
    out[order(out$index), ]
  })
  do.call(rbind, parts)
}

#' @rdname autoplot.radf_obj
#' @export
shade_exceedance <- function(fill = "#c93a1b", fill_negative = "#3b5b92", opacity = 0.8, ...) {
  fn <- function(plot_wide, ds_data, min_duration) {
    ds_data <- filter(ds_data, Duration >= min_duration)
    plot_wide <- with_crossings(plot_wide)
    # A panel has no Signal, and all its episodes are filled as rises.
    negative <- if (is.null(ds_data$Signal)) {
      logical(nrow(ds_data))
    } else {
      ds_data$Signal == "negative"
    }
    # Fill only inside dated episodes, so that min_duration and the
    # rejection gate of datestamp() apply as they do for shade().
    inside <- function(rows) {
      out <- logical(nrow(plot_wide))
      for (i in rows) {
        out <- out |
          (as.character(plot_wide$id) == as.character(ds_data$id[i]) &
            plot_wide$index >= ds_data$Start[i] &
            plot_wide$index <= ds_data$End[i])
      }
      out
    }
    ribbon <- function(rows, colour) {
      d <- plot_wide
      d$top <- ifelse(inside(rows), pmax(d$tstat, d$crit), d$crit)
      geom_ribbon(
        data = d,
        aes(x = index, ymin = crit, ymax = top),
        inherit.aes = FALSE,
        fill = colour,
        alpha = opacity,
        na.rm = TRUE,
        ...
      )
    }
    # The rises come last, so the fill of a plot without falls is its last layer.
    c(
      if (any(negative)) list(ribbon(which(negative), fill_negative)),
      list(ribbon(which(!negative), fill))
    )
  }
  structure(fn, class = c("exceedance_shade", "function"))
}

# Rectangles marking each series' leading/trailing NA-padded region (an
# uneven panel, see na_edges()) for background shading in autoplot.
# NULL if there is no padding (the common case) or no valid_range info.
na_pad_rects <- function(valid_range, idx, snames) {
  if (is.null(valid_range)) {
    return(NULL)
  }
  snames <- intersect(snames, colnames(valid_range))
  if (length(snames) == 0) {
    return(NULL)
  }
  n <- length(idx)
  rows <- lapply(snames, function(nm) {
    start <- valid_range["start", nm]
    end <- valid_range["end", nm]
    out <- list()
    if (start > 1) {
      out$lead <- data.frame(id = nm, xmin = idx[1], xmax = idx[start - 1])
    }
    if (end < n) {
      out$trail <- data.frame(id = nm, xmin = idx[end + 1], xmax = idx[n])
    }
    out
  })
  rects <- do.call(rbind, unlist(rows, recursive = FALSE))
  if (is.null(rects) || nrow(rects) == 0) {
    return(NULL)
  }
  rects
}

na_pad_layer <- function(pad_rects) {
  if (is.null(pad_rects)) {
    return(NULL)
  }
  geom_rect(
    data = pad_rects,
    inherit.aes = FALSE,
    fill = "grey80",
    alpha = 0.4,
    aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf)
  )
}

# Series selection for autoplot.radf_obj(). The
# caller resolves `option` with match.arg(). Returns the critical values, the
# series to draw and the statistic (`stat`) to filter on.
plot_selection <- function(object, cv, sig_lvl, option, select_series, nonrejected) {
  cv <- cv %||% retrieve_crit(object)
  assert_class(cv, "radf_cv")
  snames <- series_names(object)
  assert_sig_lvl(sig_lvl)

  if (is_sb(cv)) {
    if (!is.null(select_series)) {
      stop_glue(
        "argument 'select_series' have to be set to NULL ",
        "when cv is of class 'sb_cv'"
      )
    }
    filter_option <- "bsadf_panel"
    select_series <- "panel"
  } else {
    filter_option <- if (option == "gsadf") "bsadf" else "badf"
  }

  pos_series <- if (nonrejected) {
    if (is_sb(cv)) "panel" else snames
  } else {
    diagnostics_internal(object, cv, option = option, sig_lvl = sig_lvl)$positive
  }

  if (is.numeric(select_series)) {
    select_series <- snames[select_series]
  }
  sel_series <- select_series %||% snames
  not_exist <- sel_series %ni% c(snames, "panel")
  if (any(not_exist)) {
    stop_glue("The series '{sel_series[not_exist][1]}' doesn't exist.") # only the first
  }
  series <- intersect(pos_series, sel_series)
  if (length(series) == 0) {
    stop_glue(
      "None of the selected series rejects the null hypothesis; ",
      "set 'nonrejected = TRUE' to plot them."
    )
  }
  list(cv = cv, series = series, filter_option = filter_option)
}

# Shared plotting helpers for the dating_* autoplot methods below: these
# classes don't carry a radf_obj-shaped statistic sequence, so they don't fit
# augment_join()'s pipeline, but they do carry the original series (via a
# `mat` attribute, the same convention radf() itself uses) and one or more
# named breakpoints/episodes to mark on it.

# A named-character-vector-per-breakpoint-type set (e.g.
# `origination = c(series1 = "12", series2 = NA)`) into one tidy
# id/label/at table, "at" converted to the index's own type (Date or
# numeric) so it lines up with a Date or numeric x-axis. NA breakpoints
# (a series with no detected episode) are dropped.
breaks_tbl <- function(idx, ...) {
  dots <- list(...)
  is_date <- lubridate::is.Date(idx)
  purrr::imap_dfr(dots, function(vals, label) {
    tibble(
      id = names(vals),
      label = label,
      at = if (is_date) as.Date(unname(vals)) else as.numeric(unname(vals))
    )
  }) %>%
    tidyr::drop_na(at)
}

# A plain series-vs-index line (faceted by series when there is more than
# one), with dashed vertical lines at `breaks` (see breaks_tbl()) -- the
# shared shape behind autoplot.dating_hls_obj/dating_hlw_obj/dating_knp_obj/
# dating_pdc_obj.
autoplot_series_breaks <- function(mat, idx, breaks = NULL, title = NULL) {
  snames <- colnames(mat)
  df <- as.data.frame(mat) %>%
    mutate(index = idx) %>%
    pivot_longer(cols = all_of(snames), names_to = "id", values_to = "value") %>%
    mutate(id = factor(id, levels = snames))

  gg <- ggplot(df, aes(index, value)) +
    geom_line() +
    theme_exuber() +
    theme(legend.position = "bottom", legend.title = element_blank())

  if (!is.null(breaks) && nrow(breaks) > 0) {
    breaks <- mutate(breaks, id = factor(id, levels = snames))
    gg <- gg + geom_vline(data = breaks, aes(xintercept = at, color = label, linetype = label))
  }

  if (length(snames) > 1) {
    gg + facet_wrap(~id, scales = "free")
  } else {
    gg + ggtitle(title %||% snames)
  }
}

# A statistic path vs. its (flat or time-varying) boundary, with an
# optional vertical marker for a training-window end and/or a detected
# alarm -- the shared shape behind autoplot.monitor_obj/monitor_cusum_obj/
# monitor_quantile_obj/monitor_lbi_obj/ssu_test_obj.
autoplot_stat_boundary <- function(pos, stat, boundary, vlines = NULL, ylab = "statistic") {
  snames <- colnames(stat)
  df <- tibble(
    index = rep(pos, length(snames)),
    id = rep(snames, each = length(pos)),
    stat = c(stat)
  ) %>%
    mutate(id = factor(id, levels = snames))

  if (is.matrix(boundary)) {
    df$boundary <- c(boundary)
  } else if (!is.null(names(boundary))) {
    df <- full_join(
      df,
      tibble(id = factor(names(boundary), levels = snames), boundary = unname(boundary)),
      by = "id"
    )
  } else {
    # A scalar (one flat value for every series) or a length(pos) vector (one
    # value per time step, shared identically across every series' block) --
    # either way, tibble's `$<-` requires an exact-length RHS, unlike base
    # data.frame's more permissive recycling, so replicate explicitly.
    df$boundary <- rep(boundary, length.out = nrow(df))
  }

  gg <- df %>%
    tidyr::pivot_longer(c(stat, boundary), names_to = "series", values_to = "value") %>%
    ggplot(aes(index, value, color = series, linetype = series)) +
    geom_line() +
    scale_color_manual(values = c(stat = "black", boundary = "red")) +
    scale_linetype_manual(values = c(stat = 1, boundary = 2)) +
    labs(y = ylab) +
    theme_exuber() +
    theme(legend.position = "bottom", legend.title = element_blank())

  if (!is.null(vlines) && nrow(vlines) > 0) {
    vlines <- mutate(vlines, id = factor(id, levels = snames))
    # A fixed linetype for each line: the manual linetype scale above has
    # values only for stat and boundary, so mapping `label` to it drew nothing.
    gg <- gg +
      geom_vline(
        data = vlines,
        aes(xintercept = at),
        linetype = ifelse(vlines$label == "alarm", "solid", "dotted"),
        color = "grey40"
      )
  }

  if (length(snames) > 1) {
    gg + facet_wrap(~id, scales = "free")
  } else {
    gg + ggtitle(snames)
  }
}

# A per-series bar (stat) against its critical value(s) -- the shared shape
# behind autoplot.lbi_test_obj/quantile_test_obj/ssu_test_obj (when plotted
# as a single summary rather than a full recursive path).
autoplot_stat_bar <- function(stat, crit, detected = NULL, ylab = "statistic") {
  snames <- names(stat)
  df <- tibble(id = factor(snames, levels = snames), stat = unname(stat))
  df$detected <- if (is.null(detected)) unname(stat) > crit else unname(detected)

  gg <- ggplot(df, aes(id, stat, fill = detected)) +
    geom_col(width = 0.5) +
    scale_fill_manual(values = c(`TRUE` = "tomato", `FALSE` = "grey70")) +
    labs(y = ylab, x = NULL) +
    theme_exuber() +
    theme(legend.position = "none")

  if (length(crit) == 1) {
    gg + geom_hline(yintercept = crit, color = "red", linetype = 2)
  } else {
    gg +
      geom_point(
        data = tibble(id = factor(snames, levels = snames), crit = unname(crit)),
        aes(id, crit),
        inherit.aes = FALSE,
        color = "red",
        shape = 4,
        size = 3
      )
  }
}

#' Exuber scale and theme functions
#'
#' `scale_exuber_manual` sets the color, linewidth and linetype in the mappings of
#' `autoplot.radf_obj`. `theme_exuber` is a complete theme that controls all
#' non-data display.
#'
#' @param color_values a set of color values to map data values to.
#' @param linetype_values a set of linetype values to map data values to.
#' @param linewidth_values a set of linewidth values to map data values to.
#' @param size_values `r lifecycle::badge("deprecated")` use `linewidth_values`.
#'
#' @return A list of three ggplot2 scales (`scale_exuber_manual`) or a ggplot2
#' theme object (`theme_exuber`), which you add to a plot with `+`.
#'
#' @importFrom ggplot2 scale_color_manual scale_linewidth_manual scale_linetype_manual
#' @export
#' @examples
#' rsim <- radf(sim_psy1(100))
#' autoplot(rsim, cv = radf_mc_cv(100, nrep = 100)) +
#'   scale_exuber_manual(color_values = c("black", "black")) +
#'   theme_exuber(base_size = 9)
scale_exuber_manual <- function(
  color_values = c("#66717e", "#16181b"),
  linetype_values = c("22", "solid"),
  linewidth_values = c(0.45, 0.55),
  size_values = "DEPRECATED"
) {
  deprecate_arg_warn(size_values, linewidth_values)
  if (!identical(size_values, "DEPRECATED")) {
    linewidth_values <- size_values
  }
  list(
    scale_color_manual(values = color_values),
    scale_linewidth_manual(values = linewidth_values),
    scale_linetype_manual(values = linetype_values)
  )
}

#' @rdname scale_exuber_manual
#' @inheritParams ggplot2::theme_bw
#' @importFrom ggplot2 `%+replace%`
#' @export
theme_exuber <- function(
  base_size = 11,
  base_family = "",
  base_line_size = base_size / 22,
  base_rect_size = base_size / 22
) {
  half_line <- base_size / 2
  theme_grey(
    base_size = base_size,
    base_family = base_family,
    base_line_size = base_line_size,
    base_rect_size = base_rect_size
  ) %+replace%
    theme(
      panel.grid.minor = element_blank(),
      strip.background = element_blank(),
      axis.title = element_blank(),
      legend.title = element_blank(),
      legend.position = "none"
    ) +
    theme(
      legend.key = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA),
      panel.border = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_line(colour = "#e9e7e1", linewidth = 0.35),
      panel.spacing = unit(1.5, "lines"),
      axis.ticks = element_blank(),
      axis.text = element_text(colour = "#555a62", size = rel(0.85)),
      plot.title = element_text(colour = "#16181b", face = "bold"),
      plot.subtitle = element_text(colour = "#555a62"),
      plot.caption = element_text(colour = "#a3a8af", size = rel(0.75)),
      strip.text.x = element_text(
        face = "bold",
        colour = "#16181b",
        hjust = 0,
        vjust = 1,
        margin = margin(b = half_line)
      )
    )
}

# datestamp ---------------------------------------------------------------

#' Plotting a `ds_radf` object
#'
#' Takes a `ds_radf` object, the output of \code{\link{datestamp}}, and draws
#' one row (lane) for each series with its dated episodes. An explosive rise
#' (a positive \code{Signal}) is red and an explosive fall is blue. An episode
#' that is still running at the end of the sample ends in an arrow. A series
#' with no episode, kept by \code{datestamp(..., nonrejected = TRUE)}, gets an
#' empty lane that says so.
#'
#' @name autoplot.ds_radf
#'
#' @param object An object of class \code{ds_radf}. The output of \code{\link{datestamp}}
#' @param trunc Whether to remove the period of the minimum window from the plot (default = TRUE).
#' @param style How to draw the episodes. \code{"range"} (the default) draws
#' each episode as a range with end caps, a dot at its peak and its length in
#' periods above it when the range is wide enough to hold the number.
#' \code{"bar"} draws each episode as a plain bar with a dot at its peak.
#' \code{"heatmap"} draws one cell for each date inside an episode, colored more
#' strongly the further the statistic is above its critical value, so it shows
#' when the evidence for explosiveness is strongest. It needs a
#' \code{datestamp()} result with critical values, so it does not work with
#' \code{option = "svadf"}. \code{"original"} is the plot of exuber 1.x: plain
#' grey bars on \code{theme_bw()}, the same grey for rises and falls, with no
#' peak, length or arrow. \code{col}, \code{col_negative} and \code{col_peak}
#' still apply.
#' @inheritParams autoplot.radf_obj
#' @param ... Further arguments for the episode layer: \code{col} (the
#' colour of the episodes with a positive \code{Signal}, default red),
#' \code{col_negative} (episodes with a negative \code{Signal}, default blue),
#' \code{col_ongoing} (episodes still running at the end of the sample; by
#' default they keep the colour of their \code{Signal}), \code{col_peak} (the
#' colour of the marker at the \code{Peak} of each episode; \code{NULL} draws no
#' marker, and a panel has no \code{Peak}) and \code{linewidth} (the thickness
#' of the bars).
#' @export
#'
#' @return \link[ggplot2]{ggplot}
#'
#' @examples
#' \donttest{
#' ds <- datestamp(radf(sim_data_wdate))
#'
#' autoplot(ds)
#' autoplot(ds, style = "bar")
#' autoplot(ds, style = "heatmap")
#' autoplot(ds, style = "original")
#'
#' # Every series, including those with no episode
#' autoplot(datestamp(radf(sim_data_wdate), nonrejected = TRUE))
#'
#' # Titles and labels; `alpha` names the heatmap legend
#' autoplot(ds, style = "heatmap", labs = list(
#'   title = "Dated explosive episodes",
#'   caption = "95% Monte Carlo critical values",
#'   alpha = "BSADF minus critical value"
#' ))
#'
#' # One colour for rises and falls, and no peak marker
#' autoplot(ds, col = "black", col_negative = "black", col_peak = NULL)
#' }
autoplot.ds_radf <- function(
  object,
  trunc = TRUE,
  style = c("range", "bar", "heatmap", "original"),
  labs = NULL,
  ...
) {
  stopifnot(is.logical(trunc))
  style <- match.arg(style)
  lanes <- if (attr(object, "panel")) "panel" else names(object)
  idx <- index(object, trunc = trunc)
  pad_rects <- na_pad_rects(get_valid_range(object), idx, lanes)

  gg <- ggplot() +
    na_pad_layer(pad_rects) +
    if (style != "original") {
      geom_hline(yintercept = seq_along(lanes), colour = "#e9e7e1", linewidth = 0.35)
    }
  gg <- gg +
    geom_ds_segment(object, trunc = trunc, style = style, ...) +
    scale_y_discrete(limits = rev(lanes), drop = FALSE)
  if (style == "original") {
    # the plot of exuber 1.x: theme_bw() with bold series names on the left
    gg <- gg +
      theme_bw() +
      theme(
        axis.title = element_blank(),
        axis.text.y = element_text(face = "bold", size = 8, hjust = 0),
        legend.position = "none",
        panel.grid.major.y = element_blank()
      )
    return(add_labs(gg, labs))
  }
  gg <- gg +
    theme_exuber() +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.major.x = element_line(colour = "#e9e7e1", linewidth = 0.35),
      axis.text.y = element_text(colour = "#16181b", size = rel(1), hjust = 1),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_text(colour = "#555a62", size = rel(0.85)),
      legend.key.height = unit(5, "pt"),
      legend.key.width = unit(28, "pt")
    )
  add_labs(gg, labs)
}

geom_ds_segment <- function(
  object,
  trunc = TRUE,
  style = "range",
  col = if (style == "original") "grey75" else "#c93a1b",
  linewidth = if (style %in% c("bar", "original")) 3 else 2,
  col_negative = if (style == "original") col else "#3b5b92",
  col_ongoing = NULL,
  col_peak = if (style == "original") NULL else "#16181b"
) {
  is_panel <- get_panel(object)
  idx <- index(object, trunc = trunc)
  scale_custom <- if (lubridate::is.Date(idx)) scale_x_date else scale_x_continuous
  span <- as.numeric(idx[length(idx)]) - as.numeric(idx[1L])
  # room on the right for the arrow of an ongoing episode
  arrow_len <- 0.025 * span
  # a heatmap cell is centred on its date, so the first one needs half a period
  # of room on the left
  width <- stats::median(diff(as.numeric(idx)))
  lo <- if (style == "heatmap") idx[1L] - width / 2 else idx[1L]
  hi <- if (style == "original") idx[length(idx)] else idx[length(idx)] + arrow_len * 1.3
  x_scale <- scale_custom(
    limits = c(lo, hi),
    expand = expansion(mult = c(0.01, 0.01))
  )

  ds <- tidy(object)
  ds$id <- as.character(ds$id)
  ds$col <- if (is_panel) col else ifelse(ds$Signal == "negative", col_negative, col)
  if (!is.null(col_ongoing)) {
    ds$col[ds$Ongoing] <- col_ongoing
  }
  lanes <- if (is_panel) "panel" else names(object)
  none <- setdiff(lanes, ds$id)

  no_episode <- if (length(none) > 0) {
    annotate(
      "text",
      x = idx[1L],
      y = none,
      label = paste0("no episode at ", attr(object, "sig_lvl") %||% 95, "%"),
      hjust = 0,
      size = 3,
      colour = "#a3a8af",
      fontface = "italic"
    )
  }
  ongoing <- if (any(ds$Ongoing) && style != "original") {
    on <- ds[ds$Ongoing, ]
    # in a heatmap the last cell is centred on End, so the arrow starts after it
    on$from <- on$End + if (style == "heatmap") width / 2 else 0
    geom_segment(
      data = on,
      aes(x = from, xend = from + arrow_len, y = id, yend = id),
      colour = on$col,
      linewidth = linewidth / 2,
      arrow = arrow(length = unit(5, "pt"), type = "closed")
    )
  }
  peaks <- if (!is.null(col_peak) && !is_panel && nrow(ds) > 0 && style != "heatmap") {
    geom_point(
      data = ds,
      aes(x = Peak, y = id),
      shape = 21,
      fill = "white",
      colour = col_peak,
      size = 1.6,
      stroke = 0.6
    )
  }

  if (style == "heatmap") {
    ex <- attr(object, "exceedance")
    if (is.null(ex)) {
      stop_glue(
        "style = \"heatmap\" needs the distance of the statistic from its critical ",
        "value, which this datestamp() result does not carry (option = \"svadf\" ",
        "has no critical value). Use style = \"range\" or \"bar\"."
      )
    }
    ex <- ex[ex$index %in% idx, ]
    cells <- do.call(
      rbind,
      lapply(seq_len(nrow(ds)), function(i) {
        cell <- ex[
          ex$id == ds$id[i] &
            ex$index >= ds$Start[i] &
            # End is the first date back below the critical value, except in an
            # ongoing episode, where it is the last date of the sample
            (ex$index < ds$End[i] | (ds$Ongoing[i] & ex$index == ds$End[i])),
        ]
        if (nrow(cell) == 0) {
          return(NULL)
        }
        cell$col <- ds$col[i]
        cell
      })
    )
    ground <- data.frame(id = lanes, x = idx[1L] + (idx[length(idx)] - idx[1L]) / 2)
    layers <- list(
      geom_tile(
        data = ground,
        aes(x = x, y = id),
        width = span + width,
        height = 0.6,
        fill = "#f3f2ee"
      ),
      if (!is.null(cells)) {
        lapply(split(cells, cells$col), function(d) {
          geom_tile(
            data = d,
            aes(x = index, y = id, alpha = pmax(gap, 0)),
            width = width,
            height = 0.6,
            fill = d$col[1]
          )
        })
      },
      ongoing,
      scale_alpha_continuous(
        range = c(0.25, 1),
        name = "Statistic minus critical value",
        guide = guide_legend(override.aes = list(fill = col))
      )
    )
  } else {
    caps <- if (style == "range" && nrow(ds) > 0) {
      geom_errorbar(
        data = ds,
        aes(xmin = Start, xmax = End, y = id),
        orientation = "y",
        width = 0.28,
        linewidth = 0.7,
        colour = ds$col
      )
    }
    # ponytail: a duration is printed only when its range is at least 4% of the
    # sample wide, a fixed share that keeps numbers from colliding; the full
    # table is tidy(object)
    durations <- if (style == "range" && nrow(ds) > 0) {
      wide <- ds[as.numeric(ds$End) - as.numeric(ds$Start) >= 0.04 * span, ]
      geom_text(
        data = wide,
        aes(x = Start + (End - Start) / 2, y = id, label = Duration),
        nudge_y = 0.3,
        size = 2.8,
        colour = "#555a62"
      )
    }
    bars <- if (nrow(ds) > 0) {
      geom_segment(
        data = ds,
        aes(x = Start, xend = End, y = id, yend = id),
        colour = ds$col,
        linewidth = linewidth
      )
    }
    layers <- list(caps, bars, durations, ongoing, peaks)
  }

  c(layers, list(no_episode, x_scale))
}
