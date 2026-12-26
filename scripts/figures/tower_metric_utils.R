#!/usr/bin/env Rscript
# Script: tower_metric_utils.R
# Objective: Draw the 5 x 3 box plots of one metric at the towers by season and time of day, the common layout of Figs. 9 and 10.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-24
# Last updated: 2026-12-24
# Inputs: scripts/figures/source_data/fig09_tower_metrics.csv
# Outputs: Helper functions only; the figures are written by the calling scripts.
# Usage: source(file.path(get_script_dir(), "tower_metric_utils.R")) after figure_utils.R
# Dependencies: figure_utils.R

# Size of the figure and edges of the panels in pixels from the top-left corner.
METRIC_PAGE   <- c(2359, 1670)
PANEL_LEFT    <- c(103, 878, 1652)
PANEL_TOP     <- c(64, 374, 684, 994, 1304)
PANEL_WIDTH   <- 700
PANEL_HEIGHT  <- 261

# Names in the source data and labels of the rows and columns.
SEASON_LABELS <- c(annual = "Annual", spring = "Spring", summer = "Summer", autumn = "Autumn", winter = "Winter")
PERIOD_LABELS <- c(all_day = "All day", daytime = "Daytime", nighttime = "Nighttime")

# Draw one panel: a box plot of the 20 towers per product. The red points and
# numbers are the means of the towers, weighted by their number of hours.
draw_metric_panel <- function(panel, metric, limits, ticks, number_height, letter) {
  products  <- names(product_colours(1))
  by_tower  <- lapply(products, function(product) panel[panel$product == product, metric])
  n_hours   <- panel$n_hours[panel$product == products[1]]
  mean_value <- vapply(by_tower, stats::weighted.mean, numeric(1), w = n_hours)

  boxplot(
    by_tower,
    col = product_colours(0.7), ylim = limits, axes = FALSE, ann = FALSE,
    lwd = 1.3, cex = 0.8
  )
  if (limits[1] < 0) {
    abline(h = 0, lty = "dashed", lwd = 1.3)
  }
  points(seq_along(products), mean_value, col = "red", pch = 19, cex = 2.5)
  text(seq_along(products), number_height, labels = sprintf("%.2f", mean_value), col = "red", cex = text_cex(31))

  axis(2, at = ticks, cex.axis = text_cex(31), lwd = 1.3, mgp = c(3, 0.7, 0), gap.axis = 0.2)
  box(lwd = 1.3)
  text(
    0.68, limits[2] - 0.115 * diff(limits),
    labels = paste0("(", letter, ") Sample number = ", format(sum(n_hours), big.mark = ",")),
    adj = c(0, 0.5), cex = text_cex(31)
  )
}

# Titles of the rows and columns, and the key.
draw_metric_labels <- function() {
  open_overlay(METRIC_PAGE)
  text(PANEL_LEFT + PANEL_WIDTH / 2, 25, labels = PERIOD_LABELS, cex = text_cex(54))
  text(27, PANEL_TOP + PANEL_HEIGHT / 2, labels = SEASON_LABELS, cex = text_cex(56), srt = 90)

  key_x <- c(130, 563, 1000, 1554)
  points(key_x, rep(1634, 4), pch = 15, col = product_colours(0.8), cex = 4.6)
  points(1980, 1634, pch = 19, col = "red", cex = 2.5)
  text(
    c(key_x + 43, 2035), 1634,
    labels = c("Baseline", "Chiba", "Copernicus", SZAC_LABEL, "Mean values"),
    adj = c(0, 0.5), cex = text_cex(54)
  )
}

# Draw the whole figure for one metric, bias_k or ubrmse_k.
draw_tower_metrics <- function(metric, limits, ticks, number_height) {
  metrics <- utils::read.csv(source_data_path("fig09_tower_metrics.csv"), stringsAsFactors = FALSE)
  counter <- 0

  for (row in seq_along(SEASON_LABELS)) {
    for (column in seq_along(PERIOD_LABELS)) {
      counter <- counter + 1
      panel   <- metrics[metrics$season == names(SEASON_LABELS)[row] & metrics$period == names(PERIOD_LABELS)[column], ]
      open_box(
        c(PANEL_LEFT[column], PANEL_LEFT[column] + PANEL_WIDTH, PANEL_TOP[row], PANEL_TOP[row] + PANEL_HEIGHT),
        METRIC_PAGE
      )
      draw_metric_panel(panel, metric, limits, ticks, number_height, letters[counter])
    }
  }
  draw_metric_labels()
}
