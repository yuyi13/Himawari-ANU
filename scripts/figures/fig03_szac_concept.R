#!/usr/bin/env Rscript
# Script: fig03_szac_concept.R
# Objective: Draw Fig. 3: (a) the difference between baseline and MODIS LST against the solar zenith angle at Wombat State Forest with the fitted SZAC curve, and (b) the SZAC values of one day.
# Author: Yi Yu (with assistance from Claude)
# Created: 2023-07-13
# Last updated: 2026-12-24
# Inputs: scripts/figures/source_data/fig03_wombat_state_forest_pairs.csv and fig03_wombat_state_forest_solar_angle.csv
# Outputs: scripts/figures/outputs/fig03_szac_concept.png
# Usage: Rscript scripts/figures/fig03_szac_concept.R
# Dependencies: base R

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
# R writes a space in the path of the script as ~+~.
script_file <- gsub("~+~", " ", script_file, fixed = TRUE)
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Size of the figure and edges of the panels in pixels from the top-left corner.
PAGE    <- c(2731, 1261)
PANEL_A <- c(left = 123, right = 1307, top = 25, bottom = 1138)
PANEL_B <- c(left = 1540, right = 2725, top = 27, bottom = 1140)

pairs   <- utils::read.csv(source_data_path("fig03_wombat_state_forest_pairs.csv"))
one_day <- utils::read.csv(source_data_path("fig03_wombat_state_forest_solar_angle.csv"), stringsAsFactors = FALSE)

# SZAC value (K) at a solar zenith angle (degrees) for a given coefficient.
szac_value <- function(coefficient, solar_angle) coefficient * log(cos(solar_angle * pi / 180) + 1)

# Fit the coefficient as for every pixel of the calibration: the smallest RMSE
# between the calibrated baseline and MODIS, starting from the median
# difference and searching within 1.5 times its size.
fit_coefficient <- function(pairs) {
  rmse   <- function(par) sqrt(mean((pairs$baseline - szac_value(par, pairs$solar_angle) - pairs$modis)^2))
  median <- stats::median(pairs$baseline - pairs$modis)
  stats::optim(par = median, fn = rmse, lower = -1.5 * median, upper = 1.5 * median, method = "Brent")$par
}

coefficient <- fit_coefficient(pairs)
message("SZAC coefficient: ", round(coefficient, 2), " K from ", nrow(pairs), " pairs")

# Panel (a): one point per matched pair, and the fitted curve.
draw_panel_a <- function() {
  open_box(PANEL_A, PAGE)
  plot(
    pairs$solar_angle, pairs$baseline - pairs$modis,
    xlim = c(15, 85), ylim = c(-10, 10), pch = 16, cex = 3.3, axes = FALSE, ann = FALSE
  )
  angles <- 20:85
  lines(angles, szac_value(coefficient, angles), col = "red", lwd = 4.2)
  abline(h = seq(-10, 10, by = 5), v = seq(20, 80, by = 10), lty = "dashed", lwd = 3.3)
  axis(1, at = seq(20, 80, by = 10), cex.axis = text_cex(40), lwd = 1.7, mgp = c(3, 2, 0))
  axis(2, at = seq(-10, 10, by = 5), cex.axis = text_cex(40), lwd = 1.7, mgp = c(3, 1.6, 0))
  box(lwd = 1.7)
}

# Panel (b): one bar per hour of 2 January 2016 with a solar zenith angle
# below 90 degrees.
draw_panel_b <- function() {
  open_box(PANEL_B, PAGE)
  par(yaxs = "i")
  bar_places <- barplot(
    szac_value(coefficient, one_day$solar_angle),
    col = product_colours(0.7)[["baseline"]], ylim = c(0, 3.5), axes = FALSE, lwd = 1.7
  )
  abline(h = seq(0, 3.5, by = 0.5), v = seq(0, 15, by = 5), lty = "dashed", lwd = 3.3)
  axis(2, at = seq(0, 3.5, by = 0.5), labels = sprintf("%.1f", seq(0, 3.5, by = 0.5)), cex.axis = text_cex(40), lwd = 1.7, mgp = c(3, 1.6, 0))
  axis(
    1,
    at = bar_places[c(1, 7, 14)], labels = c("Sunrise", "Midday", "Sunset"),
    cex.axis = text_cex(40), col.axis = "red", col.ticks = "red", lwd = 0, lwd.ticks = 3.3, mgp = c(3, 2, 0)
  )
  par(yaxs = "r")
}

# Red arrow in pixel coordinates with a filled head at its end.
draw_arrow <- function(x_from, y_from, x_to, y_to, head = 22) {
  along  <- c(x_to - x_from, y_to - y_from) / sqrt((x_to - x_from)^2 + (y_to - y_from)^2)
  across <- c(-along[2], along[1]) * head / 2
  base   <- c(x_to, y_to) - along * head

  segments(x_from, y_from, base[1], base[2], col = "red", lwd = 5, lend = "butt")
  polygon(c(x_to, base[1] + across[1], base[1] - across[1]), c(y_to, base[2] + across[2], base[2] - across[2]), col = "red", border = NA)
}

# Axis titles, panel letters, and the notes on panel (a).
draw_labels <- function() {
  open_overlay(PAGE)
  text(26, 585, labels = "LST difference (K; Baseline minus MODIS)", srt = 90, cex = text_cex(53))
  text(735, 1230, labels = paste0("SZA (", DEGREE, ")"), cex = text_cex(53))
  text(1428, 518, labels = "SZAC value (K)", srt = 90, cex = text_cex(53))
  text(2145, 1230, labels = "Local solar time (h)", cex = text_cex(53))
  text(c(182, 1635), 90, labels = c("(a)", "(b)"), cex = text_cex(53))

  draw_arrow(277, 596, 229, 428)
  draw_arrow(1182, 617, 1294, 572)
  text(273, 641, labels = "Midday", col = "red", cex = text_cex(53))
  text(1180, c(662, 727), labels = c("Sunrise &", "sunset"), col = "red", cex = text_cex(53))
}

draw_figure <- function() {
  draw_panel_a()
  draw_panel_b()
  draw_labels()
}

save_png("fig03_szac_concept.png", width = PAGE[1], height = PAGE[2], draw = draw_figure)
