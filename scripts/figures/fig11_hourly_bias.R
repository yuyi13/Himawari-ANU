#!/usr/bin/env Rscript
# Script: fig11_hourly_bias.R
# Objective: Draw Fig. 11: box plots of the bias of four Himawari-8 LST products against the in-situ LST of 20 towers, by hour of the day.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2026-12-24
# Inputs: scripts/figures/source_data/fig11_hourly_bias.csv
# Outputs: scripts/figures/outputs/fig11_hourly_bias.png
# Usage: Rscript scripts/figures/fig11_hourly_bias.R
# Dependencies: base R

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
# R writes a space in the path of the script as ~+~.
script_file <- gsub("~+~", " ", script_file, fixed = TRUE)
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Size of the figure and edges of the panel in pixels from the top-left corner.
PAGE  <- c(3140, 1165)
PANEL <- c(left = 118, right = 3133, top = 6, bottom = 1060)

# Horizontal shift of the four boxes of an hour.
OFFSETS <- c(baseline = -0.2, chiba = 0, copernicus = 0.2, anu_szac = 0.4)

hourly_bias <- utils::read.csv(source_data_path("fig11_hourly_bias.csv"), stringsAsFactors = FALSE)
colours     <- product_colours(0.7)

draw_figure <- function() {
  open_box(PANEL, PAGE)
  plot.new()
  plot.window(xlim = c(-0.7, 23.3), ylim = c(-8, 12))
  box(lwd = 3)

  # One box per hour holds the mean bias of the 20 towers.
  for (product in names(OFFSETS)) {
    values <- hourly_bias[hourly_bias$product == product, ]
    boxplot(
      bias_k ~ hour,
      data = values, at = 0:23 + OFFSETS[[product]], add = TRUE, axes = FALSE, ann = FALSE,
      col = colours[[product]], boxwex = 0.25, lwd = 1.6, cex = 1.6
    )
  }
  abline(h = 0, lty = 2, lwd = 3)

  axis(1, at = 0:23 + OFFSETS[["baseline"]], labels = 0:23, cex.axis = text_cex(47), lwd = 0, mgp = c(3, 1.9, 0), gap.axis = 0)
  axis(2, at = c(-5, 0, 5, 10), cex.axis = text_cex(47), lwd = 1.6, mgp = c(3, 1.6, 0))

  open_overlay(PAGE)
  text(28, mean(PANEL[3:4]), labels = "Bias (K)", srt = 90, cex = text_cex(53))
  text(mean(PANEL[1:2]), 1135, labels = "Hour of the day in local standard time (h)", cex = text_cex(53))

  # Hours with a value of all products and of the tower.
  n_hours <- sum(hourly_bias$n_hours[hourly_bias$product == "baseline"])
  text(290, 106, labels = paste("Sample number:", format(n_hours, big.mark = ",")), adj = c(0, 0.5), cex = text_cex(53))

  key_x <- c(2135, 2581, 2135, 2581)
  key_y <- c(104, 104, 218, 218)
  points(key_x, key_y, pch = 15, col = product_colours(0.8), cex = 5.4)
  text(key_x + 57, key_y, labels = c("Baseline", "Chiba", "Copernicus", SZAC_LABEL), adj = c(0, 0.5), cex = text_cex(53))
}

save_png("fig11_hourly_bias.png", width = PAGE[1], height = PAGE[2], draw = draw_figure)
