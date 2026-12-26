#!/usr/bin/env Rscript
# Script: fig12_diurnal_examples.R
# Objective: Draw Fig. 12: hourly LST of four Himawari-8 products and of the tower at four sites over 150 hours.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2026-12-24
# Inputs: scripts/figures/source_data/fig12_diurnal_examples.csv
# Outputs: scripts/figures/outputs/fig12_diurnal_examples.png
# Usage: Rscript scripts/figures/fig12_diurnal_examples.R
# Dependencies: base R

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
# R writes a space in the path of the script as ~+~.
script_file <- gsub("~+~", " ", script_file, fixed = TRUE)
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))

# Size of the figure and edges of the panels in pixels from the top-left corner.
PAGE   <- c(3172, 1295)
PANELS <- data.frame(
  site   = c("CumberlandPlain", "DalyUncleared", "Gingin", "Tumbarumba"),
  title  = c("(a) Cumberland Plain", "(b) Daly Uncleared", "(c) Gingin", "(d) Tumbarumba"),
  zone   = c("AEST", "ACST", "AWST", "AEST"),
  left   = c(122, 1684, 122, 1684),
  right  = c(1605, 3166, 1605, 3166),
  top    = c(11, 11, 635, 635),
  bottom = c(556, 556, 1181, 1181)
)

series  <- utils::read.csv(source_data_path("fig12_diurnal_examples.csv"), stringsAsFactors = FALSE)
colours <- c(in_situ = "black", product_colours(0.8))

# The times are local standard times without a zone; UTC keeps them as they are.
series$time <- as.POSIXct(series$local_time, format = "%Y-%m-%dT%H:%M", tz = "UTC")

# Write a time as in the paper, such as 24/Dec/2018 00:00. The month names stay
# English in every locale.
format_time <- function(time) {
  paste0(format(time, "%d/"), month.abb[as.integer(format(time, "%m"))], format(time, "/%Y %H:%M"))
}

draw_panel <- function(panel) {
  hours <- series[series$site == panel$site, ]
  open_box(c(panel$left, panel$right, panel$top, panel$bottom), PAGE)
  plot(hours$time, hours$in_situ, type = "n", ylim = c(270, 330), axes = FALSE, ann = FALSE)

  # Lines break where a product has no value under cloud.
  for (name in names(colours)) {
    lines(hours$time, hours[[name]], col = colours[[name]], lwd = 3.1)
  }
  for (name in names(colours)) {
    points(hours$time, hours[[name]], col = colours[[name]], pch = 17, cex = 2.3)
  }

  # Mark the start of every day with the day of the week.
  days      <- seq(as.POSIXct(trunc(min(hours$time), "days")), max(hours$time) + 86400, by = "day")
  day_names <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")[as.POSIXlt(days)$wday + 1]
  is_shown  <- days >= par("usr")[1] & days <= par("usr")[2]
  axis(1, at = days[is_shown], labels = day_names[is_shown], cex.axis = text_cex(41), lwd = 1.6, mgp = c(3, 1.8, 0), gap.axis = 0)
  axis(2, at = seq(270, 330, by = 10), cex.axis = text_cex(41), lwd = 1.6, mgp = c(3, 1.2, 0))
  box(lwd = 1.6)

  text(par("usr")[1] + 0.04 * diff(par("usr")[1:2]), 325.8, labels = panel$title, adj = c(0, 0.5), cex = text_cex(46))
  period <- paste(format_time(min(hours$time)), "\u2013", format_time(max(hours$time)), panel$zone)
  text(par("usr")[1] + 0.04 * diff(par("usr")[1:2]), 272.5, labels = period, adj = c(0, 0.5), cex = text_cex(46))
}

draw_figure <- function() {
  for (k in seq_len(nrow(PANELS))) {
    draw_panel(PANELS[k, ])
  }

  open_overlay(PAGE)
  text(25, 590, labels = "LST (K)", srt = 90, cex = text_cex(50))
  text(1640, 1273, labels = "Time", cex = text_cex(50))

  key_x <- c(2240, 2597, 2240, 2597, 2240)
  key_y <- c(684, 684, 750, 750, 817)
  points(key_x, key_y, pch = 17, col = c(product_colours(0.8), "black"), cex = 3.4)
  text(
    key_x + 43, key_y,
    labels = expression("Baseline", "Chiba", "Copernicus", ANU[SZAC], italic("In-situ")),
    adj = c(0, 0.5), cex = text_cex(46)
  )
}

save_png("fig12_diurnal_examples.png", width = PAGE[1], height = PAGE[2], draw = draw_figure)
