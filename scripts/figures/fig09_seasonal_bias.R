#!/usr/bin/env Rscript
# Script: fig09_seasonal_bias.R
# Objective: Draw Fig. 9: box plots of the bias of four Himawari-8 LST products against the in-situ LST of 20 towers, by season and time of day.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2026-12-24
# Inputs: scripts/figures/source_data/fig09_tower_metrics.csv
# Outputs: scripts/figures/outputs/fig09_seasonal_bias.png
# Usage: Rscript scripts/figures/fig09_seasonal_bias.R
# Dependencies: base R

script_file <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1])
# R writes a space in the path of the script as ~+~.
script_file <- gsub("~+~", " ", script_file, fixed = TRUE)
source(file.path(dirname(normalizePath(script_file)), "figure_utils.R"))
source(file.path(get_script_dir(), "tower_metric_utils.R"))

draw_figure <- function() {
  draw_tower_metrics("bias_k", limits = c(-10, 15), ticks = seq(-10, 15, by = 5), number_height = -8)
}

save_png("fig09_seasonal_bias.png", width = METRIC_PAGE[1], height = METRIC_PAGE[2], draw = draw_figure)
