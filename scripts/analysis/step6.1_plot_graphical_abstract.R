#!/usr/bin/env Rscript
# Script: step6.1_plot_graphical_abstract.R
# Objective: Plot the bias maps of the graphical abstract: baseline and calibrated LST against Terra, Aqua and VIIRS.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Pixel metrics of step 2.6; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/figures/graphic_abs1.png and graphic_abs2.png
# Usage: Rscript scripts/analysis/step6.1_plot_graphical_abstract.R
# Dependencies: R packages raster, pals, fields, maps

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(pals)
library(fields)

# Bias maps.
path2metrics <- "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/"

anu_terra_bias <- raster(paste0(path2metrics, "ANU_minus_MOD11A1_bias_2016_2020.tif"))
anucalib_terra_bias <- raster(paste0(path2metrics, "ANUcalib_minus_MOD11A1_bias_2016_2020.tif"))

anu_aqua_bias <- raster(paste0(path2metrics, "ANU_minus_MYD11A1_bias_2016_2020.tif"))
anucalib_aqua_bias <- raster(paste0(path2metrics, "ANUcalib_minus_MYD11A1_bias_2016_2020.tif"))

anu_viirs_bias <- raster(paste0(path2metrics, "ANU_minus_VIIRS_bias_2016_2020.tif"))
anucalib_viirs_bias <- raster(paste0(path2metrics, "ANUcalib_minus_VIIRS_bias_2016_2020.tif"))

# Colour bar, exported by hand.
par(cex = 1.8)
image.plot(anu_terra_bias, col = coolwarm(64), zlim = c(-8, 8), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")

# Baseline: Terra, Aqua and VIIRS from top to bottom, with the median bias of Australia.
png(paste0("/datasets/work/d61-af-soilmoisture/work/himawari/figures/graphic_abs1.png"), width = 500, height = 1200)

layout(cbind(c(1, 2, 3)), widths = c(1, 1, 1, 1), heights = c(1, 1, 1, 1))
par(mar = c(0.5, 0.5, 0.5, 0.5))

image(anu_terra_bias, col = coolwarm(64), zlim = c(-8, 8), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
median_value <- round(median(anu_terra_bias[], na.rm = TRUE), 2)
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = paste0("Median = ", median_value, " K"), cex = 5, bty = "n")

image(anu_aqua_bias, col = coolwarm(64), zlim = c(-8, 8), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
median_value <- round(median(anu_aqua_bias[], na.rm = TRUE), 2)
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = paste0("Median = ", median_value, " K"), cex = 5, bty = "n")

image(anu_viirs_bias, col = coolwarm(64), zlim = c(-8, 8), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
median_value <- round(median(anu_viirs_bias[], na.rm = TRUE), 2)
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = paste0("Median = ", median_value, " K"), cex = 5, bty = "n")

dev.off()

# Calibrated LST in the same order.
png(paste0("/datasets/work/d61-af-soilmoisture/work/himawari/figures/graphic_abs2.png"), width = 500, height = 1200)

layout(cbind(c(1, 2, 3)), widths = c(1, 1, 1, 1), heights = c(1, 1, 1, 1))
par(mar = c(0.5, 0.5, 0.5, 0.5))

image(anucalib_terra_bias, col = coolwarm(64), zlim = c(-8, 8), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
median_value <- round(median(anucalib_terra_bias[], na.rm = TRUE), 2)
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = paste0("Median = ", median_value, " K"), cex = 5, bty = "n")

image(anucalib_aqua_bias, col = coolwarm(64), zlim = c(-8, 8), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
median_value <- round(median(anucalib_aqua_bias[], na.rm = TRUE), 2)
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = paste0("Median = ", median_value, " K"), cex = 5, bty = "n")

image(anucalib_viirs_bias, col = coolwarm(64), zlim = c(-8, 8), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
median_value <- round(median(anucalib_viirs_bias[], na.rm = TRUE), 2)
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = paste0("Median = ", median_value, " K"), cex = 5, bty = "n")

dev.off()
