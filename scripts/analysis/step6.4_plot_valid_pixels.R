#!/usr/bin/env Rscript
# Script: step6.4_plot_valid_pixels.R
# Objective: Plot how the improvement of the calibrated LST against VIIRS changes with the number of valid samples of a pixel (Fig. 14).
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: Unknown
# Inputs: Pixel metrics of step 2.6; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/figures/vii_metrics_group_vioplots.png
# Usage: Rscript scripts/analysis/step6.4_plot_valid_pixels.R
# Dependencies: R packages terra, raster, vioplot, pals

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(terra)
library(vioplot)
library(pals)

# Metrics of the baseline and the calibrated LST against VIIRS.
path2data <- "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/"

anu_vii_bias <- raster(paste0(path2data, "ANU_minus_VIIRS_bias_2016_2020.tif"))
anu_vii_ubrmse <- raster(paste0(path2data, "ANU_minus_VIIRS_ubRMSE_2016_2020.tif"))
anu_pixels <- raster(paste0(path2data, "ANU_minus_VIIRS_valid_pixels_2016_2020.tif"))

anucalib_vii_bias <- raster(paste0(path2data, "ANUcalib_minus_VIIRS_bias_2016_2020.tif"))
anucalib_vii_ubrmse <- raster(paste0(path2data, "ANUcalib_minus_VIIRS_ubRMSE_2016_2020.tif"))
anucalib_pixels <- raster(paste0(path2data, "ANUcalib_minus_VIIRS_valid_pixels_2016_2020.tif"))

# Improvement: metric of the baseline minus metric of the calibrated LST.
bias_improvement <- anu_vii_bias - anucalib_vii_bias
ubrmse_improvement <- anu_vii_ubrmse - anucalib_vii_ubrmse

anu_calib_pixels_vec <- as.vector(as.matrix(anucalib_pixels))
bias_improvement_vec <- as.vector(as.matrix(bias_improvement))
ubrmse_improvement_vec <- as.vector(as.matrix(ubrmse_improvement))

# One row per pixel.
aus_df <- data.frame(pixel = anu_calib_pixels_vec, bias = bias_improvement_vec, ubrmse = ubrmse_improvement_vec)

# Classes of the number of valid samples: up to 300, 600, 900 and 1,200, and more than 1,200.
rowid_pixel_0_300 <- which(aus_df$pixel <= 300)
rowid_pixel_300_600 <- which(aus_df$pixel > 300 & aus_df$pixel <= 600)
rowid_pixel_600_900 <- which(aus_df$pixel > 600 & aus_df$pixel <= 900)
rowid_pixel_900_1200 <- which(aus_df$pixel > 900 & aus_df$pixel <= 1200)
rowid_pixel_1200_1500 <- which(aus_df$pixel > 1200)

bias_impro_group1 <- aus_df$bias[rowid_pixel_0_300]
bias_impro_group2 <- aus_df$bias[rowid_pixel_300_600]
bias_impro_group3 <- aus_df$bias[rowid_pixel_600_900]
bias_impro_group4 <- aus_df$bias[rowid_pixel_900_1200]
bias_impro_group5 <- aus_df$bias[rowid_pixel_1200_1500]

ubrmse_impro_group1 <- aus_df$ubrmse[rowid_pixel_0_300]
ubrmse_impro_group2 <- aus_df$ubrmse[rowid_pixel_300_600]
ubrmse_impro_group3 <- aus_df$ubrmse[rowid_pixel_600_900]
ubrmse_impro_group4 <- aus_df$ubrmse[rowid_pixel_900_1200]
ubrmse_impro_group5 <- aus_df$ubrmse[rowid_pixel_1200_1500]

png("/datasets/work/d61-af-soilmoisture/work/himawari/figures/vii_metrics_group_vioplots.png", width = 1400, height = 600)

layout(cbind(1, 2))
par(mar = c(2, 3, 2, 2))

# Bias. Red dots and numbers give the median of each class, and the numbers in brackets its share of
# the pixels.
vioplot(bias_impro_group1, bias_impro_group2, bias_impro_group3, bias_impro_group4, bias_impro_group5,
  outer = FALSE, col = viridis(15)[c(3, 6, 9, 12, 15)], xaxt = "n", cex.axis = 3, ylim = c(-1, 7),
  names = c("0-500", "500-1000", "1000-1500", "1500-2000", "2000-2500")
)
abline(h = 0, col = "black", lty = 2)

legend("topleft", legend = paste0("(a) Sample number = ", formatC(nrow(na.omit(aus_df[, c(1, 2)])), big.mark = ",")), cex = 2.3, bty = "n")

bias_impro_median <- c(
  median(bias_impro_group1, na.rm = TRUE), median(bias_impro_group2, na.rm = TRUE),
  median(bias_impro_group3, na.rm = TRUE), median(bias_impro_group4, na.rm = TRUE),
  median(bias_impro_group5, na.rm = TRUE)
)

pixel_num_perc <- c(
  paste0("(", round(length(na.omit(bias_impro_group1)) / nrow(na.omit(aus_df[, c(1, 2)])) * 100, 2), "%)"),
  paste0("(", round(length(bias_impro_group2) / nrow(na.omit(aus_df[, c(1, 2)])) * 100, 2), "%)"),
  paste0("(", round(length(bias_impro_group3) / nrow(na.omit(aus_df[, c(1, 2)])) * 100, 2), "%)"),
  paste0("(", round(length(bias_impro_group4) / nrow(na.omit(aus_df[, c(1, 2)])) * 100, 2), "%)"),
  paste0("(", round(length(bias_impro_group5) / nrow(na.omit(aus_df[, c(1, 2)])) * 100, 2), "%)")
)

points(1:5, bias_impro_median, col = "red", pch = 19, cex = 2.3)
text(1:5, -0.4, labels = format(round(bias_impro_median, 2), nsmall = 2), col = "red", cex = 2.3)
text(1:5, -1, labels = pixel_num_perc, col = "red", cex = 2.3)

# ubRMSE.
vioplot(ubrmse_impro_group1, ubrmse_impro_group2, ubrmse_impro_group3, ubrmse_impro_group4, ubrmse_impro_group5,
  outer = FALSE, col = viridis(15)[c(3, 6, 9, 12, 15)], xaxt = "n", cex.axis = 3, ylim = c(-3, 3),
  names = c("0-500", "500-1000", "1000-1500", "1500-2000", "2000-2500")
)
abline(h = 0, col = "black", lty = 2)

legend("topleft", legend = paste0("(b) Sample number = ", formatC(nrow(na.omit(aus_df[, c(1, 2)])), big.mark = ",")), cex = 2.3, bty = "n")

ubrmse_impro_median <- c(
  median(ubrmse_impro_group1, na.rm = TRUE), median(ubrmse_impro_group2, na.rm = TRUE),
  median(ubrmse_impro_group3, na.rm = TRUE), median(ubrmse_impro_group4, na.rm = TRUE),
  median(ubrmse_impro_group5, na.rm = TRUE)
)

pixel_num_perc <- c(
  paste0("(", round(length(na.omit(ubrmse_impro_group1)) / nrow(na.omit(aus_df[, c(1, 3)])) * 100, 2), "%)"),
  paste0("(", round(length(ubrmse_impro_group2) / nrow(na.omit(aus_df[, c(1, 3)])) * 100, 2), "%)"),
  paste0("(", round(length(ubrmse_impro_group3) / nrow(na.omit(aus_df[, c(1, 3)])) * 100, 2), "%)"),
  paste0("(", round(length(ubrmse_impro_group4) / nrow(na.omit(aus_df[, c(1, 3)])) * 100, 2), "%)"),
  paste0("(", round(length(ubrmse_impro_group5) / nrow(na.omit(aus_df[, c(1, 3)])) * 100, 2), "%)")
)

points(1:5, ubrmse_impro_median, col = "red", pch = 19, cex = 2.3)
text(1:5, -2.5, labels = format(round(ubrmse_impro_median, 2), nsmall = 2), col = "red", cex = 2.3)
text(1:5, -3, labels = pixel_num_perc, col = "red", cex = 2.3)

dev.off()
