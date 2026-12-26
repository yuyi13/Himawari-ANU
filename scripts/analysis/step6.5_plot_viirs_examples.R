#!/usr/bin/env Rscript
# Script: step6.5_plot_viirs_examples.R
# Objective: Plot the four Himawari-8 LST products, the VIIRS LST and their differences for one overpass (Fig. 15).
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Baseline LST (version 1.0), Himawari-ANU LST version 1.4.1, Chiba, Copernicus and VIIRS LST; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/figures/viirs_spat_compar_<date>.png
# Usage: Rscript scripts/analysis/step6.5_plot_viirs_examples.R
# Dependencies: R packages raster, pals, fields, maps

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.
#
# The paper shows 20 June and 20 December 2019. The script is set to the second date.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(pals)
library(fields)

path2viirs <- "/g/data/dt1/SatelliteLST/"

tem <- raster(extent(112, 154, -45, -10), res = 0.01, crs = PROJ_LATLON)

# Time of the example: 04:00 UTC, or 14:00 Australian Eastern Standard Time.
DOI <- as.POSIXct("2019-12-20 04:00", tz = "GMT") # GMT time, equals to 2019-12-20 14:00 AEST

# The four Himawari-8 products of this hour.
anuv1.0 <- raster(paste0("/g/data/dt1/SatelliteLST/H8_LST_ANU_baseline/", format(DOI, "%Y/%m/%d/%Y%m%d%H%M"), "00_AHI_ANU_LSTv1.0_AusSubset.tif"))
chiba <- raster(paste0("/g/data/dt1/SatelliteLST/H8_LST_Chiba/", format(DOI, "%Y/%m/%d/%Y%m%d%H%M"), "_AHI_Chiba_LSTv0_AusSubset.tif"))
copernicus <- raster(paste0("/g/data/dt1/SatelliteLST/Copernicus_LST_AUS/", format(DOI, "%Y/%m/%d/%Y%m%d%H%M"), "_C_GLS_GEO_LSTv1.2.1_AusSubset.tiff"))
anuv1.4 <- raster(paste0("/g/data/lr26/Himawari-AHI_LST_ANU/LST/", format(DOI, "%Y/%m/%d/%Y%m%d%H%M"), "00_AHI_ANU_LSTv1.4.1_AusSubset.tif"))

# The baseline and the calibrated LST take the cloud mask of Chiba. Copernicus is converted to K and
# resampled to 2 km.
anuv1.0 <- mask(anuv1.0, chiba)
anuv1.4 <- mask(anuv1.4, chiba)
copernicus <- copernicus * 0.01 + 273.15
copernicus <- projectRaster(copernicus, anuv1.0, method = "ngb")

# Limit the values to the colour range.
anuv1.0[anuv1.0 > 340] <- 340
anuv1.0[anuv1.0 < 280] <- 280
chiba[chiba > 340] <- 340
chiba[chiba < 280] <- 280
copernicus[copernicus > 340] <- 340
copernicus[copernicus < 280] <- 280
anuv1.4[anuv1.4 > 340] <- 340
anuv1.4[anuv1.4 < 280] <- 280

# VIIRS LST and view time of the day.
vii <- raster(paste0("/g/data/dt1/SatelliteLST/VIIRS_LST/LST/", format(DOI, "%Y/%Y%m%d_VNP21A1D_LST_AusSubset.tif")))
vii <- projectRaster(vii, anuv1.0, method = "ngb")

viitime <- raster(paste0("/g/data/dt1/SatelliteLST/VIIRS_LST/Time/", format(DOI, "%Y/%Y%m%d_VNP21A1D_Time_AusSubset.tif")))
viitime <- projectRaster(viitime, anuv1.0, method = "ngb")

# Longitude of each grid cell, needed to convert local solar time to UTC.
lon_mtx <- matrix(NA, nrow = 1750, ncol = 2100)
for (k in seq_len(ncol(lon_mtx))) {
  lon_mtx[, k] <- 112.01 + 0.02 * (k - 1)
}
lon_rst <- raster(lon_mtx, xmn = 112, xmx = 154, ymn = -45, ymx = -10, crs = PROJ_LATLON)

# Keep the VIIRS pixels seen within 30 minutes of 04:00 UTC.
viitime <- viitime - lon_rst / 15
viitime[viitime < 3.5 | viitime > 4.5] <- NA
vii <- mask(vii, viitime)

# One row per product: LST on the left, difference from VIIRS on the right. The last row shows the
# VIIRS LST and its view time.

png(paste0("/g/data/os22/users/yu/himawari/figures/viirs_spat_compar_", format(DOI, "%Y%m%d"), ".png"), width = 1500, height = 3000)

layout(rbind(c(1, 2), c(3, 4), c(5, 6), c(7, 8), c(9, 10)), widths = c(1, 1, 1, 1), heights = c(1, 1, 1, 1))
par(mar = c(0.5, 0.5, 0.5, 0.5))

image(anuv1.0, col = TemperatureRamp(64), zlim = c(280, 340), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = "Baseline", cex = 6, bty = "n")
anu_diff <- anuv1.0 - vii
anu_diff[anu_diff > 10] <- 10
anu_diff[anu_diff < -10] <- -10
image(anu_diff, col = coolwarm(64), zlim = c(-10, 10), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = expression("LST"["diff"] * " (Baseline - VIIRS)"), cex = 6, bty = "n")

image(chiba, col = TemperatureRamp(64), zlim = c(280, 340), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = "Chiba", cex = 6, bty = "n")
chiba_diff <- chiba - vii
chiba_diff[chiba_diff > 10] <- 10
chiba_diff[chiba_diff < -10] <- -10
image(chiba_diff, col = coolwarm(64), zlim = c(-10, 10), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = expression("LST"["diff"] * " (Chiba - VIIRS)"), cex = 6, bty = "n")

image(copernicus, col = TemperatureRamp(64), zlim = c(280, 340), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = "Copernicus", cex = 6, bty = "n")
copernicus_diff <- copernicus - vii
copernicus_diff[copernicus_diff > 10] <- 10
copernicus_diff[copernicus_diff < -10] <- -10
image(copernicus_diff, col = coolwarm(64), zlim = c(-10, 10), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = expression("LST"["diff"] * " (Copernicus - VIIRS)"), cex = 6, bty = "n")

image(anuv1.4, col = TemperatureRamp(64), zlim = c(280, 340), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = expression("ANU"["SZAC"]), cex = 6, bty = "n")
anuv1.4_diff <- anuv1.4 - vii
anuv1.4_diff[anuv1.4_diff > 10] <- 10
anuv1.4_diff[anuv1.4_diff < -10] <- -10
image(anuv1.4_diff, col = coolwarm(64), zlim = c(-10, 10), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = expression("LST"["diff"] * " (ANU"["SZAC"] * " - VIIRS)"), , cex = 6, bty = "n")

image(vii, col = TemperatureRamp(64), zlim = c(280, 340), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = "VIIRS", cex = 6, bty = "n")

image(viitime, col = rainbow(64), zlim = c(3.5, 4.5), xlab = NA, ylab = NA, xaxt = "n", yaxt = "n")
addCoastLines(Proj = PROJ_LATLON, Colour = "black")
legend("bottomleft", legend = "VIIRS Time", cex = 6, bty = "n")

dev.off()

# Colour bars, exported by hand (kept as text, which does not run).
comment <-
  "
par(cex=2.5)
image.plot(anuv1.4, col=TemperatureRamp(64), zlim=c(280,340), xlab = NA, ylab = NA, xaxt='n', yaxt='n')

par(cex=2.5)
image.plot(viitime, col=rainbow(64), zlim=c(3.5,4.5), xlab = NA, ylab = NA, xaxt='n', yaxt='n')

par(cex=2.5)
image.plot(anuv1.4_diff, col = coolwarm(64), zlim=c(-10,10), xlab = NA, ylab = NA, xaxt='n', yaxt='n')
"
