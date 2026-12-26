#!/usr/bin/env Rscript
# Script: step1.2_look_up_emissivity.R
# Objective: Build a table with the monthly emissivity of each tower pixel, the mean of the maps at 11 and 12 um.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: ancillary/ozflux_sites.csv and ancillary/UW_baseline_fit_emis/ (read from their original paths); functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/emis_lookup.csv, released as ancillary/ozflux_sites_emissivity.csv
# Usage: Rscript scripts/analysis/step1.2_look_up_emissivity.R
# Dependencies: R packages raster, ncdf4

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.
#
# The site table had four columns when this step was run. It has since gained the column
# standard_timezone, and the monthly values now start in column 6.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")

# Site table.
ozfluxLL <- read.csv("/g/data/os22/users/yu/himawari/0_code/OzFluxSites_LatLon.csv")

# Emissivity maps on the full-disk grid of Himawari-8.
ANCDirPath <- "/g/data/fj4/himawari/ANCILLARY/"
EMSDirPath <- paste0(ANCDirPath, "EMISS_SSEC/update2021/")

emis_file <- paste0("/g/data/os22/users/yu/himawari/0_code/algorithm_test/emis_lookup.csv")
emis_month <- seq(as.Date("2000-01-01"), as.Date("2000-12-01"), by = "month")

# Extract the 12 months. Pixels without a value (water) take an emissivity of 1.
for (m in seq_along(emis_month)) {
  mm <- format(emis_month[m], "%m")
  e11um_file <- paste0(EMSDirPath, "11um/global_emis_11um_monthly_2003-2016_", mm, ".tif")
  e12um_file <- paste0(EMSDirPath, "12um/global_emis_12um_monthly_2003-2016_", mm, ".tif")

  e11 <- raster(e11um_file) # 10.8 micron
  e12 <- raster(e12um_file) # 12.1 micron
  e11[is.na(e11)] <- 1.
  e12[is.na(e12)] <- 1.

  eee <- 0.5 * (e11 + e12)
  rm(e11, e12)

  # Value of the pixel that holds each tower.
  monthly_val <- c()
  for (i in seq_len(nrow(ozfluxLL))) {
    emis_aoi <- eee[getCellfromLocation(ozfluxLL$lat[i], ozfluxLL$lon[i], eee)]
    monthly_val <- c(monthly_val, emis_aoi)
  }

  print(paste0("Finish for month ", mm))
  ozfluxLL[, 4 + m] <- monthly_val
}

# Name the monthly columns and write the table.
colnames(ozfluxLL) <- c(colnames(ozfluxLL)[1:4], format(emis_month, "%m"))
write.table(ozfluxLL, emis_file, sep = ",", row.names = FALSE, quote = FALSE)
