#!/usr/bin/env Rscript
# Script: step5.5_extract_szac_copernicus_lst.R
# Objective: Extract the calibrated Copernicus LST of step 5.4 at the 22 towers.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: Unknown
# Inputs: <store>/processed/Copernicus_SZAC/ and the site table; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/in_situ_evaluations/copernicus_szac/<site>_extracted_data.csv
# Usage: Rscript scripts/analysis/step5.5_extract_szac_copernicus_lst.R
# Dependencies: R packages raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)

cl <- makeCluster(22)
registerDoParallel(cl)

# Input folder, output folder and site table.
path2cop <- "/datasets/work/d61-af-soilmoisture/work/himawari/processed/Copernicus_SZAC/"
output <- "/datasets/work/d61-af-soilmoisture/work/himawari/in_situ_evaluations/copernicus_szac/"

if (!dir.exists(output)) {
  dir.create(output)
}

ozfluxLL <- read.csv("/datasets/work/d61-af-soilmoisture/work/himawari/in_situ_evaluations/emis_lookup.csv")

# Hourly time steps of the evaluation period, in UTC.
TOIs <- seq(ISOdatetime(2016, 1, 1, 1, 0, 0, tz = "GMT"), ISOdatetime(2020, 12, 31, 23, 0, 0, tz = "GMT"), 3600)

# One worker per tower.
foreach(i = seq_len(nrow(ozfluxLL)), .combine = cbind, .packages = c("raster")) %dopar% {
  source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")

  print(paste0("start extracting value for site ", ozfluxLL$sitename[i]))

  # Start the output table of the tower.
  ofile <- paste0(output, ozfluxLL$sitename[i], "_extracted_data.csv")
  basic <- data.frame(matrix(nrow = 0, ncol = 2))
  colnames(basic) <- c("local_time", "copernicus_szac")
  write.table(basic, ofile, row.names = FALSE, sep = ",", quote = FALSE)

  TZ <- ozfluxLL$standard_timezone[i]

  for (k in seq_along(TOIs)) {
    # Calibrated Copernicus LST of the pixel that holds the tower.
    lstdate <- format(TOIs[k], "%Y/%m/%d/")
    lstfile <- paste0(path2cop, lstdate, format(TOIs[k], "%Y%m%d%H%M"), "_C_GLS_GEO_LSTv1.2.1_SZAC_AusSubset.tif")

    if (!file.exists(lstfile)) {
      print(paste(" ---- No file for Copernicus LST at ", TOIs[k]))
      LST_cop <- NA
    } else {
      lst <- raster(lstfile)
      LST_cop <- lst[getCellfromLocation(ozfluxLL$lat[i], ozfluxLL$lon[i], lst)]
      print(LST_cop)
    }

    # Append the hour, labelled in local standard time.
    local_time <- TOIs[k]
    attr(local_time, "tzone") <- TZ

    write.table(cbind(format(local_time, "%Y-%m-%d %H:%M"), LST_cop),
      ofile,
      quote = FALSE, row.names = FALSE, col.names = FALSE, sep = ",", append = TRUE
    )
  }
}
