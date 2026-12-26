#!/usr/bin/env Rscript
# Script: step1.1_download_tower_radiation.R
# Objective: Download the upward and downward longwave radiation of the 22 OzFlux towers from the OzFlux data server.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: ancillary/ozflux_sites.csv (read from its original path); OzFlux L3 files on https://dap.ozflux.org.au
# Outputs: <store>/LongwaveRadiation/<site>_longwaveRad.csv, released in ancillary/ozflux_longwave_radiation/
# Usage: Rscript scripts/analysis/step1.1_download_tower_radiation.R
# Dependencies: R packages ncdf4, stringr

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

library(ncdf4)
library(stringr)

# Site table.
sitelist <- read.csv("/g/data/os22/users/yu/himawari/0_code/OzFluxSites_LatLon.csv")

for (k in seq_len(nrow(sitelist))) {
  sitename <- sitelist$sitename[k]
  print(sitename)

  # Open the L3 file of the tower on the server and read the two components and the time (days since
  # 1800-01-01, local standard time).
  x <- nc_open(paste0("https://dap.ozflux.org.au/thredds/dodsC/ozflux/sites/", sitename, "/L3/default/", sitename, "_L3.nc"))
  Fld <- ncvar_get(x, "Fld")
  Flu <- ncvar_get(x, "Flu")
  local_time <- ncvar_get(x, "time")

  # Write one table per tower.
  df_LW <- data.frame(time_x = local_time, LW_u = Flu, LW_d = Fld)

  write.table(df_LW, paste0("/g/data/fj4/himawari/OzFluxData/LongwaveRadiation/", sitename, "_longwaveRad.csv"),
    row.names = FALSE, quote = FALSE, sep = ","
  )
}
