#!/usr/bin/env Rscript
# Script: step4.1_add_noise_to_tower_lst.R
# Objective: Recalculate the in-situ LST with random noise in the radiation (uniform, 5 W m-2 either way) and the emissivity (normal, standard deviation 0.01).
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Longwave radiation of step 1.1 and the emissivity table of step 1.2; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/in_situ_evaluations/in_situ_lst_with_random_noise/<site>_lst_with_noise.csv
# Usage: Rscript scripts/analysis/step4.1_add_noise_to_tower_lst.R
# Dependencies: R packages foreach, doParallel, lubridate, raster

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.
#
# The seed is set again before each draw, so the upward and the downward radiation receive the same
# noise series.

# Size of the noise: Martin, M. A., Ghent, D., Pires, A. C., Goettsche, F.-M., Cermak, J. and
# Remedios, J. J., 2019. Comprehensive in situ validation of five satellite land surface temperature
# data sets over multiple stations and years. Remote Sens., 11, 479 (Section 2.2.2).
# https://doi.org/10.3390/rs11050479

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(foreach)
library(doParallel)
library(lubridate)

cl <- makeCluster(22)
registerDoParallel(cl)

# Output folder and site table.
output <- "/datasets/work/d61-af-soilmoisture/work/himawari/in_situ_evaluations/in_situ_lst_with_random_noise/"

if (!dir.exists(output)) {
  dir.create(output)
}

ozfluxLL <- read.csv("/datasets/work/d61-af-soilmoisture/work/himawari/in_situ_evaluations/emis_lookup.csv")

# Hourly time steps of the evaluation period, in UTC.
TOIs <- seq(ISOdatetime(2016, 1, 1, 1, 0, 0, tz = "GMT"), ISOdatetime(2020, 12, 31, 23, 0, 0, tz = "GMT"), 3600)

# One worker per tower.
foreach(i = seq_len(nrow(ozfluxLL)), .combine = cbind, .packages = c("lubridate")) %dopar% {
  source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")

  print(paste0("start extracting value for site ", ozfluxLL$sitename[i]))

  longwaveRad <- read.csv(paste0("/datasets/work/d61-af-soilmoisture/work/himawari/in_situ_evaluations/0_LongwaveRadiation_UseThis/", ozfluxLL$sitename[i], "_longwaveRad.csv"))

  # Start the output table of the tower.
  ofile <- paste0(output, ozfluxLL$sitename[i], "_lst_with_noise.csv")
  basic <- data.frame(matrix(nrow = 0, ncol = 2))
  colnames(basic) <- c("local_time", "flux")
  write.table(basic, ofile, row.names = FALSE, sep = ",", quote = FALSE)

  # Upward and downward longwave radiation of the tower with noise (W m-2).
  L_u <- longwaveRad$LW_u
  set.seed(13)
  L_u_with_noise <- L_u + runif(length(L_u), -5, 5)

  L_d <- longwaveRad$LW_d
  set.seed(13)
  L_d_with_noise <- L_d + runif(length(L_d), -5, 5)

  # Time stamps of the tower record: days since 1800-01-01 in local standard time.
  TZ <- ozfluxLL$standard_timezone[i]
  tower_times <- ISOdatetime(1800, 1, 1, 0, 0, 0, tz = TZ) + seconds(longwaveRad$time_x * 3600 * 24)

  # The 12 monthly emissivity values with noise.
  set.seed(13)
  emis_with_noise <- ozfluxLL[i, 6:17] + rnorm(12, 0, 0.01)

  for (k in seq_along(TOIs)) {
    # Emissivity of this month.
    month_colval <- as.numeric(format(TOIs[k], "%m"))
    emis_Ts <- emis_with_noise[month_colval]

    # In-situ LST: mean radiation within 30 minutes of the hour, converted with the Stefan-Boltzmann
    # law.
    timeInterval <- c(TOIs[k] - 1800, TOIs[k] + 1800)
    attr(timeInterval, "tzone") <- TZ
    whichT <- which(tower_times > timeInterval[1] & tower_times < timeInterval[2])
    rad_u_TOI <- mean(L_u_with_noise[whichT], na.rm = TRUE)
    rad_d_TOI <- mean(L_d_with_noise[whichT], na.rm = TRUE)

    flux_ts_with_noise <- ((rad_u_TOI - (1 - emis_Ts) * rad_d_TOI) / (5.670374e-8 * emis_Ts))^(1 / 4)

    # Append the hour, labelled in local standard time.
    local_time <- TOIs[k]
    attr(local_time, "tzone") <- TZ

    write.table(cbind(format(local_time, "%Y-%m-%d %H:%M"), flux_ts_with_noise),
      ofile,
      quote = FALSE, row.names = FALSE, col.names = FALSE, sep = ",", append = TRUE
    )
  }
}
