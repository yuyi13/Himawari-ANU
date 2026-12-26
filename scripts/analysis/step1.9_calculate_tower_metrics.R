#!/usr/bin/env Rscript
# Script: step1.9_calculate_tower_metrics.R
# Objective: Calculate bias and ubRMSE of the four Himawari-8 LST products against the in-situ LST of each tower, by day and by night.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: Tower tables of steps 1.4 to 1.7
# Outputs: <store>/evaluations/anu_metrics_dayNnight_v1.4.1.csv
# Usage: Rscript scripts/analysis/step1.9_calculate_tower_metrics.R
# Dependencies: R packages stringr, lubridate

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

library(stringr)
library(lubridate)

# Root mean square error.
RMSE <- function(m, o) {
  sqrt(mean((m - o)^2))
}

# Site table and version of the calibrated product.
ozfluxLL <- read.csv("/g/data/os22/users/yu/himawari/0_code/OzFluxSites_LatLon.csv")

version <- "v1.4.1"

# Start the output table.
ofile <- paste0("/g/data/os22/users/yu/himawari/evaluations/anu_metrics_dayNnight_", version, ".csv")
basic <- data.frame(matrix(nrow = 0, ncol = 10))
colnames(basic) <- c(
  "Sitename", "Bias_Ts_anu", "Bias_Ts_v1.4", "Bias_Ts_chiba", "Bias_Ts_cop",
  "ubRMSE_Ts_anu", "ubRMSE_Ts_v1.4", "ubRMSE_Ts_chiba", "ubRMSE_Ts_cop", "sample_number"
)
write.table(basic, ofile, row.names = FALSE, sep = ",", quote = FALSE)

# Tower tables.
path0 <- "/g/data/os22/users/yu/himawari/evaluations/0_in_situ_lst_standard_time/"
path_baseline <- "/g/data/os22/users/yu/himawari/evaluations/anu_baseline_for_fitting_updated/"
path1 <- paste0("/g/data/os22/users/yu/himawari/evaluations/anu_", version, "/")
path2 <- "/g/data/os22/users/yu/himawari/evaluations/copernicus/"

day_night <- c("daytime", "nighttime")

for (t in 1:2) {
  for (k in 1:22) {
    data00 <- read.csv(paste0(path0, ozfluxLL$sitename[k], "_extracted_data.csv"))
    data0 <- read.csv(paste0(path_baseline, ozfluxLL$sitename[k], "_extracted_data.csv"))

    # Use the in-situ LST and the time labels of step 1.4.
    data0$local_time <- data00$local_time
    data0$flux <- data00$flux

    data1 <- read.csv(paste0(path1, ozfluxLL$sitename[k], "_extracted_data.csv"))
    data2 <- read.csv(paste0(path2, ozfluxLL$sitename[k], "_extracted_data.csv"))

    # Join the tables by row (every table holds the same hours).
    df <- cbind(data0, data1[, "anu_v1.4.1"], data2[, "copernicus"])
    colnames(df)[6:7] <- c("anu_v1.4.1", "copernicus")

    # Split the record into day and night at a solar zenith angle of 85 degrees.
    df <- na.omit(df)
    daytime <- with(df, df[solar_angle <= 85, ])
    nighttime <- with(df, df[solar_angle > 85, ])

    if (t == 1) {
      (subdf <- daytime)
    } else {
      (subdf <- nighttime)
    }

    sample_number <- nrow(subdf)
    print(paste0("The samples number for ", ozfluxLL$sitename[k], " is ", sample_number, " with the version ", version))

    # Difference of each product from the in-situ LST: the mean is the bias, the standard deviation
    # the ubRMSE.
    Ts <- subdf$flux
    chiba <- subdf$chiba
    cop <- subdf$copernicus
    anu <- subdf$anu
    v1.4 <- subdf$anu_v1.4

    bias_anu <- mean(anu - Ts)
    bias_v1.4 <- mean(v1.4 - Ts)
    bias_chiba <- mean(chiba - Ts)
    bias_cop <- mean(cop - Ts)

    ubRMSE_anu <- sd(anu - Ts)
    ubRMSE_v1.4 <- sd(v1.4 - Ts)
    ubRMSE_chiba <- sd(chiba - Ts)
    ubRMSE_cop <- sd(cop - Ts)

    # Towers without samples are left out.
    if (!is.na(bias_anu)) {
      write.table(
        cbind(
          paste0(ozfluxLL$sitename[k], "_", day_night[t]),
          bias_anu, bias_v1.4, bias_chiba, bias_cop,
          ubRMSE_anu, ubRMSE_v1.4, ubRMSE_chiba, ubRMSE_cop,
          sample_number
        ),
        ofile,
        col.names = FALSE, row.names = FALSE, sep = ",", quote = FALSE, append = TRUE
      )
    }
  }
}
