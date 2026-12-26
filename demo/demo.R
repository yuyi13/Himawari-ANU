#!/usr/bin/env Rscript
# Script: demo.R
# Objective: Show Himawari-ANU in two steps: retrieve the land surface temperature (LST) of Australia for one time step from the satellite files, and plot the LST time series of one day that is saved in this repository.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-24
# Last updated: 2026-12-26
# Inputs: ancillary/ with demo_himawari8/ and demo/reference/20190914040000_AHI_ANU_LSTv1.4.1_AusSubset.tif (step 1), ancillary/demo_lst_series_20190914.tif (step 2), ancillary/australia_coastline.geojson (both).
# Outputs: demo/outputs/ with 20190914040000_AHI_ANU_LSTv1.4.1_AusSubset.tif and fig_demo_step1_retrieval.png (step 1), and fig_demo_step2_lst_series.png (step 2).
# Usage: Rscript demo/demo.R
# Dependencies: R package terra

# Stop early with one clear message when the package is missing. The demo does
# not install anything itself, so it never changes the user's R library.
if (!requireNamespace("terra", quietly = TRUE)) {
  stop("Missing R package: terra\nInstall it with: install.packages(\"terra\")")
}

suppressPackageStartupMessages(library(terra))

# Locate the repository root from the path of this script, so that the demo
# runs from any working directory. R writes a space in that path as ~+~.
file_arg    <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1]
script_file <- gsub("~+~", " ", sub("^--file=", "", file_arg), fixed = TRUE)
repo_root   <- normalizePath(file.path(dirname(script_file), ".."), mustWork = TRUE)

ancillary_dir <- file.path(repo_root, "ancillary")
input_dir     <- file.path(ancillary_dir, "demo_himawari8")
reference_dir <- file.path(repo_root, "demo", "reference")
output_dir    <- file.path(repo_root, "demo", "outputs")

# The two steps below hold the retrieval and the data. The functions of the
# retrieval belong to the pipeline, and those that draw the figures are in
# plot_utils.R.
source(file.path(repo_root, "pipeline", "retrieval", "functions", "satellite_files.R"))
source(file.path(repo_root, "pipeline", "retrieval", "functions", "lst_retrieval.R"))
source(file.path(repo_root, "demo", "plot_utils.R"))

# Generated files go to demo/outputs/, which Git ignores, so a run never
# changes a tracked file.
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

coastline <- vect(file.path(ancillary_dir, "australia_coastline.geojson"))

# ----------------------------------------------------------------------------
# Step 1: retrieve the LST of one time step, 14 September 2019, 04:00 UTC
# ----------------------------------------------------------------------------

message("Step 1: retrieve the LST of one time step from the satellite files")

time_step  <- as.POSIXct("2019-09-14 04:00", tz = "UTC")
image_name <- lst_file_name(time_step)

# What stays the same for the whole month: the land pixels of Australia with
# their emissivity, view angle and calibration coefficient.
ancillary <- prepare_ancillary(ancillary_dir, time_step)

# What changes with every image: the brightness temperatures at 11 and 12 um,
# the solar zenith angle and the cloud mask.
satellite_files <- list_inputs(input_dir, time_step)

# The split-window algorithm gives the baseline LST. By day, the solar zenith
# angle-based calibration (SZAC) then subtracts the SZAC value. Cloudy pixels
# are removed.
retrieval  <- retrieve_time_step(satellite_files, ancillary)
calibrated <- to_australia_grid(retrieval$calibrated, ancillary)
write_lst(calibrated, file.path(output_dir, image_name), time_step)

# The image of the same time step in the public collection is in
# demo/reference/. The collection stores hundredths of a kelvin, so differences
# up to 0.005 K come from this rounding. Stop when the retrieval differs more.
retrieved    <- values(rast(file.path(output_dir, image_name)), mat = FALSE)
published    <- values(rast(file.path(reference_dir, image_name)), mat = FALSE)
largest_diff <- max(abs(retrieved - published), na.rm = TRUE)
same_gaps    <- all(is.na(retrieved) == is.na(published))

if (!same_gaps || largest_diff > 0.006) {
  stop("The retrieved LST differs from the published image, by up to ", signif(largest_diff, 2), " K or in its gaps.")
}
median_lst <- median(retrieved, na.rm = TRUE)
message("  14 September 2019, 04:00 UTC: median LST ", round(median_lst, 1), " K over ", sum(!is.na(retrieved)), " clear pixels of 2 km")
message("  It agrees with the public collection (largest difference ", signif(largest_diff, 1), " K, the rounding of the collection)")

plot_retrieval(
  emissivity = to_australia_grid(ancillary$emissivity, ancillary),
  szac       = to_australia_grid(retrieval$szac, ancillary),
  baseline   = to_australia_grid(retrieval$baseline, ancillary),
  calibrated = calibrated,
  coastline  = coastline,
  path       = file.path(output_dir, "fig_demo_step1_retrieval.png")
)

# ----------------------------------------------------------------------------
# Step 2: plot the LST time series saved in this repository
# ----------------------------------------------------------------------------

message("Step 2: plot the LST time series saved in this repository")

# Twelve images of the public collection, one every two hours, averaged from
# 2 km to 10 km. The eighth one is the image of step 1. This step reads and
# plots them; it retrieves no LST.
lst_series <- rast(file.path(ancillary_dir, "demo_lst_series_20190914.tif"))

# The layers are named by their time in UTC. The figure shows Australian
# Eastern Standard Time (AEST), which is ten hours ahead.
utc_times      <- as.POSIXct(names(lst_series), format = "%Y-%m-%dT%H:%MZ", tz = "UTC")
local_times    <- utc_times + 10 * 3600
series_medians <- global(lst_series, median, na.rm = TRUE)[[1]]

message("  Median LST (K) of the clear land by time in AEST:")
print(setNames(round(series_medians, 1), format(local_times, "%H:%M")))

plot_lst_series(
  lst_series, local_times, coastline,
  title = "Himawari-ANU: Land surface temperature on 14 September 2019 (AEST)",
  path  = file.path(output_dir, "fig_demo_step2_lst_series.png")
)

message("Outputs: ", output_dir)
