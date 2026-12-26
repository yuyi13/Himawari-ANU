#!/usr/bin/env Rscript
# Script: step7.1_extract_figure_source_data.R
# Objective: Reduce the tower tables and the two maps of the study area to the compact source data of the scripted figures.
# Author: Yi Yu (with assistance from Claude)
# Created: 2026-12-24
# Last updated: 2026-12-26
# Inputs: <store>/evaluations/<table>/<site>_extracted_data.csv of steps 1.4 to 1.8, <store>/study_area/{study_area,chiba_201601010000}.tif; ancillary/ozflux_sites.csv
# Outputs: scripts/figures/source_data/fig{01,03,09,11,12}_*.{tif,geojson,csv}
# Usage: Rscript scripts/analysis/step7.1_extract_figure_source_data.R <store>
# Dependencies: R packages terra, maps

# Reference only: the tower tables are not public. The step was run in December
# 2026, and its outputs are the files in scripts/figures/source_data/.

suppressPackageStartupMessages(library(terra))

store <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(store) || !dir.exists(file.path(store, "evaluations"))) {
  stop("Usage: Rscript scripts/analysis/step7.1_extract_figure_source_data.R <store>")
}

# Locate the repository from the path of this script. R writes a space in that
# path as ~+~.
file_arg    <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)[1]
script_file <- gsub("~+~", " ", sub("^--file=", "", file_arg), fixed = TRUE)
repo_root   <- normalizePath(file.path(dirname(script_file), "..", ".."), mustWork = TRUE)
output_dir  <- file.path(repo_root, "scripts", "figures", "source_data")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# ----------------------------------------------------------------------------
# Tower tables
# ----------------------------------------------------------------------------

# The paper uses 20 of the 22 towers.
all_sites <- read.csv(file.path(repo_root, "ancillary", "ozflux_sites.csv"), stringsAsFactors = FALSE)
sites     <- all_sites[!all_sites$sitename %in% c("HowardSprings", "Litchfield"), ]

# Every table holds one row for each of these hours.
time_utc <- seq(
  as.POSIXct("2016-01-01 01:00", tz = "UTC"),
  as.POSIXct("2020-12-31 23:00", tz = "UTC"),
  by = "hour"
)

PRODUCTS <- c("baseline", "chiba", "copernicus", "anu_szac")

# Read one tower table and check that it holds every hour.
read_table <- function(table_name, site_name) {
  file_name <- file.path(store, "evaluations", table_name, paste0(site_name, "_extracted_data.csv"))
  values    <- read.csv(file_name, stringsAsFactors = FALSE)
  stopifnot(nrow(values) == length(time_utc))
  values
}

# Join the tables of one tower by row: in-situ LST, the four Himawari-8
# products (K) and the solar zenith angle (degrees).
read_tower <- function(site_name) {
  retrieval <- read_table("anu_baseline_for_fitting_updated", site_name)

  data.frame(
    in_situ     = retrieval$flux,
    baseline    = retrieval$anu,
    chiba       = retrieval$chiba,
    copernicus  = read_table("copernicus", site_name)$copernicus,
    anu_szac    = read_table("anu_v1.4.1", site_name)$anu_v1.4.1,
    solar_angle = retrieval$solar_angle
  )
}

towers        <- lapply(sites$sitename, read_tower)
names(towers) <- sites$sitename

# Write a table with a fixed number of decimals.
write_table <- function(values, file_name, digits) {
  is_number         <- vapply(values, is.double, logical(1))
  values[is_number] <- lapply(values[is_number], round, digits = digits)
  write.csv(values, file.path(output_dir, file_name), row.names = FALSE, quote = FALSE, na = "")
  message("Wrote ", file_name, ": ", nrow(values), " rows")
}

# ----------------------------------------------------------------------------
# Figs. 9 and 10: bias and ubRMSE of each tower by season and time of day
# ----------------------------------------------------------------------------

SEASONS <- list(
  annual = sprintf("%02d", 1:12),
  spring = c("09", "10", "11"),
  summer = c("12", "01", "02"),
  autumn = c("03", "04", "05"),
  winter = c("06", "07", "08")
)
month_utc <- format(time_utc, "%m", tz = "UTC")

# Only hours with a value of all products and of the tower count, so the
# products share one sample. A solar zenith angle of 85 degrees separates day
# and night.
summarise_tower <- function(site_name, season, period) {
  hours <- towers[[site_name]][month_utc %in% SEASONS[[season]], ]
  hours <- hours[complete.cases(hours), ]

  if (period == "daytime") {
    hours <- hours[hours$solar_angle <= 85, ]
  } else if (period == "nighttime") {
    hours <- hours[hours$solar_angle > 85, ]
  }

  differences <- hours[PRODUCTS] - hours$in_situ
  data.frame(
    site     = site_name,
    season   = season,
    period   = period,
    product  = PRODUCTS,
    n_hours  = nrow(hours),
    bias_k   = vapply(differences, mean, numeric(1)),
    ubrmse_k = vapply(differences, sd, numeric(1))
  )
}

cases        <- expand.grid(
  site    = sites$sitename,
  period  = c("all_day", "daytime", "nighttime"),
  season  = names(SEASONS),
  stringsAsFactors = FALSE
)
tower_metrics <- do.call(rbind, Map(summarise_tower, cases$site, cases$season, cases$period))
# Six decimals keep the rounding of Tables S2 and S3, which show two.
write_table(tower_metrics, "fig09_tower_metrics.csv", digits = 6)

# ----------------------------------------------------------------------------
# Fig. 11: mean bias of each tower by hour of the day
# ----------------------------------------------------------------------------

# The hours follow the standard time of the site, without daylight saving.
hourly_bias <- do.call(rbind, lapply(seq_len(nrow(sites)), function(k) {
  hours       <- towers[[k]]
  hour_local  <- as.integer(format(time_utc, "%H", tz = sites$standard_timezone[k]))
  is_complete <- complete.cases(hours)
  differences <- hours[is_complete, PRODUCTS] - hours$in_situ[is_complete]
  hour_local  <- hour_local[is_complete]

  do.call(rbind, lapply(0:23, function(hour) {
    data.frame(
      site    = sites$sitename[k],
      hour    = hour,
      product = PRODUCTS,
      n_hours = sum(hour_local == hour),
      bias_k  = vapply(differences[hour_local == hour, ], mean, numeric(1))
    )
  }))
}))
write_table(hourly_bias, "fig11_hourly_bias.csv", digits = 4)

# ----------------------------------------------------------------------------
# Fig. 12: hourly LST at four towers over 150 hours
# ----------------------------------------------------------------------------

# Number of the 150-hour window at each tower, counted from the first hour.
WINDOWS <- c(CumberlandPlain = 175, DalyUncleared = 150, Gingin = 116, Tumbarumba = 120)

diurnal <- do.call(rbind, lapply(names(WINDOWS), function(site_name) {
  rows  <- (WINDOWS[[site_name]] - 1) * 150 + 1:150
  hours <- towers[[site_name]][rows, ]

  # The baseline and the calibrated LST take the cloud mask of the Chiba LST.
  cloudy <- is.na(hours$chiba)
  hours$baseline[cloudy] <- NA
  hours$anu_szac[cloudy] <- NA

  # The original figure script leaves out these three products in one hour at
  # Cumberland Plain (30 December 2018, 02:00) without a stated reason. The
  # same hour is left out here.
  if (site_name == "CumberlandPlain") {
    hours[148, c("baseline", "chiba", "anu_szac")] <- NA
  }

  zone <- sites$standard_timezone[sites$sitename == site_name]
  data.frame(
    site       = site_name,
    local_time = format(time_utc[rows], "%Y-%m-%dT%H:%M", tz = zone),
    hours[c("in_situ", PRODUCTS)]
  )
}))
write_table(diurnal, "fig12_diurnal_examples.csv", digits = 3)

# ----------------------------------------------------------------------------
# Fig. 3: SZAC at Wombat State Forest
# ----------------------------------------------------------------------------

# The schematic was drawn from the first extraction of the baseline LST. Its
# hours start at 12:00 local time on 1 January 2016.
wombat     <- read_table("anu_baseline_for_fitting", "WombatStateForest")
wombat$mod <- read_table("modis", "WombatStateForest")$modis

pairs <- wombat[complete.cases(wombat), ]
pairs <- pairs[abs(pairs$anu - pairs$mod) <= 10, ]
write_table(
  data.frame(solar_angle = pairs$solar_angle, baseline = pairs$anu, modis = pairs$mod),
  "fig03_wombat_state_forest_pairs.csv",
  digits = 3
)

# Hours from sunrise to sunset on 2 January 2016.
daytime <- wombat[20:33, ]
write_table(
  data.frame(local_time = sub(" ", "T", daytime$local_time), solar_angle = daytime$solar_angle),
  "fig03_wombat_state_forest_solar_angle.csv",
  digits = 3
)

# ----------------------------------------------------------------------------
# Fig. 1: maps of the study area
# ----------------------------------------------------------------------------

# Chiba LST of the full disk in K, every eighth pixel, rounded to 0.1 K.
chiba       <- rast(file.path(store, "study_area", "chiba_201601010000.tif"))
rows        <- seq(4, nrow(chiba), by = 8)
cols        <- seq(4, ncol(chiba), by = 8)
chiba_small <- rast(
  nrows = length(rows), ncols = length(cols),
  xmin = xmin(chiba), xmax = xmax(chiba), ymin = ymin(chiba), ymax = ymax(chiba),
  crs = "EPSG:4326"
)
values(chiba_small) <- as.vector(t(as.matrix(chiba, wide = TRUE)[rows, cols])) + 273.15
names(chiba_small)  <- "LST"
units(chiba_small)  <- "K"
writeRaster(
  round(chiba_small, 1), file.path(output_dir, "fig01_chiba_lst_20160101.tif"),
  overwrite = TRUE, datatype = "FLT4S", gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=9")
)

# Land cover at 0.01 degrees: 101 water, 102 cropland, 103 pasture,
# 104 grassland, 105 shrubland, 106 woodland, 107 urban.
land_cover <- rast(file.path(store, "study_area", "study_area.tif"))
writeRaster(
  land_cover, file.path(output_dir, "fig01_land_cover.tif"),
  overwrite = TRUE, datatype = "INT1U", gdal = c("COMPRESS=DEFLATE", "ZLEVEL=9")
)

# Coastlines and borders between 85 and 180 degrees east, from the world map of
# the R package maps, simplified to a third of a pixel of the figure. Pieces
# below 1 km are left out.
world <- maps::map("world", plot = FALSE)
gaps  <- is.na(world$x)
lines <- vect(
  cbind(object = cumsum(gaps)[!gaps] + 1, part = 1, x = world$x[!gaps], y = world$y[!gaps]),
  type = "lines", crs = "EPSG:4326"
)
lines <- disagg(simplifyGeom(crop(lines, ext(85, 180, -60, 60)), tolerance = 0.04))
lines <- lines[perim(lines) > 1000]
writeVector(
  lines, file.path(output_dir, "fig01_coastline.geojson"),
  overwrite = TRUE, filetype = "GeoJSON", options = "COORDINATE_PRECISION=2"
)
message("Wrote the two maps and the coastline of Fig. 1")
