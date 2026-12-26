#!/usr/bin/env Rscript
# Script: step5.1_composite_vegetation_albedo.R
# Objective: Calculate the mean, median, maximum and minimum of albedo, leaf area index (LAI) and enhanced vegetation index (EVI) of each pixel for 2016 to 2020.
# Author: Yi Yu (with assistance from Claude)
# Created: Unknown
# Last updated: 2024-03-05
# Inputs: MCD43A3 white-sky shortwave albedo, MCD15A2H LAI and MOD13A1 EVI images; functions/setup_graphics.R (sourced from its original path)
# Outputs: <store>/pixelwise_metrics/additional_indices/{MCD43A3_albedo,MCD15A2H_lai,MOD13A1_evi}_{mean,median,max,min}.tif
# Usage: Rscript scripts/analysis/step5.1_composite_vegetation_albedo.R
# Dependencies: R packages terra, raster, foreach, doParallel

# Reference only: the paths below point to internal project storage, where this step of the
# Himawari-ANU study was run, so the script does not run elsewhere as written.

source("~/Workspace/RainfallSpectralAnalysis/SpectralAnalysis/function_SetupForGraphics.R")
library(terra)
library(foreach)
library(doParallel)

cl <- makeCluster(48)
print(cl)
registerDoParallel(cl)

# Input folders.
alb_path <- "/datasets/work/d61-af-soilmoisture/work/MODIS_data/MCD43A3_Albedo/tiff"
lai_path <- "/datasets/work/d61-af-soilmoisture/work/MODIS_data/MCD15A2H_LAI/tiff"
evi_path <- "/datasets/work/d61-af-soilmoisture/work/MODIS_data/MOD13A1_VI/tiff"

# Images of 2016 to 2020.
alb_fl <- list.files(alb_path, pattern = "Albedo_WSA_shortwave_2016|Albedo_WSA_shortwave_2017|Albedo_WSA_shortwave_2018|Albedo_WSA_shortwave_2019|Albedo_WSA_shortwave_2020", full.names = TRUE)
lai_fl <- list.files(lai_path, pattern = "Lai_500m_2016|Lai_500m_2017|Lai_500m_2018|Lai_500m_2019|Lai_500m_2020", full.names = TRUE)
evi_fl <- list.files(evi_path, pattern = "EVI_500m_2016|EVI_500m_2017|EVI_500m_2018|EVI_500m_2019|EVI_500m_2020", full.names = TRUE)

print("--------------------------------------------")
print("| Start to prepare stacks for MODIS pixels |")
print("--------------------------------------------")

# Albedo.
alb_stk <- rast(alb_fl)

alb_mean <- app(alb_stk, fun = mean, na.rm = TRUE, cores = cl)
writeRaster(alb_mean, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MCD43A3_albedo_mean.tif", overwrite = TRUE)
alb_median <- app(alb_stk, fun = median, na.rm = TRUE, cores = cl)
writeRaster(alb_median, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MCD43A3_albedo_median.tif", overwrite = TRUE)
alb_max <- app(alb_stk, fun = max, na.rm = TRUE, cores = cl)
writeRaster(alb_max, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MCD43A3_albedo_max.tif", overwrite = TRUE)
alb_min <- app(alb_stk, fun = min, na.rm = TRUE, cores = cl)
writeRaster(alb_min, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MCD43A3_albedo_min.tif", overwrite = TRUE)

# Leaf area index.
lai_stk <- rast(lai_fl)

lai_mean <- app(lai_stk, fun = mean, na.rm = TRUE, cores = cl)
writeRaster(lai_mean, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MCD15A2H_lai_mean.tif", overwrite = TRUE)
lai_median <- app(lai_stk, fun = median, na.rm = TRUE, cores = cl)
writeRaster(lai_median, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MCD15A2H_lai_median.tif", overwrite = TRUE)
lai_max <- app(lai_stk, fun = max, na.rm = TRUE, cores = cl)
writeRaster(lai_max, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MCD15A2H_lai_max.tif", overwrite = TRUE)
lai_min <- app(lai_stk, fun = min, na.rm = TRUE, cores = cl)
writeRaster(lai_min, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MCD15A2H_lai_min.tif", overwrite = TRUE)

# Enhanced vegetation index.
evi_stk <- rast(evi_fl)

evi_mean <- app(evi_stk, fun = mean, na.rm = TRUE, cores = cl)
writeRaster(evi_mean, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MOD13A1_evi_mean.tif", overwrite = TRUE)
evi_median <- app(evi_stk, fun = median, na.rm = TRUE, cores = cl)
writeRaster(evi_median, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MOD13A1_evi_median.tif", overwrite = TRUE)
evi_max <- app(evi_stk, fun = max, na.rm = TRUE, cores = cl)
writeRaster(evi_max, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MOD13A1_evi_max.tif", overwrite = TRUE)
evi_min <- app(evi_stk, fun = min, na.rm = TRUE, cores = cl)
writeRaster(evi_min, "/datasets/work/d61-af-soilmoisture/work/himawari/pixelwise_metrics/additional_indices/MOD13A1_evi_min.tif", overwrite = TRUE)

print("Finished metrics for MODIS during 2016 - 2020")
print(" ")
