# Analysis scripts

**Status: Reference-only.** These scripts record the analyses behind the paper and its supplement. They read satellite products and intermediate files that are not public, so they cannot run elsewhere as written. Read them as the method; run the [figure scripts](../figures/) to redraw figures and the supplementary tables from the bundled source data. The scripts that produce the land surface temperature (LST) are in [`pipeline/`](../../pipeline/).

The scripts keep the original paths of the project's storage. In their headers, `<store>` stands for the project data folder, and the header of each script names its inputs and outputs. Step numbers group the scripts by stage, and the suffix gives the order within a stage. The folder [`functions/`](functions/) holds the settings and helpers that most scripts load.

The four Himawari-8 products of the study are the baseline (split-window LST before the calibration), ANU_SZAC (the calibrated LST, version 1.4.1), Chiba (Chiba University) and Copernicus (Copernicus Global Land Service).

The last column names the figures and tables of the paper and its supplement (S) that rest on a step, directly or through a later step. GA is the graphical abstract.

| Step | Script | What it does | Figures and tables |
|---|---|---|---|
| | **1. Tower data** | | |
| 1.1 | `step1.1_download_tower_radiation.R` | Downloads the longwave radiation of the 22 OzFlux towers | Figs. 9–12, 19; Tables 3, S2, S3 |
| 1.2 | `step1.2_look_up_emissivity.R` | Builds the table with the monthly emissivity of each tower pixel | Figs. 9–12, 19; Tables 3, S2, S3 |
| 1.3 | `step1.3_read_chiba_lst.R` | Converts the hourly Chiba LST from its binary format to images of Australia | Figs. 7–16, GA; Tables S2, S3 |
| 1.4 | `step1.4_prepare_tower_lst.R` | Calculates the hourly in-situ LST from longwave radiation and emissivity (Eq. 1) | Figs. 9–12; Tables S2, S3 |
| 1.5 | `step1.5_extract_baseline_lst.R` | Extracts the baseline, the Chiba LST, the solar zenith angle and the in-situ LST at the towers | Figs. 3, 9–12, 19; Tables S1–S3 |
| 1.6 | `step1.6_extract_szac_lst.R` | Extracts the calibrated LST at the towers | Figs. 9–12; Tables S2, S3 |
| 1.7 | `step1.7_extract_copernicus_lst.R` | Extracts the Copernicus LST at the towers | Figs. 9–12, 19; Tables S2, S3 |
| 1.8 | `step1.8_extract_modis_lst.R` | Extracts the best-quality MODIS LST at the towers | Fig. 3 |
| 1.9 | `step1.9_calculate_tower_metrics.R` | Calculates bias and ubRMSE of the four products at each tower, by day and by night | Tables S2, S3 (annual values by day and by night) |
| | **2. Pixel metrics against MODIS and VIIRS** | | |
| 2.1 | `step2.1_match_modis_hours.R` | Matches the calibrated LST with all MODIS LST within 30 minutes of the overpass | Figs. 7, 8, GA |
| 2.2 | `step2.2_match_viirs_hours.R` | Matches the Chiba and Copernicus LST with the VIIRS LST in the same way | Figs. 13, 14, GA |
| 2.3 | `step2.3_subtract_best_modis.R` | Calculates the hourly differences from the best-quality MODIS LST, the sample of the calibration | Fig. 6 |
| 2.4 | `step2.4_subtract_all_modis.R` | Calculates the hourly differences of the four products from all MODIS LST of Terra and of Aqua | Figs. 7, 8, GA |
| 2.5 | `step2.5_subtract_viirs.R` | Calculates the hourly differences of the four products from the VIIRS LST | Figs. 13, 14, GA |
| 2.6 | `step2.6_calculate_pixel_metrics.R` | Calculates bias, ubRMSE and number of valid samples of each pixel for 2016–2020 | Figs. 6–8, 13, 14, GA |
| | **3. Directionality** | | |
| 3.1 | `step3.1_mask_clouds.R` | Applies the cloud mask of the Chiba LST to the baseline and the calibrated LST | Fig. 16 |
| 3.2 | `step3.2_resample_copernicus.R` | Resamples the Copernicus LST from 4.5 km to the 2 km grid | Fig. 16 |
| 3.3 | `step3.3_prepare_solar_angles.R` | Projects the hourly solar angles of the full disk to the Australian grid | Figs. 16, 19 |
| 3.4 | `step3.4_match_viirs_lst.R` | Matches the VIIRS LST and its view zenith angle with the hours of Himawari-8 | Fig. 16 |
| 3.5 | `step3.5_match_viirs_angles.R` | Matches the other view and solar angles of VIIRS | Fig. 16 |
| 3.6 | `step3.6_fit_directionality_similar_angles.R` | Fits the kernel model of Vinnikov et al. (2012) to pairs with similar view zenith angles | – (check) |
| 3.7 | `step3.7_fit_directionality_all_angles.R` | Fits the same model to all pairs | Fig. 16 |
| | **4. Uncertainty and sensitivity** | | |
| 4.1 | `step4.1_add_noise_to_tower_lst.R` | Recalculates the in-situ LST with random noise in radiation and emissivity | Table 3 |
| 4.2 | `step4.2_calculate_tower_uncertainty.R` | Calculates the uncertainty of the in-situ LST of each tower | Table 3 |
| 4.3 | `step4.3_extract_modis_times.R` | Extracts the LST and the exact view time of Terra and Aqua at the towers | Table S1 |
| 4.4 | `step4.4_test_time_window.R` | Tests matching windows of 30, 20, 10 and 5 minutes | Table S1 |
| | **5. Vegetation, albedo and the Copernicus LST** | | |
| 5.1 | `step5.1_composite_vegetation_albedo.R` | Calculates medians and ranges of EVI, LAI and albedo of each pixel | Figs. 17, 18 |
| 5.2 | `step5.2_match_copernicus_modis.R` | Matches the Copernicus LST with the best-quality MODIS LST | Fig. 19 |
| 5.3 | `step5.3_optimise_szac_copernicus.R` | Fits the SZAC coefficient of each pixel for the Copernicus LST | Fig. 19 |
| 5.4 | `step5.4_apply_szac_copernicus.R` | Calibrates the hourly Copernicus LST with these coefficients | Fig. 19 |
| 5.5 | `step5.5_extract_szac_copernicus_lst.R` | Extracts the calibrated Copernicus LST at the towers | Fig. 19 |
| | **6. Figures from the full maps** | | |
| 6.1 | `step6.1_plot_graphical_abstract.R` | Plots the bias maps of the graphical abstract | GA |
| 6.2 | `step6.2_plot_szac_patterns.R` | Plots the SZAC coefficients and values, and relates them to vegetation and albedo | Figs. 4, 5, 17, 18 |
| 6.3 | `step6.3_plot_pixel_metrics.R` | Plots the maps of bias, ubRMSE and number of samples | Figs. 6–8, 13 |
| 6.4 | `step6.4_plot_valid_pixels.R` | Plots the improvement against VIIRS by number of valid samples | Fig. 14 |
| 6.5 | `step6.5_plot_viirs_examples.R` | Plots the four products and the VIIRS LST for one overpass | Fig. 15 |
| 6.6 | `step6.6_plot_directionality_copernicus.R` | Plots the directionality weights, and the calibration of the Copernicus LST | Figs. 16, 19 |
| | **7. Inputs of the public parts of this repository** | | |
| 7.1 | `step7.1_extract_figure_source_data.R` | Reduces the tower tables and the maps of the study area to the [source data](../figures/source_data/) of the figure and table scripts | Figs. 1, 3, 9–12; Tables S2, S3 |
| 7.2 | `step7.2_extract_demo_series.R` | Extracts the LST of 14 September 2019 from the public collection: 12 images averaged to 10 km, and the image of 04:00 UTC at 2 km | The [demo](../../demo/) |

Step 7.2 is the exception among the scripts: it reads only the public collection, so it runs on any computer with a network connection.

## Notes on the scripts

These points matter for anyone who reads the code next to the paper.

- Steps marked *check* tested an assumption, and the paper does not show their result.
- `ZAC` and `zac` in the code are the working names of SZAC.
- The ubRMSE is calculated as the standard deviation of the differences.
- The dates in some scripts are those of their last run, which extended the series or added a product. The study covers 2016–2020 throughout.
- Steps 1.6 to 1.8 label the hours in the local time of each site, with daylight saving where it applies. The later steps join the tables by row and take the standard time of step 1.4, so the labels do not matter.
- Step 1.6 uses a time zone that the version of 2024 did not define. The line is restored from the script that was run.
- Steps 3.6 and 3.7 describe in their first lines how they differ from Ermida et al. (2017).
- Step 6.5 is set to the overpass of 20 December 2019. Fig. 15 also shows 20 June 2019.
- The maps of stage 6 were finished in PowerPoint. The gridded data that they show are not archived.
- Several scripts were not part of the first release and come from the project's archive: steps 1.3, 1.4, 1.7, 1.8, 3.2, 3.3, 4.3, 5.5 and 6.4. Steps 7.1 and 7.2 are new.

## References

- Ermida, S. L., DaCamara, C. C., Trigo, I. F., Pires, A. C., Ghent, D. and Remedios, J., 2017. Modelling directional effects on remotely sensed land surface temperature. *Remote Sensing of Environment*, *190*, 56–69. https://doi.org/10.1016/j.rse.2016.12.008
- Vinnikov, K. Y., Yu, Y., Goldberg, M. D., Tarpley, D., Romanov, P., Laszlo, I. and Chen, M., 2012. Angular anisotropy of satellite observations of land surface temperature. *Geophysical Research Letters*, *39*(23). https://doi.org/10.1029/2012GL054059
