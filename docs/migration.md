# Path changes of December 2026

In December 2026 the repository moved to the RECAP layout: unnumbered top-level folders, one `pipeline/` folder for the calibration and the retrieval, a demo in two steps, one file per figure, and generated files kept out of Git. Version 2.0.0 is the first release with this layout; version 1.0.0 of April 2024 has the earlier one. The last commit with the earlier layout is [`2f7e9cb`](https://github.com/yuyi13/Himawari-ANU/tree/2f7e9cbeac16208ad3f6e32a6d5d412f9026c7f6); every file named below can still be read there.

| Before | Now | Note |
|---|---|---|
| `0_ancillary/` | `ancillary/` | Files unchanged; three tables have new names, and the coastline for the maps and the time series of the demo were added |
| `1_operational_scripts/` | `pipeline/retrieval/`, `demo/`, `ancillary/demo_himawari8/` | The retrieval takes its period and folders from the command line and can download the satellite files. It changes to Himawari-9 on 13 December 2022, 05:00 UTC, as the public collection does; the earlier script changed on 1 October 2022. A time step with a missing satellite file gets no image; the earlier script wrote an image without values. All other results are unchanged. The satellite files in the repository are now those of 14 September 2019, 04:00 UTC, a clear day; before, they were those of 1 January 2016, 00:00 and 00:10 UTC |
| `2_experimental_scripts/` | `pipeline/calibration/`, `scripts/analysis/` | Calibration of the baseline, and its evaluation |
| `3_figure_scripts/` | `scripts/figures/`, `scripts/analysis/` | Runnable scripts with their source data, and the tables of the supplement; the plotting scripts that need large maps are step 6 of the analysis |
| `4_ozflux_longwaveRad/` | `ancillary/ozflux_longwave_radiation/` | Files unchanged |
| `figures/` | `docs/assets/figures/` | Images of the README |

## Scripts

### Pipeline

| Before | Now, in `pipeline/` |
|---|---|
| `2_experimental_scripts/03_mosaic_modis_multi_locations.R` | `calibration/step1.1_mosaic_modis_lst.R` |
| `2_experimental_scripts/04_mosaic_modis_QClayer.R` | `calibration/step1.2_mosaic_modis_quality.R` |
| `2_experimental_scripts/06_prep_timeEqual_stack.R` | `calibration/step2.1_match_himawari_modis.R` |
| `2_experimental_scripts/07_optimise_SZAC_Brent.R` | `calibration/step2.2_optimise_szac.R` |
| `1_operational_scripts/AHI_LSTv1.4.1_Operational_H9.R` | `retrieval/retrieve_himawari_lst.R` |

### Analysis

| Before | Now, in `scripts/analysis/` |
|---|---|
| `2_experimental_scripts/01_extract_var_from_server.R` | `step1.1_download_tower_radiation.R` |
| `2_experimental_scripts/02_emis_lookup.R` | `step1.2_look_up_emissivity.R` |
| `2_experimental_scripts/14_extractLST_baseline_against_in_situ.R` | `step1.5_extract_baseline_lst.R` |
| `2_experimental_scripts/15_extractLST_szac_against_in_situ.R` | `step1.6_extract_szac_lst.R` |
| `2_experimental_scripts/16_metrics_dayNnight.R` | `step1.9_calculate_tower_metrics.R` |
| `2_experimental_scripts/08_prep_utc_hourly_modis.R` | `step2.1_match_modis_hours.R` |
| `2_experimental_scripts/09_prep_utc_hourly_viirs.R` | `step2.2_match_viirs_hours.R` |
| `2_experimental_scripts/10_pixelwise_diff_MODISbest.R` | `step2.3_subtract_best_modis.R` |
| `2_experimental_scripts/11_pixelwise_diff_MODISall.R` | `step2.4_subtract_all_modis.R` |
| `2_experimental_scripts/12_pixelwise_diff_VIIRS.R` | `step2.5_subtract_viirs.R` |
| `2_experimental_scripts/13_polar_pixelwise_metrics.R` | `step2.6_calculate_pixel_metrics.R` |
| `2_experimental_scripts/05_apply_cloud_mask.R` | `step3.1_mask_clouds.R` |
| `2_experimental_scripts/17_prep_viirs_lst_rsts.R` | `step3.4_match_viirs_lst.R` |
| `2_experimental_scripts/18_prep_viirs_geometry_rsts.R` | `step3.5_match_viirs_angles.R` |
| `2_experimental_scripts/19_directionality_minVZAdiff.R` | `step3.6_fit_directionality_similar_angles.R` |
| `2_experimental_scripts/20_directionality_allVZA.R` | `step3.7_fit_directionality_all_angles.R` |
| `2_experimental_scripts/21_in_situ_add_noise.R` | `step4.1_add_noise_to_tower_lst.R` |
| `2_experimental_scripts/22_in_situ_uncertainty_metrics.R` | `step4.2_calculate_tower_uncertainty.R` |
| `2_experimental_scripts/23_temporal_window_sensitivity.R` | `step4.4_test_time_window.R` |
| `2_experimental_scripts/24_calc_vi_albedo_median.R` | `step5.1_composite_vegetation_albedo.R` |
| `2_experimental_scripts/25_prep_copernicus_rsts.R` | `step5.2_match_copernicus_modis.R` |
| `2_experimental_scripts/26_optimise_SZAC_copernicus.R` | `step5.3_optimise_szac_copernicus.R` |
| `2_experimental_scripts/27_copernicus_with_SZAC.R` | `step5.4_apply_szac_copernicus.R` |
| `3_figure_scripts/0_graphic_abstract.R` | `step6.1_plot_graphical_abstract.R` |
| `3_figure_scripts/2_fig_szac.R` | `step6.2_plot_szac_patterns.R` |
| `3_figure_scripts/3_fig_modis.R` | `step6.3_plot_pixel_metrics.R` |
| `3_figure_scripts/7_fig_viirs_difference.R` | `step6.5_plot_viirs_examples.R` |
| `3_figure_scripts/8_fig_additional.R` | `step6.6_plot_directionality_copernicus.R` |

### Figures

| Before | Now, in `scripts/figures/` |
|---|---|
| `3_figure_scripts/1_fig_study_area.R` | `fig01_study_area.R` |
| `3_figure_scripts/4_fig_season_stats_v1.4.R` | `fig09_seasonal_bias.R` |
| `3_figure_scripts/5_fig_hourly_plot_v1.4.R` | `fig11_hourly_bias.R` |
| `3_figure_scripts/6_fig_diurnal_example_v1.4.R` | `fig12_diurnal_examples.R` |

### Files with a new name

| Before | Now |
|---|---|
| `0_ancillary/BoMSites_LatLon.csv` | `ancillary/bom_sites.csv` |
| `0_ancillary/OzFluxSites_LatLon.csv` | `ancillary/ozflux_sites.csv` |
| `0_ancillary/emis_lookup.csv` | `ancillary/ozflux_sites_emissivity.csv` |
| `figures/experimental_design.jpg` | `docs/assets/figures/fig02_experimental_design.jpg` |
| `figures/lst_examples.jpg` | `docs/assets/figures/fig05_lst_examples.jpg` |
