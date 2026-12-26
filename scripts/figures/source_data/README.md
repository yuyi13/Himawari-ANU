# Figure source data

These files are the inputs of the figure and table scripts in [`scripts/figures/`](../). They were extracted in December 2026 from the project's processing store by [`scripts/analysis/step7.1_extract_figure_source_data.R`](../../analysis/step7.1_extract_figure_source_data.R). The data of Table S1 are the results of [step 4.4 of the analysis](../../analysis/) as they stood when the paper was submitted.

- **Maps** are GeoTIFF or GeoJSON in longitude and latitude (EPSG:4326).
- **Tables** are CSV with empty cells for missing values. LST is land surface temperature in K.
- **Towers** carry the names of [`ancillary/ozflux_sites.csv`](../../../ancillary/ozflux_sites.csv), which gives their coordinates. The tables hold the 20 towers of the paper.
- **Products** are `baseline` (split-window LST before calibration), `chiba` (Chiba University), `copernicus` (Copernicus Global Land Service) and `anu_szac` (calibrated LST, version 1.4.1).

| File | Fig. or table | Contents, columns and units |
|---|---|---|
| `fig01_chiba_lst_20160101.tif` | 1a | Chiba LST of the full disk on 1 January 2016, 00:00 UTC, in K. Every eighth pixel in each direction, on a grid of 0.16° (750 × 750 values), rounded to 0.1 K |
| `fig01_land_cover.tif` | 1b, 1c | Land cover of Australia in seven classes: 101 water, 102 cropland, 103 pasture, 104 grassland, 105 shrubland, 106 woodland, 107 urban. 3500 × 4200 values on a grid of 0.01°, grouped from the Dynamic Land Cover Dataset, version 2.1 |
| `fig01_coastline.geojson` | 1a | Coasts and borders between 85° and 180° E, simplified to 0.04° |
| `fig03_wombat_state_forest_pairs.csv` | 3a | 601 matched hours of 2016–2020 at Wombat State Forest: `solar_angle` (solar zenith angle in degrees), `baseline` and `modis` (LST in K) |
| `fig03_wombat_state_forest_solar_angle.csv` | 3b | 14 hours of 2 January 2016 at the same site: `local_time` (standard time) and `solar_angle` (degrees) |
| `fig09_tower_metrics.csv` | 9, 10; Tables S2, S3 | 1,200 rows, 20 towers by five seasons by three periods by four products: `site`, `season` (`annual`, `spring`, `summer`, `autumn`, `winter`), `period` (`all_day`, `daytime`, `nighttime`), `product`, `n_hours` (number of hours in which all products and the tower have a value), `bias_k` and `ubrmse_k` (K, six decimals) |
| `fig11_hourly_bias.csv` | 11 | 1,920 rows, 20 towers by 24 hours by four products: `site`, `hour` (local standard time), `product`, `n_hours` and `bias_k` (K) |
| `fig12_diurnal_examples.csv` | 12 | 600 rows, 150 hours at each of four towers: `site`, `local_time` (standard time), and the LST in K of the tower (`in_situ`) and of the four products |
| `tabS01_time_window.csv` | Table S1 | 80 rows, 20 towers by four time windows: `site`, `window_min` (30, 20, 10 or 5 minutes before and after the overpass of MODIS), `n_hours` (number of hours in the window with a baseline value), `bias_k` and `ubrmse_k` of the baseline against the MODIS LST (K) |

## Licences

Each source keeps its own terms; please follow them when you reuse these files.

| File | Terms |
|---|---|
| `fig01_chiba_lst_20160101.tif`, columns and rows `chiba` in the tables | Himawari-8/AHI LST gridded data are distributed by the Center for Environmental Remote Sensing (CEReS), Chiba University, Japan. Please cite [Yamamoto et al. (2018)](https://doi.org/10.2151/jmsj.2018-005), [Yamamoto and Ishikawa (2018)](https://doi.org/10.2151/jmsj.2018-004) and [Yamamoto et al. (2022)](https://doi.org/10.1016/j.isprsjprs.2022.07.008) |
| `fig01_land_cover.tif` | Dynamic Land Cover Dataset, version 2.1 (Lymburner et al., 2015), Geoscience Australia, CC BY 4.0 |
| `fig01_coastline.geojson` | World map of the R package [maps](https://cran.r-project.org/package=maps) 3.4.3, based on Natural Earth, public domain |
| Columns and rows `copernicus` in the tables | Copernicus Global Land Service; free use with attribution to the service |
| Column `modis`, and the metrics against MODIS in `tabS01_time_window.csv` | MOD11A1 and MYD11A1, Collection 6, NASA; no restrictions on reuse |
| Column `in_situ` and the metrics against the towers | Calculated by the authors from OzFlux Level 3 data; the data policy of [OzFlux](https://ozflux.org.au/) applies |
| Everything else | Calculated by the authors, [MIT](../../../LICENSE) with the code |
