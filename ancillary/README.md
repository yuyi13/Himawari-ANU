# Ancillary data

Files that the [demo](../demo/), the [pipeline](../pipeline/) and the [figure scripts](../scripts/figures/) share (0.7 GB). The inputs of single figures are in [`scripts/figures/source_data/`](../scripts/figures/source_data/).

| File | Content | Source |
|---|---|---|
| `SZAC_v1.4.1_log_2km_1to99percentile.tif` | Coefficient of the solar zenith angle-based calibration (SZAC) of each land pixel in K, 1750 × 2100 values on a grid of 0.02°. Values beyond the 1st and 99th percentiles are set to these limits | [Step 2.2 of the calibration](../pipeline/calibration/) |
| `20150127000000-P1S-ABOM_GEOM_SENSOR-PRJ_GEOS141_2000-HIMAWARI8-AHI.nc` | View zenith and azimuth angles of Himawari-8 for each pixel of the full disk (5500 × 5500 pixels of 2 km) | Bureau of Meteorology |
| `UW_baseline_fit_emis/update2021/{11um,12um}/` | Mean emissivity of each calendar month of 2003–2016 at 10.8 and 12.1 µm on the grid of the full disk, 24 images | UW Baseline Fit Emissivity Database, University of Wisconsin (Seemann et al., 2008) |
| `demo_himawari8/` | Satellite files of 14 September 2019, 04:00 UTC, see [below](#inputs-of-the-demo) | Bureau of Meteorology |
| `demo_lst_series_20190914.tif` | Calibrated LST every two hours on 14 September 2019, see [below](#inputs-of-the-demo) | Public Himawari-ANU collection, by [step 7.2 of the analysis](../scripts/analysis/) |
| `ozflux_sites.csv` | The 22 OzFlux towers of the processing | Compiled for the paper |
| `ozflux_sites_emissivity.csv` | The same table with the emissivity of each tower pixel in each calendar month | [Step 1.2 of the analysis](../scripts/analysis/) |
| `ozflux_longwave_radiation/` | Longwave radiation of the 22 towers, one table per tower | OzFlux Level 3 data, from [step 1.1 of the analysis](../scripts/analysis/) |
| `bom_sites.csv` | 12 sites of the Bureau of Meteorology in the columns of `ozflux_sites.csv`, kept from the first release; no script here reads it | Compiled for the study |
| `australia_coastline.geojson` | Coastline of Australia and its neighbours for the maps | World map of the R package [maps](https://cran.r-project.org/package=maps) 3.4.3, which is based on Natural Earth |

The paper uses 20 of the 22 towers; Howard Springs and Litchfield are left out.

## Columns of the tables

| Column | Content |
|---|---|
| `sitename` | Name of the tower |
| `lat`, `lon` | Position in degrees (WGS 84) |
| `timezone`, `standard_timezone` | Time zone of the site, and a zone with the same standard time without daylight saving |
| `e01` to `e12` | Emissivity in each calendar month, mean of the maps at 10.8 and 12.1 µm |
| `time_x` | Days since 1 January 1800 in local standard time, in steps of 30 minutes (60 minutes at Tumbarumba) |
| `LW_u`, `LW_d` | Upward and downward longwave radiation in W m⁻²; −9999 is missing |

## Inputs of the demo

`demo_himawari8/` serves step 1 of the demo and the [first run of the retrieval](../pipeline/README.md#retrieve-the-lst-of-your-period). It holds the four files of the time step, with the names of the archive:

| File name contains | Content |
|---|---|
| `ABOM_OBS_B14` | Brightness temperature of band 14 (11.2 µm) in K |
| `ABOM_OBS_B15` | Brightness temperature of band 15 (12.4 µm) in K |
| `ABOM_GEOM_SOLAR` | Solar zenith and azimuth angles in degrees |
| `S_NWC_CMA` | Cloud mask of the software NWC/GEO, version 2021.1; `cma` is 1 where a pixel is cloudy |

`demo_lst_series_20190914.tif` serves step 2 of the demo. Its 12 layers are the images from 00:00 to 22:00 Australian Eastern Standard Time, and their names give the time in UTC, from `2019-09-13T14:00Z` to `2019-09-14T12:00Z`. Each value is the mean LST of the clear pixels in a block of 5 × 5 pixels, in K, on a grid of 0.1° (350 × 420 values), rounded to 0.01 K.

## Licences

Each source keeps its own terms; please follow them when you reuse these files.

| File | Terms |
|---|---|
| `SZAC_v1.4.1_log_2km_1to99percentile.tif`, `ozflux_sites.csv`, `ozflux_sites_emissivity.csv`, `bom_sites.csv` | Calculated or compiled by the authors, [MIT](../LICENSE) with the code. The emissivity values come from the UW Baseline Fit Emissivity Database |
| `20150127…-HIMAWARI8-AHI.nc` and the files `ABOM_*` in `demo_himawari8/` | [Bureau of Meteorology Satellite Products](https://doi.org/10.25914/61A609F9E7FFA), NCI Australia, CC BY 4.0; the disclaimer in the attributes of each file applies |
| `S_NWC_CMA_*` in `demo_himawari8/` | [Himawari 8/9 Cloud Mask](https://doi.org/10.25914/az79-5z81), Bureau of Meteorology, NCI Australia, CC BY 4.0; calculated from Himawari data of the Japan Meteorological Agency with software of the EUMETSAT NWC SAF |
| `demo_lst_series_20190914.tif`, and the image in `demo/reference/` | [Himawari-ANU LST](https://doi.org/10.25901/1hww-x877), TERN, CC BY 4.0 |
| `UW_baseline_fit_emis/` | Reprojected and averaged by the authors from the UW Baseline Fit Emissivity Database; please cite Seemann et al. (2008) |
| `ozflux_longwave_radiation/` | Extracted from the Level 3 files of [OzFlux](https://ozflux.org.au/); the data policy of OzFlux applies |
| `australia_coastline.geojson` | Natural Earth, public domain |

Seemann, S. W., Borbas, E. E., Knuteson, R. O., Stephenson, G. R. and Huang, H.-L., 2008. Development of a global infrared land surface emissivity database for application to clear sky sounding retrievals from multispectral satellite radiance measurements. *Journal of Applied Meteorology and Climatology*, *47*(1), 108–123. https://doi.org/10.1175/2007JAMC1590.1
