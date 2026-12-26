# Pipeline

The pipeline turns the brightness temperatures of Himawari-8/9 into land surface temperature (LST) of Australia at 2 km for every 10-minute time step. It has two workflows:

| Folder | What it does | Data | Where it runs | Status |
|---|---|---|---|---|
| [`retrieval/`](retrieval/) | Retrieves the calibrated and cloud-masked LST of a chosen period | Satellite files of the Bureau of Meteorology, from the public data server of the National Computational Infrastructure (NCI) | A laptop | Runnable with external data |
| [`calibration/`](calibration/) | Fitted the calibration coefficient of every pixel to the best-quality MODIS LST of 2016–2020 | The baseline LST of 2016–2020, which is not public, and MODIS LST | The high-performance computing (HPC) environment of the NCI | Reference-only |

The calibration ran once. Its result is [`ancillary/SZAC_v1.4.1_log_2km_1to99percentile.tif`](../ancillary/), which the retrieval reads.

## Retrieve the LST of your period

The retrieval needs R with the package `terra` (tested with R 4.5), and it runs on a laptop. The satellite files are public, so no account is needed. One command, started from the root of the repository, downloads them and retrieves the LST:

```bash
Rscript pipeline/retrieval/retrieve_himawari_lst.R \
  --start 2019-12-20T00:00 --end 2019-12-20T10:00 --step 120 --download yes
```

The example gives six images of 20 December 2019, one every two hours from 10:00 to 20:00 Australian Eastern Standard Time. Fig. 15 of the paper shows the LST of 04:00 UTC on this day. Without any option, the script retrieves 14 September 2019, 04:00 UTC, the time step of the [demo](../demo/), whose satellite files are part of this repository.

| Option | Meaning |
|---|---|
| `--start`, `--end` | First and last time step in UTC, in the form `2019-12-20T00:00`. Without `--end`, the script retrieves one time step |
| `--step` | Minutes between the time steps, a multiple of 10 (default 10) |
| `--download` | `yes` fetches missing satellite files from the NCI (default `no`) |
| `--input` | Folder of the satellite files. The default is `pipeline/retrieval/inputs/` with `--download yes`, and otherwise the bundled `ancillary/demo_himawari8/` |
| `--output` | Folder of the images (default `pipeline/retrieval/outputs/`) |
| `--ancillary` | Folder of the coefficients, view angles and emissivity (default `ancillary/`) |

Git ignores the two default folders `inputs/` and `outputs/`.

| | One time step | One day, every 10 minutes |
|---|---|---|
| Satellite files | 100 MB | 14 GB |
| Download at 4 MB per second | 25 seconds | 1 hour |
| Calculation on an Apple silicon Mac | 2 seconds, 1.4 GB of memory | 2 to 5 minutes, 2.0 GB of memory |
| Images | 3 to 4 MB | 0.4 to 0.6 GB |

The times come from the tests described below. Finished images are kept, so the same command continues a run that stopped. A time step with a missing satellite file gets no image, and the script reports it. Every day has two such gaps, at 02:40 and 14:40 UTC, when the satellite takes no image of the full disk.

### Satellite files

The NCI keeps the files in two public collections:

| Input, one file per time step | File name | Collection |
|---|---|---|
| Brightness temperatures of bands 14 (11.2 µm) and 15 (12.4 µm) | `<YYYYMMDDHHMM>00-P1S-ABOM_OBS_B{14,15}-PRJ_GEOS141_2000-HIMAWARI{8,9}-AHI.nc` | `ra22`, [Bureau of Meteorology Satellite Products](https://doi.org/10.25914/61A609F9E7FFA) |
| Solar zenith angle | `<YYYYMMDDHHMM>00-P1S-ABOM_GEOM_SOLAR-PRJ_GEOS141_2000-HIMAWARI{8,9}-AHI.nc` | `ra22` |
| Cloud mask | `S_NWC_CMA_HIMA0{8,9}_HIMA-N-NR_<YYYYMMDD>T<HHMM>00Z.nc` | `rv74`, [Himawari 8/9 Cloud Mask](https://doi.org/10.25914/az79-5z81) |

- **Period.** Both collections start in July 2015. On 26 December 2026 the server held the observations until the end of October 2026 and the cloud masks until the end of April 2026. The retrieval needs both.
- **Satellite.** The script takes Himawari-8 until 13 December 2022, 04:50 UTC, and Himawari-9 afterwards, as the [public LST collection](https://doi.org/10.25901/1hww-x877) does. The coefficients were fitted to Himawari-8 and serve both satellites.
- **Own files.** `--input` may name a folder that holds the files side by side or in the folders of the archive, `YYYY/MM/DD/HHMM/` for the observations and `YYYY/MM/DD/` for the cloud masks.
- **Licences.** The NCI publishes both the observations and the cloud masks under CC BY 4.0. The Bureau of Meteorology calculated the cloud masks from Himawari data of the Japan Meteorological Agency with software of the EUMETSAT NWC SAF. Please name these sources when you use or pass on the files.

Emissivity, view angles and coefficients come from [`ancillary/`](../ancillary/).

### Images

Each image is a GeoTIFF with the LST in K, named `<YYYYMMDDHHMM>00_AHI_ANU_LSTv1.4.1_AusSubset.tif`. It has 1750 × 2100 values on a grid of 0.02° (112–154° E, 45–10° S). Sea and clouds have no value.

[`functions/satellite_files.R`](retrieval/functions/satellite_files.R) finds and downloads the satellite files. [`functions/lst_retrieval.R`](retrieval/functions/lst_retrieval.R) holds one function for each step of the calculation: pixel selection, split-window algorithm, calibration and cloud mask. It calculates only the land pixels of Australia, which gives the same values as the full disk with a fraction of the memory.

<p align="center">
  <img src="../docs/assets/figures/fig05_lst_examples.jpg" width="640" alt="Sixteen maps of Australia: emissivity, SZAC value, baseline LST and calibrated LST around the equinoxes and solstices of 2016.">
  <br><em>Emissivity, SZAC value, baseline and calibrated LST in four seasons of 2016 (Fig. 5 of the paper). White areas on land are cloudy.</em>
</p>

### Tested so far

The images were compared value by value in December 2026, with R 4.5 and `terra` 1.8.93 on an Apple silicon Mac:

- **1 January 2016, 00:00 and 00:10 UTC** (files of version 1.0.0): no difference from the images of that version.
- **14 September 2019, 04:00 UTC** (files in this repository), **20 December 2019**, every two hours from 00:00 to 10:00 UTC, **13 December 2022, 05:00 UTC**, the first time step of Himawari-9, and **15 July 2024, 02:00 and 14:00 UTC** (files downloaded by the script): the same gaps as the [public LST collection](https://doi.org/10.25901/1hww-x877) and no difference above 0.005 K, which is the rounding of the collection.

- **A whole day in one run**: 142 time steps, each with a copy of the files in this repository, took 2 minutes and gave 142 equal images. The script reported the two daily gaps.

A whole day of downloaded files and other operating systems have not been tested.

## Method

The equation numbers are those of the [paper](https://doi.org/10.1016/j.rse.2024.114176).

**Baseline.** A split-window algorithm ([Yu et al., 2009](https://doi.org/10.1109/TGRS.2008.2006180), [2012](https://doi.org/10.1109/TGRS.2011.2162338)) gives the LST from the brightness temperatures of bands 14 and 15, $T_{11}$ and $T_{12}$, the mean emissivity $\varepsilon$ of the two bands and the view zenith angle $\theta_{view}$. Day and night are divided at a solar zenith angle of 85° (Eqs. 2 and 3):

$$LST_{day}=35.022546+1.018212\,T_{11}+1.263787\,(T_{11}-T_{12})-39.387858\,\varepsilon+0.609744\,(T_{11}-T_{12})(\sec\theta_{view}-1)$$

$$LST_{night}=36.160667+1.012895\,T_{11}+1.022203\,(T_{11}-T_{12})-38.909505\,\varepsilon+0.669541\,(T_{11}-T_{12})(\sec\theta_{view}-1)$$

The coefficients are those for a dry atmosphere in Table II of [Yu et al. (2012)](https://doi.org/10.1109/TGRS.2011.2162338).

> **Correction of Eq. (2).** The paper prints the first number of Eq. (2) as 30.022546. This is a typing error, and the correct value is 35.022546, as in Yu et al. (2012) and above. The code and the public LST collection use the correct value, and so do the baseline and calibrated LST that the paper evaluates. The error affects the printed equation alone.

**Calibration.** The solar zenith angle-based calibration (SZAC) describes the difference between the daytime baseline and the MODIS LST as a function of the solar zenith angle $\theta_{solar}$. One coefficient for every pixel, $Coeff$ in K, sets its size (Eq. 4), and the calibrated LST is the baseline minus the SZAC value (Eq. 6):

$$SZAC=Coeff\cdot\ln(\cos\theta_{solar}+1),\qquad LST_{SZAC}=LST_{day}-SZAC$$

The value is largest around midday and small at the change from day to night. The night-time LST stays as it is.

## Calibration

These scripts fitted the coefficients for the paper. They keep the original paths of the project storage, written below as `<store>`.

- **System.** Steps 1.1, 1.2 and 2.1 ran on Gadi, the supercomputer of the [NCI](https://nci.org.au) in Canberra, with 24 processes on one node. Step 2.2 ran on a second HPC system.
- **Access.** An account on Gadi needs an NCI project with computing time. The solar zenith angle is read in place from the collection `ra22`, whose NCI project you join.
- **Other inputs.** The MODIS LST came from the tiles of MOD11A1 and MYD11A1, Collection 6, on the storage of the NCI. NASA now distributes Collection 6.1 of [MOD11A1](https://doi.org/10.5067/MODIS/MOD11A1.061) and [MYD11A1](https://doi.org/10.5067/MODIS/MYD11A1.061). The hourly baseline LST of 2016–2020 is not public. The retrieval calculates the baseline of each time step on the way to the calibrated LST, and the [demo](../demo/) maps it.

| Step | Script | What it does | Writes to |
|---|---|---|---|
| | **1. MODIS reference** | | |
| 1.1 | `step1.1_mosaic_modis_lst.R` | Mosaics the daily MODIS LST of Terra and Aqua with the view time of each pixel | `<store>/MODIS_LST/` |
| 1.2 | `step1.2_mosaic_modis_quality.R` | Keeps the pixels whose LST error is at most 1 K according to the quality flags | `<store>/MODIS_LST/` |
| | **2. Calibration** | | |
| 2.1 | `step2.1_match_himawari_modis.R` | Matches the hourly baseline and the solar zenith angle with the MODIS LST within 30 minutes of the overpass | `<store>/processed/` |
| 2.2 | `step2.2_optimise_szac.R` | Fits the coefficient of each pixel with at least 100 matched samples by minimising the root mean square error with `optim(method = "Brent")` | `<store>/ZAC/Brent/`, released in [`ancillary/`](../ancillary/) |

<p align="center">
  <img src="../docs/assets/figures/fig04_szac_coefficients.jpg" width="480" alt="Map of the SZAC coefficient of Australia, about 2 to 10 K, largest in the arid interior and smallest along the east coast, in Tasmania and at Lake Eyre.">
  <br><em>SZAC coefficients of 2016–2020 (Fig. 4 of the paper).</em>
</p>

The evaluation of the calibrated LST is in [`scripts/analysis/`](../scripts/analysis/).
