<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/assets/recap/readme-banner-dark.svg">
    <img alt="Himawari-ANU · Solar zenith angle-calibrated Himawari-8 LST collection" src="docs/assets/recap/readme-banner-light.svg" width="100%">
  </picture>
</p>

<p align="center">
  <a href="https://github.com/yuyi13"><img alt="RECAP: Pipeline" src="docs/assets/recap/recap-pipeline.svg"></a>
  <a href="https://github.com/yuyi13"><img alt="RECAP: Reproduction" src="docs/assets/recap/recap-reproduction.svg"></a>
  <a href="https://doi.org/10.1016/j.rse.2024.114176"><img alt="Article: Remote Sensing of Environment 2024" src="https://img.shields.io/badge/article-RSE%202024-FF6C00"></a>
  <a href="https://doi.org/10.25901/1hww-x877"><img alt="Data: TERN" src="https://img.shields.io/badge/data-TERN-0F3540"></a>
  <a href="https://doi.org/10.5281/zenodo.10929485"><img alt="Code archive: Zenodo" src="https://img.shields.io/badge/code%20archive-Zenodo-1682D4"></a>
  <a href="LICENSE"><img alt="Licence: MIT" src="https://img.shields.io/badge/licence-MIT-yellow"></a>
</p>

# Solar zenith angle-based calibration of Himawari-8 land surface temperature for correcting diurnal retrieval error characteristics

This repository accompanies Yu et al. (2024), which is published in *Remote Sensing of Environment*. The daytime land surface temperature (LST) of the geostationary satellite Himawari-8 departs from the LST of the polar-orbiting MODIS sensors by several kelvin, and the size of this difference changes with the solar zenith angle. The study describes this cross-sensor inconsistency as a function of the solar zenith angle, with one coefficient for every 2 km pixel of Australia, and removes it from the Himawari-8 LST. The resulting Himawari-ANU collection gives the LST of the continent every 10 minutes since July 2015. The repository holds a runnable demonstration, a pipeline that retrieves the LST of a chosen period from public satellite files, the scripts that fitted the calibration, the files of the 19 figures and the supplementary tables of the paper, and the scripts of the analyses.

## Scientific background

Himawari-8 observes Asia and Oceania every 10 minutes (Bessho et al., 2016) and resolves the daily course of LST. Its daytime LST departs from that of polar-orbiting satellites, because the viewing geometries, the sensors and the retrieval algorithms differ. Earlier studies mostly analysed the directionality of LST, which is its dependence on the viewing and illumination angles. Systematic differences between the platforms received less attention.

The difference between Himawari-8 and MODIS is linked to the position of the sun: it is largest around midday, when the solar zenith angle is small, and decreases towards sunrise and sunset. The Solar Zenith Angle-based Calibration (SZAC) builds on this link. It describes the difference from the best-quality MODIS LST (Wan, 2014) as a logarithmic function of the solar zenith angle, with one coefficient for every pixel, and subtracts it from the daytime LST of Himawari-8. The LST before the calibration, called the baseline, comes from a split-window algorithm (Yu et al., 2009, 2012), which uses the brightness temperatures of Himawari-8 (Bureau of Meteorology, 2021) and the monthly emissivity of the UW Baseline Fit Emissivity Database (Seemann et al., 2008). The equations are in [`pipeline/README.md`](pipeline/README.md#method).

The study covers Australia from 2016 to 2020. Against the LST of 20 OzFlux towers (Beringer et al., 2016), the calibration reduces the mean daytime bias from 4.23 K to 1.41 K, and the unbiased root mean square error (ubRMSE) from 3.74 K to 3.24 K.

<p align="center">
  <img src="docs/assets/figures/graphical_abstract.jpg" width="100%" alt="Graphical abstract: maps of the bias against Terra, Aqua and VIIRS before and after the calibration, map of the calibration coefficient, and box plots of the hourly bias of four Himawari-8 products at 20 OzFlux towers">
  <br><em>Graphical abstract: the calibration coefficient, and the bias of the LST before and after the calibration.</em>
</p>

## Repository map

| Folder | What it holds | Status |
|---|---|---|
| [`demo/`](demo/) | A demonstration in two steps: the LST of one time step and that of one day | Runnable |
| [`pipeline/retrieval/`](pipeline/retrieval/) | Calibrated LST of a chosen period, from the public satellite files at the National Computational Infrastructure (NCI) | Runnable with external data |
| [`pipeline/calibration/`](pipeline/calibration/) | Fit of the calibration coefficients to the MODIS LST of 2016–2020, as calculated for the paper; needs the high-performance computing (HPC) environment of the NCI | Reference-only |
| [`scripts/figures/`](scripts/figures/) | One file for each of the 19 figures of the paper and for the graphical abstract, and one for the three supplementary tables, with the source data of the scripts | Runnable |
| [`scripts/analysis/`](scripts/analysis/) | The analyses of the paper and its supplement, and the extraction of the source data | Reference-only |
| [`ancillary/`](ancillary/) | Calibration coefficients, emissivity, view angles, tower data and demo inputs | Data |
| [`docs/`](docs/) | README images, RECAP assets and the path changes of December 2026 | Documentation |

*Runnable* means that the command completes with the files in this repository. *Runnable with external data* means that the workflow downloads its inputs from a public archive, here without an account. *Reference-only* scripts record the published processing; they need inputs that are not public.

## Quick start

Clone the repository, which downloads 0.8 GB, and run the demo:

```bash
git clone https://github.com/yuyi13/Himawari-ANU.git
cd Himawari-ANU
Rscript demo/demo.R
```

The demo needs R with the package `terra` (tested with R 4.5), takes a few seconds and has two steps. Both show 14 September 2019, one of the clearest days of the collection.

### Step 1: retrieve the LST of one time step

The demo calculates the baseline LST of 14 September 2019, 04:00 UTC (14:00 Australian Eastern Standard Time, AEST), from the brightness temperatures of Himawari-8. It then subtracts the SZAC value, which grows as the sun climbs:

<p align="center">
  <img src="docs/assets/figures/fig03_szac_concept.jpg" width="640" alt="Concept of the calibration at Wombat State Forest (Fig. 3)">
  <br><em>Concept of the calibration at Wombat State Forest, Victoria (Fig. 3): (a) difference between baseline and MODIS LST against the solar zenith angle (SZA) in 2016–2020, with the fitted function; (b) SZAC value during 2 January 2016.</em>
</p>

The result is the calibrated LST, without values under clouds:

<p align="center">
  <img src="docs/assets/figures/fig_demo_step1_retrieval.png" width="100%" alt="Output of step 1: emissivity, SZAC value, baseline LST and calibrated LST on 14 September 2019, 04:00 UTC">
  <br><em>Output of step 1: emissivity, SZAC value, baseline LST and calibrated LST at 2 km on 14 September 2019, 04:00 UTC. White areas on land are cloudy.</em>
</p>

### Step 2: plot the LST time series

The LST of 14 September 2019 at every second hour is saved in this repository, as an extract of the public collection, averaged from 2 km to 10 km. The demo reads the 12 maps and plots them:

<p align="center">
  <img src="docs/assets/figures/fig_demo_step2_lst_series.png" width="100%" alt="Output of step 2: LST of Australia every two hours on 14 September 2019">
  <br><em>Output of step 2: LST at 10 km every two hours on 14 September 2019 (AEST). The median LST of the land rises from 285 K at 06:00 to 321 K at 14:00 and falls to 293 K at 22:00. White areas on land are cloudy.</em>
</p>

## Run the pipeline

The retrieval runs for a period of your choice, because the NCI serves the satellite files of the Bureau of Meteorology without an account. The calibration depends on the computing environment and the data of the study. Its result, the coefficients, is part of this repository.

| Pipeline | Result | Data | Where it runs |
|---|---|---|---|
| [`pipeline/retrieval/`](pipeline/retrieval/) | Calibrated LST of Australia at 2 km for every 10-minute time step | Brightness temperatures, solar angles and cloud masks from the public data server of the NCI | A laptop |
| [`pipeline/calibration/`](pipeline/calibration/) | One calibration coefficient for every 2 km pixel | The baseline LST of 2016–2020, which is not public, and MODIS LST | The HPC environment of the NCI |

Give the first and the last time step in UTC. The option `--download yes` fetches the satellite files, about 100 MB for each time step:

```bash
Rscript pipeline/retrieval/retrieve_himawari_lst.R \
  --start 2019-12-20T00:00 --end 2019-12-20T10:00 --step 120 --download yes
```

This example retrieves six images of 20 December 2019, one every two hours, and takes a few minutes, mostly for the download of 0.6 GB. Without `--step`, the script retrieves every 10 minutes; one day then needs 14 GB of satellite files. The coefficients are fixed, so a single image can be calculated without a long record.

Together, the two pipelines go through three stages. The numbers are the steps in the script names:

| Stage | Script | What it does |
|---|---|---|
| MODIS reference | `calibration/`, steps 1.1 and 1.2 | Mosaic the daily LST of Terra and Aqua and keep the pixels with an expected error of at most 1 K |
| Calibration | `calibration/`, steps 2.1 and 2.2 | Match the baseline with the MODIS LST within 30 minutes and fit the coefficient of every pixel |
| Retrieval | `retrieval/retrieve_himawari_lst.R` | Calculate the baseline of each time step, subtract the SZAC value from the daytime LST and mask the clouds |

[`pipeline/README.md`](pipeline/README.md) holds the equations, the options of the retrieval, the names and sources of the satellite files, and what has been tested.

## Reproduce the figures

```bash
Rscript scripts/figures/fig09_seasonal_bias.R    # one figure
for f in scripts/figures/fig[0-9]*.R; do Rscript "$f"; done    # every scripted figure
Rscript scripts/figures/tabS01_S03_supplement_tables.R    # the tables of the supplement
```

Each script reads only `scripts/figures/source_data/` and `ancillary/`, and writes to `scripts/figures/outputs/`. Seven of the 19 figures have a script. The other 12 and the graphical abstract are PowerPoint files, the sources of the published figures. Except for Fig. 2, they hold their maps and plots as pictures, because the gridded data behind them are not archived. [`scripts/figures/README.md`](scripts/figures/README.md) lists the packages of each script, and [`scripts/figures/source_data/README.md`](scripts/figures/source_data/README.md) describes every data file.

| Fig. | What it shows | File in `scripts/figures/` |
|---|---|---|
| | **Paper** | |
| – | Graphical abstract | `fig00_graphical_abstract.pptx` |
| 1 | Study area: disk of Himawari-8, land cover and OzFlux towers | `fig01_study_area.R` |
| 2 | Experimental design | `fig02_experimental_design.pptx` |
| 3 | Concept of the calibration at Wombat State Forest | `fig03_szac_concept.R` |
| 4 | SZAC coefficients of 2016–2020 | `fig04_szac_coefficients.R` |
| 5 | Emissivity, SZAC value, baseline and calibrated LST in four seasons of 2016 | `fig05_lst_examples.pptx` |
| 6 | Bias and ubRMSE against the best-quality MODIS LST | `fig06_modis_best_quality_metrics.pptx` |
| 7 | Bias and ubRMSE of four products against Terra MODIS | `fig07_terra_modis_metrics.pptx` |
| 8 | Bias and ubRMSE of four products against Aqua MODIS | `fig08_aqua_modis_metrics.pptx` |
| 9 | Seasonal bias of four products at the towers | `fig09_seasonal_bias.R` |
| 10 | Seasonal ubRMSE of four products at the towers | `fig10_seasonal_ubrmse.R` |
| 11 | Hourly bias of four products at the towers | `fig11_hourly_bias.R` |
| 12 | Daily courses of LST at four towers | `fig12_diurnal_examples.R` |
| 13 | Bias and ubRMSE of four products against VIIRS | `fig13_viirs_metrics.pptx` |
| 14 | Improvement against VIIRS by number of valid samples | `fig14_valid_pixel_numbers.pptx` |
| 15 | Four products and VIIRS on 20 June and 20 December 2019 | `fig15_viirs_examples.pptx` |
| 16 | Weights of the directionality kernels | `fig16_directionality.pptx` |
| 17 | SZAC coefficient with vegetation and albedo | `fig17_szac_patterns.pptx` |
| 18 | SZAC coefficient by class of vegetation and albedo | `fig18_szac_by_class.pptx` |
| 19 | The calibration applied to the Copernicus LST | `fig19_copernicus_szac.pptx` |
| | **Supplement** | |
| Tables S1–S3 | Baseline against MODIS LST in four time windows, and seasonal bias and ubRMSE of four products at each tower | `tabS01_S03_supplement_tables.R` |

## Workflow

<p align="center">
  <img src="docs/assets/figures/fig02_experimental_design.jpg" width="100%" alt="Experimental design (Fig. 2)">
  <br><em>Experimental design (Fig. 2).</em>
</p>

The analyses in `scripts/analysis/` compare four Himawari-8 products with towers and polar-orbiting sensors, and test the calibration. They cover the paper and the supplement:

| Stage | Scripts | What it does | Figures and tables |
|---|---|---|---|
| Towers | `step1.*` | Calculate the in-situ LST of the OzFlux towers and extract the satellite products there | 3, 7–16, 19; Tables 3, S1–S3 |
| Polar-orbiting sensors | `step2.*` | Calculate bias and ubRMSE of every pixel against MODIS and VIIRS | 6–8, 13, 14 |
| Directionality | `step3.*` | Fit the kernel model of Vinnikov et al. (2012), as Ermida et al. (2017) implemented it | 16, 19 |
| Uncertainty | `step4.*` | Estimate the uncertainty of the in-situ LST and test the time window of the matching | Tables 3, S1 |
| Interpretation and transfer | `step5.*` | Relate the coefficients to vegetation and albedo, and calibrate the Copernicus LST | 17–19 |
| Plots | `step6.*` | Plot the maps in the PowerPoint files | 4–8, 13–19 and the graphical abstract |
| Source data | `step7.*` | Extract the source data of the figure scripts from the processing archive (not public) and the data of the demo from the public collection | 1, 3, 9–12; Tables S2, S3 |

[`scripts/analysis/README.md`](scripts/analysis/README.md) describes every step.

## Data and archives

| Item | Where | Licence | Status |
|---|---|---|---|
| Himawari-ANU LST of Australia, 2 km, every 10 minutes since 7 July 2015 | TERN, [doi:10.25901/1hww-x877](https://doi.org/10.25901/1hww-x877) | CC BY 4.0 | Archive of record |
| Calibration coefficients, demo inputs and other shared files | [`ancillary/`](ancillary/) | See [`ancillary/README.md`](ancillary/README.md#licences) | In this repository |
| Source data of the figures and supplementary tables | [`scripts/figures/source_data/`](scripts/figures/source_data/) | MIT, with the code; extracts of third-party products keep their licences, see [the list](scripts/figures/source_data/README.md#licences) | In this repository |
| Code | Zenodo, [doi:10.5281/zenodo.10929485](https://doi.org/10.5281/zenodo.10929485) | MIT | All versions; the DOI resolves to the latest |

## Citation

### Journal article

Please cite the article when you use this repository or the collection:

> Yu, Y., Renzullo, L. J., McVicar, T. R., Van Niel, T. G., Cai, D., Tian, S. and Ma, Y., 2024. Solar zenith angle-based calibration of Himawari-8 land surface temperature for correcting diurnal retrieval error characteristics. *Remote Sensing of Environment*, *308*, 114176. https://doi.org/10.1016/j.rse.2024.114176

```bibtex
@article{Yu2024_HimawariANU,
  author  = {Yi Yu and Luigi J. Renzullo and Tim R. McVicar and Thomas G. {Van Niel} and Dejun Cai and Siyuan Tian and Yichuan Ma},
  title   = {Solar zenith angle-based calibration of {Himawari-8} land surface temperature for correcting diurnal retrieval error characteristics},
  journal = {Remote Sensing of Environment},
  volume  = {308},
  pages   = {114176},
  year    = {2024},
  doi     = {10.1016/j.rse.2024.114176}
}
```

When you use the LST, please also cite the collection with the DOI above.

### Conference paper

> Yu, Y., Renzullo, L. J., McVicar, T. R., Van Niel, T. G., Cai, D. and Tian, S., 2023. Himawari-ANU: A recalibrated geostationary land surface temperature dataset based on MODIS spatiotemporal characteristics. *AGU Fall Meeting*, San Francisco, 11–15 December 2023. https://doi.org/10.22541/essoar.171269611.14193436/v2

## References

- Beringer, J., Hutley, L. B., McHugh, I., Arndt, S. K., Campbell, D., Cleugh, H. A., et al., 2016. An introduction to the Australian and New Zealand flux tower network – OzFlux. *Biogeosciences*, *13*(21), 5895–5916. https://doi.org/10.5194/bg-13-5895-2016
- Bessho, K., Date, K., Hayashi, M., Ikeda, A., Imai, T., Inoue, H., et al., 2016. An introduction to Himawari-8/9 – Japan's new-generation geostationary meteorological satellites. *Journal of the Meteorological Society of Japan*, *94*(2), 151–183. https://doi.org/10.2151/jmsj.2016-009
- Bureau of Meteorology, 2021. Bureau of Meteorology Satellite Products. *NCI Australia*. https://doi.org/10.25914/61A609F9E7FFA
- Ermida, S. L., DaCamara, C. C., Trigo, I. F., Pires, A. C., Ghent, D. and Remedios, J., 2017. Modelling directional effects on remotely sensed land surface temperature. *Remote Sensing of Environment*, *190*, 56–69. https://doi.org/10.1016/j.rse.2016.12.008
- Seemann, S. W., Borbas, E. E., Knuteson, R. O., Stephenson, G. R. and Huang, H.-L., 2008. Development of a global infrared land surface emissivity database for application to clear sky sounding retrievals from multispectral satellite radiance measurements. *Journal of Applied Meteorology and Climatology*, *47*(1), 108–123. https://doi.org/10.1175/2007JAMC1590.1
- Vinnikov, K. Y., Yu, Y., Goldberg, M. D., Tarpley, D., Romanov, P., Laszlo, I. and Chen, M., 2012. Angular anisotropy of satellite observations of land surface temperature. *Geophysical Research Letters*, *39*(23). https://doi.org/10.1029/2012GL054059
- Wan, Z., 2014. New refinements and validation of the collection-6 MODIS land-surface temperature/emissivity product. *Remote Sensing of Environment*, *140*, 36–45. https://doi.org/10.1016/j.rse.2013.08.027
- Yu, Y., Tarpley, D., Privette, J. L., Goldberg, M. D., Rama Varma Raja, M. K., Vinnikov, K. Y. and Xu, H., 2009. Developing algorithm for operational GOES-R land surface temperature product. *IEEE Transactions on Geoscience and Remote Sensing*, *47*(3), 936–951. https://doi.org/10.1109/TGRS.2008.2006180
- Yu, Y., Tarpley, D., Privette, J. L., Flynn, L. E., Xu, H., Chen, M., Vinnikov, K. Y., Sun, D. and Tian, Y., 2012. Validation of GOES-R satellite land surface temperature algorithm using SURFRAD ground measurements and statistical estimates of error properties. *IEEE Transactions on Geoscience and Remote Sensing*, *50*(3), 704–713. https://doi.org/10.1109/TGRS.2011.2162338

## Licence

The code and the figure source data that were calculated for the paper are released under the [MIT licence](LICENSE). The article is published open access and the collection by TERN, both under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The bundled satellite files, emissivity maps and tower data and the extracts of third-party products keep the licences of their providers.
