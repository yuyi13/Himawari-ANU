# Figure and table scripts

**Status: Runnable.** One file per figure of the paper, and one script for the three tables of the supplement. Each R script reads only [`source_data/`](source_data/) and [`ancillary/`](../../ancillary/), and writes `outputs/fig<number>_<name>.png` or `outputs/tabS<number>_<name>.csv`, which Git ignores. No script needs the processing store or a network connection.

```bash
Rscript scripts/figures/fig09_seasonal_bias.R                  # one figure
for f in scripts/figures/fig[0-9]*.R; do Rscript "$f"; done    # every scripted figure
Rscript scripts/figures/tabS01_S03_supplement_tables.R         # Tables S1 to S3
```

The scripts need R (tested with 4.5) and the packages listed below. Each finishes within a few seconds. Text is set in Arial, or in the font that the system puts in its place.

| Fig. | File | Packages | Note |
|---|---|---|---|
| – | `fig00_graphical_abstract.pptx` | – | Editable PowerPoint source of the graphical abstract |
| 1 | `fig01_study_area.R` | `terra` | Draws the three parts of the figure |
| 2 | `fig02_experimental_design.pptx` | – | Editable PowerPoint source |
| 3 | `fig03_szac_concept.R` | base R | Fits the SZAC coefficient of the site and prints it |
| 4 | `fig04_szac_coefficients.R` | `terra` | Reads the coefficients in `ancillary/` |
| 5 | `fig05_lst_examples.pptx` | – | PowerPoint source with the maps as pictures |
| 6 | `fig06_modis_best_quality_metrics.pptx` | – | PowerPoint source with the maps as pictures |
| 7 | `fig07_terra_modis_metrics.pptx` | – | PowerPoint source with the maps as pictures |
| 8 | `fig08_aqua_modis_metrics.pptx` | – | PowerPoint source with the maps as pictures |
| 9 | `fig09_seasonal_bias.R` | base R | Draws the box plots and the sample sizes |
| 10 | `fig10_seasonal_ubrmse.R` | base R | The same for the ubRMSE |
| 11 | `fig11_hourly_bias.R` | base R | |
| 12 | `fig12_diurnal_examples.R` | base R | |
| 13 | `fig13_viirs_metrics.pptx` | – | PowerPoint source with the maps as pictures |
| 14 | `fig14_valid_pixel_numbers.pptx` | – | PowerPoint source with the plots as pictures |
| 15 | `fig15_viirs_examples.pptx` | – | PowerPoint source with the maps as pictures |
| 16 | `fig16_directionality.pptx` | – | PowerPoint source with the maps as pictures |
| 17 | `fig17_szac_patterns.pptx` | – | PowerPoint source with the maps as pictures |
| 18 | `fig18_szac_by_class.pptx` | – | PowerPoint source with the plots as pictures |
| 19 | `fig19_copernicus_szac.pptx` | – | PowerPoint source with the maps as pictures |
| Tables S1–S3 | `tabS01_S03_supplement_tables.R` | base R | Writes one CSV per table, with the rounding of the supplement; draws no figure |

The PowerPoint files are the sources of the published figures. Apart from Fig. 2, they show maps of the full study period or plots of these maps, which were made by [step 6 of the analysis](../analysis/) and are pictures in the files. The gridded data behind them are not archived, so no script redraws these figures.

| Helper | Content |
|---|---|
| `figure_utils.R` | Paths, colours, placement, and map functions of all figure scripts |
| `tower_metric_utils.R` | The common layout of Figs. 9 and 10 |

## How the figures compare with the paper

The scripts were rebuilt in December 2026 from the original plotting code and compared side by side with the figures of the paper. All 736 numbers of Tables S1 to S3 equal the printed ones.

- Every number printed in the figures equals the value in the paper.
- Labels, keys and scale bars that had been added in PowerPoint are drawn in R, close to their places in the paper.
- The coastlines are the public-domain outlines in this repository. They are smoother than the outlines in the paper.
- **Fig. 1:** the key shows the land cover classes in the colours of the map.
- **Fig. 9:** every panel carries its tick labels.
- **Fig. 11:** the hours are local standard time, which is the time of the tower records, and the axis title says so. The paper calls them local solar hours.
- **Fig. 12:** the periods printed in panels (a) and (d) are Australian Eastern Standard Time, as on the axis. The paper prints them in daylight saving time under the label AEST, one hour later.
- **Fig. 12:** the baseline, Chiba and ANU_SZAC have no value in panel (a) at 02:00 on 30 December 2018. The original script leaves this hour out, and the figure keeps it so.

## Source data

[`source_data/`](source_data/) holds the nine files that the scripts read (1.7 MB). Eight were extracted from the processing store by [`scripts/analysis/step7.1_extract_figure_source_data.R`](../analysis/step7.1_extract_figure_source_data.R), and the data of Table S1 are results of step 4.4. [`source_data/README.md`](source_data/README.md) describes each file, its units and any rounding.
