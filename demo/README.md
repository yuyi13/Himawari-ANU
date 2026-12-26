# Himawari-ANU demonstration

**Status: Runnable.** The demo has two steps. Step 1 retrieves the land surface temperature (LST) of Australia for one time step from the satellite files. Step 2 plots the LST of one day, which is saved in this repository. Both show 14 September 2019. It is one of the clearest days of the collection: each of the 12 images of step 2 has values for more than 90% of the land.

```bash
Rscript demo/demo.R
```

Run the command from any folder; the script finds the repository from its own path. It needs R with `terra` (tested with R 4.5) and no network, and it takes about five seconds and 1.3 GB of memory. When the package is missing, the script stops and prints the `install.packages()` call; it installs nothing by itself. `demo.R` holds the two steps, and `plot_utils.R` the functions that draw their figures. The functions of the retrieval belong to the [pipeline](../pipeline/), so the demo runs the same code as a retrieval of another period.

## Step 1: retrieve the LST of one time step

The time step is 14 September 2019, 04:00 UTC, which is 14:00 Australian Eastern Standard Time (AEST).

1. The script reads what stays the same for a month: the emissivity of September, the view angles and the calibration coefficients of the land pixels of Australia.
2. It reads the brightness temperatures of bands 14 and 15, the solar zenith angle and the cloud mask of the time step.
3. The split-window algorithm gives the baseline LST.
4. The Solar Zenith Angle-based Calibration (SZAC) subtracts the SZAC value from the daytime LST, and the pixels under clouds lose their value.
5. The result is compared with the same image of the public collection, which stores hundredths of a kelvin. The script stops with an error when the gaps differ or a value differs by more than this rounding allows. In December 2026 the largest difference was 0.005 K, for 1,642,184 clear pixels with a median of 321.6 K.
6. Emissivity, SZAC value, baseline LST and calibrated LST are plotted as maps.

The equations are in [`pipeline/README.md`](../pipeline/README.md#method).

## Step 2: plot the LST time series

The script reads 12 images from 00:00 to 22:00 AEST, prints the median of each one and plots the maps side by side. The images are an extract of the public collection, averaged from 2 km to 10 km. This step retrieves no LST.

The median over the clear land rises from 285.2 K at 06:00 to 321.4 K at 14:00 and falls to 292.8 K at 22:00. The clear area differs a little between the images.

## Inputs

| Step | File | Content |
|---|---|---|
| 1 | [`ancillary/demo_himawari8/`](../ancillary/README.md#inputs-of-the-demo) | Satellite files of the time step |
| 1 | Emissivity maps, view angles and calibration coefficients in [`ancillary/`](../ancillary/) | The fixed inputs of the retrieval |
| 1 | `demo/reference/20190914040000_AHI_ANU_LSTv1.4.1_AusSubset.tif` | The same time step in the public collection ([doi:10.25901/1hww-x877](https://doi.org/10.25901/1hww-x877)) |
| 2 | [`ancillary/demo_lst_series_20190914.tif`](../ancillary/README.md#inputs-of-the-demo) | The 12 images, from the public collection |

[Step 7.2 of the analysis](../scripts/analysis/) extracted the two files of the public collection.

## Outputs (`demo/outputs/`, ignored by Git)

| Step | File | Content |
|---|---|---|
| 1 | `20190914040000_AHI_ANU_LSTv1.4.1_AusSubset.tif` | Calibrated LST in K, 1750 × 2100 values on a grid of 0.02° |
| 1 | `fig_demo_step1_retrieval.png` | Maps of emissivity, SZAC value, baseline LST and calibrated LST |
| 2 | `fig_demo_step2_lst_series.png` | Time series of the 12 maps |
