# Environmental suitability of *Aedes japonicus* and *Aedes koreicus* in Europe

Code accompanying the manuscript **“Environmental Suitability of Aedes japonicus and Aedes koreicus in Europe: A Hybrid Modeling Approach Using Multi-Source Data.”**

## Overview


This repository implements a hybrid modelling framework for estimating the environmental suitability of two invasive mosquito species, *Aedes japonicus* and *Aedes koreicus*, across Europe. It combines literature-derived thermal responses, rainfall-dependent hatching functions and land-cover suitability estimated using random forests. These components are integrated into the mosquito reproduction number ($R_M$), which is used to characterise seasonal and spatial suitability. The analysis includes monthly maps for 2024, the number of suitable months per grid cell, and comparisons with surveillance observations and ECDC distribution status.

$R_M$ describes mosquito population reproduction rather than pathogen transmission. In the unnormalised model, a month is classified as suitable when $R_M > 1$.

## Software requirements

The analysis is primarily written in R; Python is used to retrieve climate data from the Copernicus Climate Data Store (CDS). Run scripts from the repository root after configuring the paths described below.

Install the R dependencies:

```r
install.packages(c(
  "tidyverse", "data.table", "readxl", "janitor", "jsonlite",
  "sf", "terra", "raster", "eurostat", "giscoR", "rnaturalearth",
  "mapSpain", "randomForestSRC", "caret", "pROC", "caTools",
  "nls2", "minpack.lm", "ggpubr", "ggsci", "ggthemes",
  "latex2exp", "paletteer", "RColorBrewer", "reshape2", "reshape"
))
```

`parallel` is included with R. Spatial packages may require GDAL, GEOS and PROJ system libraries. The random-forest script uses `sample.split()`; load `caTools` explicitly if it is not already available.

For climate downloads:

```bash
python -m pip install cdsapi
```

Create a CDS account, configure API credentials and accept the relevant dataset licences following the [CDS API instructions](https://cds.climate.copernicus.eu/how-to-api). 

## Data sources

| Source | Role in the analysis |
| --- | --- |
| National mosquito surveillance and trapping datasets | Species presence/absence and trapping effort; inputs include Hungary, Austria, Italy, Spain and Germany. Published as dataset_Pardo-Araujo_et_al_2025_vf.csv with the paper.|
| [Mosquito Alert reports](https://labs.mosquitoalert.com/metadata_public_portal/README.html) | Citizen-science adult mosquito presence records. |
| [Mosquito Alert sampling effort](https://github.com/Mosquito-Alert/sampling_effort_data) | Effort-based pseudo-absence generation; the preparation script applies a third-quartile effort threshold. |
| [CORINE Land Cover 2018](https://land.copernicus.eu/en/products/corine-land-cover/clc2018/download-by-area) | Land-cover proportions aggregated to the ERA5-Land grid. |
| [ERA5-Land](https://cds.climate.copernicus.eu/datasets/reanalysis-era5-land) | Temperature and precipitation; May–September rainfall for 2012–2023 and monthly climate for 2024. |
| Laboratory literature | Thermal traits from Marini et al., Reuss et al. and Jamesina Scott (2003); see the source links in the thermal scripts. |
| ECDC distribution status | Regional comparison of model suitability with recorded species status. |
| Eurostat / GISCO and Natural Earth | Geographic boundaries and spatial masking. |

The principal prepared observation input is `dataset_Pardo-Araujo_et_al_2025_vf.csv`, used by both the random-forest and rainfall scripts which is publicly available as supplementary material accompanying the published article. It includes coordinates, species indicators (`ae_jap`, `ae_kor`) and sampling-effort information (`SE_mean`). Missing species indicators must not automatically be interpreted as absences. 

## Script reference

| Script | Purpose and principal outputs |
| --- | --- |
| `00_dowload_process_MA_reports.R` | Reads previously downloaded JSON reports, filters adult records by species and saves `japonicus_reports_MA.Rds` and `koreicus_reports_MA.Rds`. A later section combines trap presences and existing suitability maps. |
| `00_Preparing_MA_data.R` | Assigns reports to grid cells and generates effort-based pseudo-absences; saves `aedes_ma_with_pseudo_Q3.rds`. |
| `00_Preparing_PA_data.R` | Harmonises surveillance records, removes duplicates, handles trapping effort and aggregates observations to grid cells; saves `ae_jap_kor_cleaned.rds` and `ae_jap_kor_traps_reduced.rds`. |
| `01_Preparing_land_cover.R` | Resamples CORINE categories to the ERA5-Land template, computes land-cover proportions and saves category rasters and `df_perc_landcover_EU.Rds`. |
| `02_download_ERA5LAnd.py` | Downloads ERA5-Land GRIB files. |
| `030_thermal_responses_japonicus.R` | Fits thermal traits for *Ae. japonicus*, compares candidate functions using AIC and saves `thermal_japonicus.rds` and figures. |
| `030_thermal_reponses_koreicus.R` | Fits thermal traits for *Ae. koreicus*, compares candidate functions using AIC and saves `thermal_koreicus.rds` and figures. |
| `031_panel_thermal_responses.R` | Combines both species' thermal curves, points and ribbons into a six-panel figure (`thermal_responses_combined.pdf` and `.png`). |
| `04_Random_Forest_landcover.R` | Fits species-specific random forests, tunes models, evaluates predictions on a held-out split and generates European land-cover suitability predictions, ROC plots and variable-importance summaries. Saves `test.rds`, model objects and `*_predictedprob_train.rds`. |
| `05_rain_dependence.R` | Extracts rainfall at observation locations, balances observations for fitting, compares unimodal and sigmoidal rainfall responses using nonlinear least squares and AIC. |
| `funcR0.R` | Shared thermal, rainfall and reproduction-number functions. |
| `07_Plot_RM.R` | Plots temperature-dependent reproduction numbers and temperature–rainfall response surfaces; reports thermal ranges and optima. |
| `08_Process_ERA5_2023.R` | Processes historical May–September rainfall (2012–2023) and 2024 climate, saves `clim_2024_EU.Rds`. |
| `09_Maps_RM_EU.R` | Combines monthly climate and land-cover predictions, computes alternative $R_M$ formulations and produces monthly and annual suitability maps. |
| `10_validation_ECDC.R` | Joins annual suitability with regional ECDC status and generates comparisons and maps. |
| `11_validation_density.R` | Extracts suitable-month counts at held-out presence/absence locations and compares their distributions using balanced samples. |

## Reproducing the analysis

Run the following stages in dependency order rather than simply sorting the filenames. .

### 1. Prepare environmental and surveillance inputs

Download the necessary ERA5-Land temperature and rainfall files. Edit the year, variable, time and target filename in `02_download_ERA5LAnd.py` for each required dataset. The land-cover script also expects a ERA5Land template grid (could be any raster download from the code 02_download_ERA5LAnd.py) and the CORINE raster `U2018_CLC2018_V2020_20u1.tif`.

```bash
python 02_download_ERA5LAnd.py
Rscript 01_Preparing_land_cover.R
Rscript 08_Process_ERA5_2023.R
```

The land-cover script expects category rasters in `OUTPUT/land_cover_raster/` during its percentage calculation. Check the output path of the first processing block before continuing.

To rebuild surveillance intermediates, obtain the national datasets (the pdf dataset_Pardo-Araujo_et_al_2025_vf.csv published with the paper) and Mosquito Alert JSON files, then run:

```bash
Rscript 00_Preparing_PA_data.R
# Run the report extraction section of 00_dowload_process_MA_reports.R first.
Rscript 00_Preparing_MA_data.R
```

### 2. Fit thermal responses

```bash
Rscript 030_thermal_responses_japonicus.R
Rscript 030_thermal_reponses_koreicus.R
Rscript 031_panel_thermal_responses.R
```

Traits include adult lifespan, egg and larval development and mortality, and biting rate for *Ae. koreicus*. The scripts use literature tables. The combined figure uses circles and asterisks to distinguish literature sources. 

### 3. Estimate land-cover and rainfall responses

```bash
Rscript 04_Random_Forest_landcover.R
Rscript 05_rain_dependence.R
```

The random-forest script uses an 80/20 split and saves the held-out observations. The rainfall script uses the historical rainfall summary from stage 1. `funcR0.R` contains parameter values from `05_rain_dependence.R`.

### 4. Compute and map the mosquito reproduction number

```bash
Rscript 07_Plot_RM.R
Rscript 09_Maps_RM_EU.R
```

The annual aggregation and save block in script 09 is commented out. To regenerate annual results, review and enable that block, including its output path, or provide the archived `whole_year_RM_monthly_mean_2024_kor_jap.Rds` file. The annual table includes `sum_jap_all` and `sum_kor_all`, the counts of suitable months under the full unnormalised model.

### 5. Compare model predictions with observations

```bash
Rscript 10_validation_ECDC.R
Rscript 11_validation_density.R
```

Provide the ECDC `status.shp` and associated shapefile components, the annual suitability table and the held-out `test.rds` from stage 3. The validation script expects the latter in `data/Heavy_files/observations/`.

## Main outputs

- Species-specific thermal response plots and the combined six-panel figure.
- Rainfall-response fits and candidate-model AIC comparisons.
- Random-forest models, ROC curves, variable importance and land-cover suitability maps.
- Temperature-only $R_M$ curves and temperature–rainfall response surfaces.
- Monthly 2024 suitability maps and annual suitable-month counts.
- ECDC status comparisons and held-out observation density plots.


## Citation and data availability

If using this code, please cite the accompanying manuscript, **“Environmental Suitability of Aedes japonicus and Aedes koreicus in Europe: A Hybrid Modeling Approach Using Multi-Source Data.”** Cite the original data providers and laboratory studies as appropriate.


