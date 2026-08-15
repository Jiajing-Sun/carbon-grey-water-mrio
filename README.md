# Carbon and grey-water footprints in global supply chains

This repository contains the R code used to construct the country-industry panel and reproduce the empirical results and figures for *Environmental Policy Stringency and the Composition of Carbon and Grey-Water Footprints in Global Supply Chains: Country-Industry Evidence from an MRIO Framework*.

## Contents

- `00_config.R` defines paths, packages, sample years and industry labels.
- `01_prepare_covariates.R` downloads the OECD Environmental Policy Stringency index and World Development Indicators, then constructs contemporaneous and lagged covariates.
- `02_build_mrio_panels.R` reads annual Eora26 archives, locates environmental satellite accounts from their labels, and constructs the direct, Leontief final-product, Leontief source and legacy source allocations.
- `03_estimate_models.R` estimates the pooled benchmark, complete industry comparison, mining specification, component regressions, industry groups and income-cohort specifications.
- `04_robustness_checks.R` implements account-vintage, account-era, timing, first-difference, trend, weighting, trimming and leave-one-country-out checks.
- `05_bootstrap_inference.R` produces country-cluster wild-bootstrap p-values and Romano-Wolf step-down adjusted p-values for the fourteen-industry family.
- `06_make_figures.R` creates the figures in PDF, SVG and PNG formats.
- `07_measurement_checks.R` reports satellite-row selection, flow non-negativity and the source-by-final-product decomposition of the mining observation.

## Requirements

The code was prepared for R 4.5. It uses `data.table`, `fixest`, `jsonlite`, `ggplot2`, `ggrepel`, `patchwork`, `scales`, `ragg` and `svglite`. Install any missing packages before running the scripts.

The Eora26 MRIO tables are subject to the database provider's terms and are not redistributed here. Place the licensed annual zip archives in a local directory. The scripts accept either `EoraYYYY.zip` or `Eora26_YYYY_bp.zip` for each year. OECD EPS and World Development Indicators are downloaded from their public APIs by `01_prepare_covariates.R`.

## Configuration

Run the scripts from the repository root. Paths can be set with environment variables:

```bash
export EORA_DIR="/path/to/Eora"
export DATA_DIR="/path/to/derived_data"
export RESULTS_DIR="/path/to/results"
export FIGURES_DIR="/path/to/figures"
```

If these variables are omitted, the scripts use `Eora`, `data`, `results` and `figures` under the repository root. The empirical sample covers 2010-2018. A different set of Eora flow years can be supplied as a comma-separated list, for example `YEARS=2010,2011,2012`.

## Reproduction order

Run:

```bash
Rscript 01_prepare_covariates.R
Rscript 02_build_mrio_panels.R
Rscript 03_estimate_models.R
Rscript 04_robustness_checks.R
Rscript 05_bootstrap_inference.R
Rscript 07_measurement_checks.R
Rscript 06_make_figures.R
```

The MRIO construction is the computationally intensive step. It solves the 4,914-sector Leontief system separately for each year. `BOOTSTRAP_REPS` controls the number of bootstrap replications and defaults to 999.

The scripts locate the carbon and water accounts by label in every annual archive. This is necessary because the 2014-2015 Q accounts use a different satellite-account vintage. Sector 26, Re-export and Re-import, is retained during matrix construction and excluded from the regression sample.
