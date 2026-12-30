# Using Carrier DNA in Ultra-Low Input Library Preparations for Next-Generation Sequencing

This repository contains the **R scripts and analysis-level input tables used to generate manuscript figure outputs** for:

> **"Using Carrier DNA in Ultra-Low Input Library Preparations for Next-Generation Sequencing"**

## Overview

This is a figure-reproducibility repository for the carrier-DNA ultra-low input sequencing manuscript. It contains the cleaned analysis scripts, helper functions, manuscript PDF, and analysis-level tables used to regenerate figure outputs.

The current workflow contains one shared data-wrangling step and three figure scripts:

| Script | Scope |
|--------|-------|
| `1_run_first_wrangle_data.R` | Builds the shared `df2` analysis object and writes it to `output_data/` as `.rds` and formatted `.xlsx` files |
| `2_ATCC_Figures.R` | Builds the composite Lambda + ATCC figure outputs |
| `2_Zymo_Figures.R` | Builds the Lambda + Zymo figure outputs and the consolidated Zymo summary figure |
| `2_Duplicate_Figure.R` | Builds the duplicate-rate figure used for the Zymo analysis |

## Data

The `data_tables/` directory contains analysis-level input spreadsheets, mapping tables, and reference-weight tables used by the plotting scripts. These are not raw sequencing files.

## Repository structure

```text
Carrier_DNA_in_ultra_low_NGS/
|-- README.md
|-- publication/Using_Carrier_DNA_published.pdf
|-- helperJ.R
|-- _globalStuff.R
|-- 1_run_first_wrangle_data.R
|-- 2_ATCC_Figures.R
|-- 2_Zymo_Figures.R
|-- 2_Duplicate_Figure.R
|-- .gitignore
|
|-- data_tables/
|   |-- GMCF-2799_20250721_working.xlsx
|   |-- GMCF-2799_part2+3 reanalysis-7-21-2025.xlsx
|   |-- Low input manuscript table of Duplicates.xlsx
|   |-- mapping_ATCC.csv
|   |-- mapping_Zymo.csv
|   \-- reference_weights_Zymo_ATCC.csv
|
|-- output_data/
|   \-- generated analysis outputs written during runtime
|
\-- output_plot/
    \-- generated figure outputs written during runtime
```

## File descriptions

| File | Description |
|------|-------------|
| `publication/Using_Carrier_DNA_published.pdf` | Repository copy of the manuscript PDF |
| `helperJ.R` | Shared helper functions used by the analysis scripts |
| `_globalStuff.R` | Shared setup file that loads helper functions, packages, palettes, and common plotting settings |
| `1_run_first_wrangle_data.R` | Builds the shared analysis object used by the figure scripts and writes `.rds` and formatted `.xlsx` outputs |
| `2_ATCC_Figures.R` | Writes the composite Lambda + ATCC manuscript figure as `.svg` and `.png` |
| `2_Zymo_Figures.R` | Writes the Lambda + Zymo manuscript figure panels and the consolidated Zymo summary PDF |
| `2_Duplicate_Figure.R` | Writes the duplicate-rate figure outputs used alongside the Zymo analysis |

## Required inputs

| File | Description |
|------|-------------|
| `data_tables/mapping_ATCC.csv` | ATCC mapping and sample metadata used by the ATCC analysis script |
| `data_tables/mapping_Zymo.csv` | Zymo mapping and sample metadata used by the Zymo analysis script |
| `data_tables/reference_weights_Zymo_ATCC.csv` | Reference weight table used for weighted abundance summaries |
| `data_tables/*.xlsx` | Analysis spreadsheets used during manuscript figure development |

## Running the analysis

Run the scripts in this order:

```r
source("1_run_first_wrangle_data.R")
source("2_ATCC_Figures.R")
source("2_Zymo_Figures.R")
source("2_Duplicate_Figure.R")
```

`1_run_first_wrangle_data.R` must be run first because it creates the shared data object loaded by the figure scripts.

Scripts write generated outputs into `output_data/` and `output_plot/` during runtime.

SVG files are the manuscript-ready figure outputs incorporated into the paper. PNG files are retained as convenient review copies. The Zymo workflow also retains a consolidated summary PDF.

## Contact

Jeremy Kahsen - [Jeremy_Kahsen@Rush.edu](mailto:Jeremy_Kahsen@Rush.edu)

## Publication audit and batch execution

Run `Rscript run_figures.R` to render all retained analysis figure scripts with progress and per-script logs. Uses the supplied processed tables; raw sequencing reconstruction is optional. See [PUBLICATION_VALIDATION.md](PUBLICATION_VALIDATION.md) for verified results and remaining gaps. Fresh figures and the formatted audit workbook are in `output_plot/`; reusable analysis objects are in `output_data/`.
