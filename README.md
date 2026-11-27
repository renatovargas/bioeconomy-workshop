# Bioeconomy Workshop

English-language Quarto workshop on thematic bioeconomy accounts, with a worked example using Argentina’s 2018–2023 supply and use tables. It includes three presentations, a policy brief, classification tables, spreadsheets, and an interactive Shiny companion in the [tool repository](https://github.com/renatovargas/bioeconomy-workshop-tool).

## Build

Install Quarto and the R packages, then run the two data scripts and render the site from the repository root.

```sh
Rscript -e 'install.packages(c("dplyr", "tidyr", "stringr", "purrr", "readxl", "openxlsx2", "ggplot2", "ggrepel", "ragg", "knitr", "rmarkdown"))'
Rscript scripts/01-procesar-cou-argentina.R
Rscript scripts/02-cuadros-y-resultados.R
quarto render
```

The site is rendered to `docs/` for GitHub Pages. The committed RDS files are sufficient to render the workshop and run the exercises. The two R scripts regenerate the data and the downloadable workbooks.

## Data and localization

- `data/indec-cou/` contains the official INDEC files as published.
- `data/config/arg_lookups.xlsx` supplies the local classifications and their English labels. The original codes, category assignments, labels, and validity periods are stored alongside the English labels.
- `data/config/arg_config.xlsx` records the input workbook and unit for each year. To add a year, copy the official workbook into `data/indec-cou/`, add its configuration row, and update the lookup validity periods and English labels if codes change.
- `data/reference/` contains the [official UN classification CSVs and labeling notes](data/reference/README.md).

## Shiny tool link

The Tool tab, launch page, and exercises use the Posit Connect Cloud URL in `_quarto.yml`. Links from the exercises retain the selected year and reclassification scenario. When previewing another app instance, set `WORKSHOP_TOOL_URL` before rendering to override the launch page and exercise links.
