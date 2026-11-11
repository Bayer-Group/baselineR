
# baselineR

<!-- badges: start -->

[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/bayer-int/BIC-baselineR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/bayer-int/BIC-baselineR/actions/workflows/R-CMD-check.yaml)

<!-- badges: end -->

<p align="center">
  <img src="inst/app/www/baseliner_darkmode_col_001.svg" alt="baselineR logo" width="220"/>
</p>

**baselineR** is an R Shiny application for exploring baseline characteristics in
clinical trial analysis datasets. Upload a table (or try the bundled CDISC pilot
ADSL demo), apply global filters, then either generate a variable-driven
**Overview** dashboard or assemble individual views in **Plot Builder**.

The app is built with [golem](https://golemverse.org/) and [bslib](https://rstudio.github.io/bslib/).
Plot types are registered in one place and rendered as reusable module instances, so
you can open several plots of the same kind without restarting the app.

## Features

- **Interactive exploration** — distributions, missingness, associations, and Table 1–style summaries on filtered data
- **Overview** — auto-builds a dashboard from your dataset’s variables (lazy-loaded sections)
- **Plot Builder** — add, configure, and remove plots in a sidebar + card layout
- **Global data filter** — IDEAFilter-based subsetting and a shared color palette (navbar settings)
- **Multiple file formats** — CSV, Excel, SAS, Stata, Parquet, Feather, RDS, and more (via [rio](https://github.com/gesistsa/rio))
- **Plotly output** — interactive charts with card fullscreen and responsive sizing

## Installation

Requires **R (≥ 4.1)**.

Install the development version from GitHub:

```r
pak::pak("Bayer-Group/BIC-baselineR")
```

## Quick start

```r
library(baselineR)
run_app()
```

On **Home**, upload a file or load **Demo data** (CDISC pilot ADSL). After the first
successful load, **Data preview**, **Overview**, and **Plot Builder** unlock in the
navbar. Use the gear icon to set filters and color palette before exploring plots.

## App structure

| Tab | Purpose |
| --- | --- |
| **Home** | Landing page, file upload, demo dataset |
| **Data preview** | Summary of the active (filtered) data and an interactive table view |
| **Overview** | Generated dashboard: distributions, associations, missingness, and related views driven by variable types |
| **Plot Builder** | Pick a plot type, set options in the sidebar, click **Update**, and manage multiple plot cards |

Until a dataset is loaded, only **Home** is fully available; other tabs appear after data is applied.

## Plot types

Plot Builder and Overview draw from the same registry. Supported types:

| Plot | Description |
| --- | --- |
| Scatterplot | X/Y scatter with optional colour and size |
| Bar chart | Counts or proportions for a categorical variable |
| Histogram | Numeric or date distributions with optional grouping |
| Correlation matrix | Pearson / Spearman / Kendall between numeric variables |
| Categorical association | Pairwise Cramér’s V |
| Mixed association | Eta / η² between numeric and categorical variables |
| Missing data | Missingness patterns across variables |
| Scatterplot matrix (SPLOM) | Pairwise scatterplots for selected numerics |
| Scatterplot matrix (trends) | SPLOM with optional smooths; blank diagonals |
| Distribution profile | Density, boxplot, and points for one numeric variable |
| Table 1 | gtsummary-style means, medians, and n (%) with optional strata |

Association heatmaps include hover details such as sample size, p-values, and confidence intervals where supported.

## Supported file formats

Import supports common extensions, including:

`csv`, `tsv`, `txt`, `xlsx`, `xls`, `sas7bdat`, `dta`, `parquet`, `feather`, `rds`, and `rda`.

Character ID-like columns are coerced to character; blank strings in character columns are normalized to missing values.
