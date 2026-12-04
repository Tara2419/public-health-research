# Online Health Information Seeking in the EU, 2025

An independent public health study by Tahereh Tatarijeh using 2025 Eurostat data for the 27 EU member states. The study examines differences in online searches for general, mental, and physical health information by sex, age, education, and employment status.

**Manuscript status:** In preparation.

![Online mental and physical health information seeking across the EU, 2025](Figure_4_EU_Health_Map.png)

*Source: Eurostat (2025). Geographic boundaries: GISCO (2024).*
## Data source

The study uses 2025 observations from the [Eurostat dataset `isoc_ci_ac_i`](https://ec.europa.eu/eurostat/databrowser/view/isoc_ci_ac_i/default/table?lang=en). The data were extracted on 27 November 2026.

The repository includes the [cleaned dataset](03_Data/eurostat_2025_clean.csv). The bootstrap and sensitivity analysis starts from this file. To rerun the data preparation script, use the original Eurostat CSV export.
## Methods

Countries are the units of comparison. The analysis uses paired Wilcoxon signed-rank tests for sex and employment comparisons and Friedman tests for age and education comparisons. P-values are adjusted using the Benjamini–Hochberg procedure within each scenario.

The primary analysis uses 5,000 country-level bootstrap replicates to estimate 95% confidence intervals. Sensitivity analyses assess how the results change when observations flagged by Eurostat with `b`, `u`, or both are excluded. The script compares the recalculated sensitivity results with the existing Table S1 and prints the comparison.

## Run the bootstrap and sensitivity analysis

Open `public-health-research.Rproj` in RStudio. Install the required packages once:

```r
install.packages(c("dplyr", "tidyr", "ggplot2"))
```

From the project root, run the bootstrap and sensitivity script:

```r
script <- list.files(
  "04_Scripts",
  pattern = "bootstrap_and_sensitivity\\.R$",
  full.names = TRUE
)
stopifnot(length(script) == 1L)
source(script)
```

| Role | Path |
|---|---|
| Cleaned 2025 Eurostat input data | [`03_Data/eurostat_2025_clean.csv`](03_Data/eurostat_2025_clean.csv) |
| Reference sensitivity table | [`09_Supplementary/Table_S1_Sensitivity_Analyses.csv`](09_Supplementary/Table_S1_Sensitivity_Analyses.csv) |
| Generated bootstrap results | `07_Tables/Bootstrap_Final_2025.csv` |
| Generated figures | Figures 5–7 in `06_Figures/` |
