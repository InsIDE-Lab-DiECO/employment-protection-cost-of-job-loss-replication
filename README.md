# employment-protection-cost-of-job-loss-replication
## Replication package for "Does Weaker Employment Protection Lower the Cost of Job Loss?" by Marco Francesconi and Daniela Sonedda (Journal of Human Resources, 2026).

## Reference

Francesconi, M. and Sonedda, D. (2026). "Does Weaker Employment Protection Lower the Cost of Job Loss?" *Journal of Human Resources*, published online ahead of print, July 13, 2026.

- Article: [https://jhr.uwpress.org/content/early/2026/07/02/jhr.0725-14408R2](https://jhr.uwpress.org/content/early/2026/07/02/jhr.0725-14408R2)
- DOI: [10.3368/jhr.0725-14408R2](https://doi.org/10.3368/jhr.0725-14408R2)

Related article (the dataset construction follows the same procedure):

Maida, A. and Sonedda, D. (2024). "Starting Out on the Right Foot: Employment Effects of an On-the-Job Training Program." *Journal of Human Resources*, 59(3), 905–928. [https://jhr.uwpress.org/content/59/3/905](https://jhr.uwpress.org/content/59/3/905), DOI: [10.3368/jhr.1119-10578R2](https://doi.org/10.3368/jhr.1119-10578R2). Replication package: [InsIDE-Lab-DiECO/starting-out-on-the-right-foot-replication](https://github.com/InsIDE-Lab-DiECO/starting-out-on-the-right-foot-replication).

## Overview

This repository contains the Stata do-files and R scripts needed to replicate all tables and figures in the article. The underlying microdata are confidential and cannot be shared; however, all estimated coefficients and bootstrapped standard errors are provided, so that **all figures can be replicated without access to the original data**.

The authors' full instructions are in `Readme.pdf`.

## Data Availability and Provenance

- **CICO microdata (not included).** The analysis uses the Campione Integrato delle Comunicazioni Obbligatorie (CICO), second-quarter 2017 version, owned by Italy's Ministry of Labour and Social Policies. The raw data are confidential and are not included in this repository. Researchers interested in accessing the data should refer to [https://dati.lavoro.gov.it/microdati-la-ricerca](https://dati.lavoro.gov.it/microdati-la-ricerca). The dataset construction follows the procedure used in Maida and Sonedda (2024) (see the related article above).
- **OECD data (included, `data/`).** Country-level OECD indicators of employment protection legislation (`OECD_EPL_index.dta`, `EPL_tempjobs.dta`) and labour-market indicators (`OECD_wellmatched.dta`), used exclusively for Figure 1.
- **Estimates (included).** Estimated coefficients and bootstrapped standard errors produced by the Stata and R estimation steps (`csv/`, `intermediate_data/`, `Arthur_Output/`).

## Repository Structure

```
├── dofiles/              Stata do-files and R scripts
│   ├── shell_replication_files.do    Master file: calls all do-files and R scripts in order
│   ├── *.do              Dataset construction, cleaning, estimation and tables (Stata)
│   └── *.R               SDiD estimation and all figures (R)
├── Arthur_Output/        Pre-computed .RDS files with SDiD estimates and bootstrapped SEs (Figure 5)
├── csv/                  IW estimates and DiW bootstrapped standard errors (Figures 2–8)
├── intermediate_data/    Additional IW estimates and DiW bootstrapped standard errors (.dta)
├── data/                 OECD data used for Figure 1
├── figures/              Figures 1–8 as reported in the article (PDF)
└── Readme.pdf            Authors' detailed replication instructions
```

## Computational Requirements

- **Stata** (version 16 or higher recommended): dataset construction, cleaning and all estimation except the Synthetic Difference-in-Differences (SDiD). User-written packages: `reghdfe`, `estout`, `distinct` (all available from SSC).
- **R** (version 4.0 or higher recommended): SDiD estimation and all figures. Packages: `data.table`, `dplyr`, `ggplot2`, `ggrepel`, `ggthemes`, `gridExtra`, `haven`, `here`, `mvtnorm`, `paletteer`, `readr`, `scales`.
- **Hardware:** a server or high-performance computing environment is required to construct the dataset and to run the bootstrap. The DiW bootstrap (`bootstrap_DIW.do`) takes **at least 6 days, and potentially more than 8 days, of continuous computation for each sample** (overall sample and each subsample).

## Instructions to Replicators

### Full replication (requires the confidential CICO data)

Run `dofiles/shell_replication_files.do`, which is divided into three parts:

1. **Dataset construction:** `monthly_dataset_foreachyear.do` → `append_monthly_datasets.do` → `panel_dataset_o40.do`, `panel_dataset_y41.do` → `panel_dataset.do` → `job_termination_episodes.do` → `final_workingsample.do` → `final_wsample_withccnl_occup.do`.
2. **Estimation:** `Table1.do` (Table 1); `IW_untreated_cohorts.do` and `IW_treated_cohorts.do` (IW estimator); `bootstrap_DIW.do` (DiW with bootstrapped SEs); `sdid_se_bootstrap.R` and `sdid_se_bootstrap_w.R` (SDiD, Figure 5).
3. **Figures:** the R scripts listed below.

### Figures only (no confidential data needed)

The files in `Arthur_Output/`, `csv/`, `intermediate_data/` and `data/` are sufficient to reproduce all figures. Open R, set the working directory to `dofiles/`, and run:

```r
source("Figure_1.R")          # Figure 1
source("Figures_2_3_4_5.R")   # Figures 2, 3, 4 and 5
source("figure_6_7_8.R")      # Figures 6, 7 and 8
```

**Note:** the three figure scripts point to a local folder of the authors. Before running them, replace that path with the path of the root folder of this repository on your machine: `setwd(...)` at line 13 of `Figure_1.R`, and `Root <- ...` at line 17 of `Figures_2_3_4_5.R` and line 14 of `figure_6_7_8.R`.

## Correspondence

Questions regarding the replication package may be directed to Daniela Sonedda (daniela.sonedda@uninsubria.it).

## License

This replication package is released under the Creative Commons Attribution 4.0 International License (CC BY 4.0). See `LICENSE`. The OECD data in `data/` remain subject to the OECD terms and conditions.

## Citation

If you use this replication package, please cite the article above. Citation metadata are provided in `CITATION.cff`.

## DOI

This replication package is archived at Zenodo:

[10.5281/zenodo.24713751](https://doi.org/10.5281/zenodo.24713751)
