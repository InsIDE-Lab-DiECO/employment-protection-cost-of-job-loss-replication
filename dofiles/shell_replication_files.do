***********************************************************************************************************************
*                                                Shell file to replicate results in:                                  *
*                                    Does Weaker Employment Protection Lower the Cost of Job Loss?                    *
*                                             by Marco Francesconi and Daniela Sonedda                                *
***********************************************************************************************************************

* NOTES:
* (1) The raw data are confidential and cannot be shared. The dataset construction
*     section documents the steps taken to produce the working sample.
* (2) All estimates are produced in Stata, with the exception of the Synthetic
*     Difference-in-Differences (SDiD) estimates, which are produced in R.
* (3) All figures are produced in R. The estimated coefficients and bootstrapped
*     standard errors, so figures can be replicated
*     without access to the confidential data.

*********************************************************************************
* PRELIMINARIES
*********************************************************************************
clear all
macro drop _all
set more off

* Define reference folders
global data    "../data"
global do      "../dofiles"
global log     "../logfiles"
global tables  "../tables"
global graphs  "../figures"
global csv     "../csv"

cd "$do"

*********************************************************************************
*                              DATASET CONSTRUCTION                             *
* NOTE: Requires access to CICO data.                                           *
*********************************************************************************

* Use the same code used to build the monthly dataset in:
* Maida and Sonedda (2024), "Starting Out on the Right Foot",
* Journal of Human Resources, 59, pp. 905-928.
* https://jhr.uwpress.org/content/59/3/905
do "monthly_dataset_foreachyear.do"

* Append monthly datasets.
* Due to the size of the dataset, separate subgroups are used:
* workers aged 40 and below, and workers aged 41 and above.
do "append_monthly_datasets.do"

* Create the panel, apply age selection, and perform further cleaning,
* separately for workers aged 40 and below and workers aged 41 and above.
do "panel_dataset_o40.do"
do "panel_dataset_y41.do"

* Append the two age-group datasets and assign treatment status
* based on the Fornero Reform.
do "panel_dataset.do"

* Identify job termination episodes, apply further cleaning,
* and construct analysis variables.
do "job_termination_episodes.do"

* Build the final working sample.
do "final_workingsample.do"

* Add information on collective agreements (CCNL) and occupations
* (used in parts of the analysis).
do "final_wsample_withccnl_occup.do"

*********************************************************************************
*                         TABLES AND FIGURES                                    *
* Estimation is done in Stata (except SDiD, which is done in R).               *
* All figures are produced in R.                                                *
* Figures can be replicated without the confidential data, using the provided   *
* estimated coefficients, bootstrapped standard errors and .rds files.         *
*********************************************************************************

* TABLE 1
do "Table1.do"

*********************************************************************************
* FIGURES 2, 3, 4, 5, 6, 7, AND 8 — ESTIMATES (Stata)                         *
*********************************************************************************

* IW estimator — untreated cohorts
do "IW_untreated_cohorts.do"

* IW estimator — treated cohorts
do "IW_treated_cohorts.do"

* DiW estimates (bootstrapped standard errors)
do "bootstrap_DIW.do"

*********************************************************************************
* FIGURE 5 — ESTIMATES (R): Synthetic Difference-in-Differences               *
* These scripts produce yd and dif.sd and save them as .rds files              *
* in the Arthur_Output/ folder. The Figures_2_3_4_5.R script reads             *
* those .rds files to produce the SDiD estimates and confidence bands           *
* in Figure 5.                                                                  *
*********************************************************************************

* SDiD estimates — employment
* source("sdid_se_bootstrap.R")

* SDiD estimates — earnings
* source("sdid_se_bootstrap_w.R")

*********************************************************************************
* FIGURE 1 AND FIGURES 2–8 — GRAPHS (R)                                         *
*                                                                               *
*********************************************************************************

* Figure 1
* source("Figure_1.R")

* Figures 2, 3, 4, and 5
* source("Figures_2_3_4_5.R")

* Figures 6, 7, and 8
* source("Figures_6_7_8.R")





