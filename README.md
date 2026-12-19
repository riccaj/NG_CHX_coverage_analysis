# README for Article on chlorhexidine coverage in Nigeria

## Overview

These four R scripts estimate the percentage of newborns in Nigeria who received chlorhexidine (CHX) on the umbilical cord stump, as reported by their mothers. This repeated cross-sectional study examines coverage across birth cohorts from 2014 to 2024, the contribution of each birth setting to coverage gains, and differences by wealth and state. Nigeria’s national strategy set a target of 52% coverage by 2021.

The study uses the 2016 and 2021 Multiple Indicator Cluster Surveys (MICS) and the 2018 and 2024 Demographic and Health Surveys (DHS). Each survey is analyzed separately. To find the file behind a manuscript estimate or figure, go to the [CSV output inventory](#csv-output-inventory).

## Software requirements

The study used **R 4.6.1**. Install the six required packages once from the R console.

```r
install.packages(c("haven", "dplyr", "tibble", "survey", "ggplot2", "scales"))
```

`haven` reads SPSS and Stata files. `dplyr` and `tibble` prepare records and output tables. `survey` estimates coverage, contrasts and confidence intervals under the survey design. `ggplot2` and `scales` produce the state funnel plots.

The archived documentation gives the R version only. To record the package versions for a new run, source a script in R and call `sessionInfo()` in the same session.

## Inputs and data access

For a rerun, request access to the restricted Nigeria microdata for your project. Obtain the women’s questionnaire files in SPSS format from UNICEF MICS and the Births Recode (BR) files in Stata format from the DHS Program. [mics.unicef.org/surveys](https://mics.unicef.org/surveys) · [dhsprogram.com/data/available-datasets.cfm](https://dhsprogram.com/data/available-datasets.cfm)

Place the files under `data_restricted/` in your project folder. Both MICS downloads use the filename `wm.sav`. Keep each copy in its survey-year folder.

| Survey | Expected path under data_restricted/ |
| :--- | :--- |
| 2016 MICS | `Nigeria MICS 2016-17 SPSS Datasets/wm.sav` |
| 2018 DHS | `Nigeria 2018DHS Datasets/NGBR7BDT/NGBR7BFL.DTA` |
| 2021 MICS | `Nigeria MICS 2021 SPSS Datasets/wm.sav` |
| 2024 DHS | `Nigeria 2024DHS Datasets/NGBR8ADT/NGBR8AFL.DTA` |

Keep the supplied `.gitignore` in the repository root. It excludes `data_restricted/`, `R_outputs/` and local R session files from new Git additions. Check that no restricted files are already tracked before publishing.

## Cohort and predictors

Each survey contributes the most recent eligible birth. The outcome is reported initial CHX application. MICS records CHX from the mother’s response to the cord-care question. DHS adds a CHX-specific prompt and interviewers show a product sample. The MICS analyses count CHX specifically across all birth settings. Published MICS tables combine CHX with other antiseptics among non-facility births.

| Survey | Eligibility in the script | CHX source variables |
| :--- | :--- | :--- |
| 2016 MICS | `CM13` affirmative and `WDOI - WDOBLC` from 0 to 24 months inclusive | `MN19IA` |
| 2018 DHS | `bidx == 1` and `b19` from 0 to 24 completed months inclusive | `s434h`, `s434ia`, `s434k`¹ |
| 2021 MICS | `CM17 == 1`, the survey’s recent-birth eligibility flag | `MN30`, `MN31A` |
| 2024 DHS | `bidx == 1` and `b19` from 0 to 24 completed months inclusive | `mnb6`, `mnb7a`, `mnb10` |

¹ The 2018 script uses the `_1` versions of all three CHX items when those columns are present.

Subgroups cover birth location (non-facility, private or public), wealth quintile, education (none, primary, secondary or higher), children ever born (1, 2–3, 4–5 or ≥6), maternal age (<20, 20–34 or ≥35), urban or rural residence, and antenatal care (ANC). MICS compares no ANC with any ANC. DHS groups visits as 0, 1–3 or ≥4. Each subgroup uses records from the national sample with a known value for that predictor.

## Set paths and run analyses

Open a terminal in the repository root, alongside the four R scripts and `data_restricted/`. No path edits are needed. Section 1 of each script already uses the current working directory.

```r
project_dir <- "."
```

Run these commands in the terminal in the order shown. Wait for each script to finish successfully before starting the next. Later analyses read CSVs from earlier runs.

```sh
Rscript "2016_MICS_NG_CHX_Horiz_Scale_Analysis.R"
Rscript "2018_DHS_NG_CHX_Horiz_Scale_Analysis.R"
Rscript "2021_MICS_NG_CHX_Horiz_Scale_Analysis.R"
Rscript "2024_DHS_NG_CHX_Horiz_Scale_Analysis.R"
```

**2021 MICS** reads the 2016 birth-location components CSV and the 2016 `wm.sav` in section 10. It stops at the decomposition if either file is missing.

**2024 DHS** reads the 2018 birth-location components CSV for decomposition point estimates and the 2018 BR microdata for their confidence intervals. It also reads `*_annex3_funnel_state_analysis.csv` from each earlier survey. It combines their unrounded weighted coverage percentages (chx_pct) with the 2024 estimates already in memory to produce the state-rank comparisons. If any earlier funnel CSV is missing, the script warns and skips the paired outlier tables, both rank CSVs and both scatter plots. Missing baseline components separately cause the decomposition to be skipped.

If you change the layout, update `input_file` and `outdir` in each affected script. Check `baseline_file` and `baseline_input` in 2021 section 10 and 2024 section 1, and `results_dir` and `previous_funnel_files` in 2024 section 1. Each script creates its output folder. Reruns replace same-named CSVs and PNGs and timestamp each funnel PDF.

## Analyses and outputs

To check a rerun, compare the files ending in `sample_flow.csv` and `national_coverage.csv` with the figures below. The national sample includes eligible births with a known CHX outcome and valid design information. Counts are unweighted. Coverage and its 95% confidence interval (CI) use the survey design.

| Survey | Source records | Eligible births | Missing CHX | National sample | CHX use, % (95% CI) |
| :--- | ---: | ---: | ---: | ---: | ---: |
| 2016 MICS | 36,176 | 11,204 | 0 | 11,204 | 5.6 (4.8–6.5) |
| 2018 DHS | 127,545 | 13,342 | 250 | 13,092 | 11.1 (10.2–12.1) |
| 2021 MICS | 40,326 | 10,008 | 199 | 9,809 | 11.2 (10.0–12.5) |
| 2024 DHS | 104,557 | 10,857 | 83 | 10,774 | 19.7 (18.4–21.1) |

In 2021 MICS the one eligible record with invalid survey-design information also had missing CHX. These exclusions overlap.

**Table 2** reports coverage by January–June and July–December birth cohorts with at least 500 unweighted births with known CHX. The last DHS cohort covers January–May 2024. 

**Table 3** reports the odds ratio per six months from a survey-weighted quasibinomial model and an omnibus Wald F test for differences among cohorts.

**Table 4** reports coverage by birth location. The Kitagawa decomposition separates changes in where women gave birth from changes in CHX use within each setting. Among births with a known location, increased use within settings accounted for 4.5 of the 5.5 percentage-point increase in MICS and 8.2 of the 8.6 percentage-point increase in DHS.

**Tables 5 and 6** report coverage by wealth quintile, the richest–poorest gap in percentage points, the richest-to-poorest ratio, the Slope Index of Inequality (SII), the Relative Index of Inequality (RII), and the Erreygers concentration index. The three indices use weighted ridit ranks across all five quintiles. Annex 2 gives coverage and contrasts for all seven subgroup characteristics.

**Table 7** counts the 36 states and the Federal Capital Territory in three coverage bands (below 10%, 10–26% inclusive and above 26%). Annex 3 gives state estimates and identifies outliers against each survey’s national coverage using two-sided 99.8% funnel limits.

## Reproducibility and interpretation

Both MICS designs use `wmweight`, cluster `HH1` and strata defined by `HH7` crossed with `HH6`. Both DHS designs use `v005 / 1000000` and cluster `v021`. The 2018 DHS uses `v024` crossed with `v022` for strata, and the 2024 DHS uses `v022`. All four scripts nest clusters within strata and set `survey.lonely.psu = "adjust"`.

Compare change within MICS (2016–2021) and within DHS (2018–2024) because the CHX questions differ. Subgroup comparisons are unadjusted, and equity tests apply within each survey. The descriptive decomposition includes births with a known location. Its delta-method intervals retain within-survey covariance and treat the two surveys as independent.

Coverage intervals use a logit transformation. Five states in 2016 MICS had zero observed CHX use. They count in the below-10% coverage band and have a funnel status of `Not estimable` because their logit precision is undefined.

## Citation, licensing, and contact

Ricca J, Badmus O, Mohan D, Adeniran B, James O, Jatau AA, Hodgins S, Kim Y-M, Biesma R. *Horizontal scale-up of chlorhexidine use in newborns in Nigeria 2014–2024: a repeated cross-sectional study of coverage trends, service delivery channels, and equity.* Manuscript version of 24 November 2026. Journal citation and article DOI pending.

## Archived code and analytical outputs

### R analysis scripts (Version 1.0.0)
https://doi.org/10.5281/zenodo.25419756

### Analytical outputs (Version 1.0.0)
https://doi.org/10.5281/zenodo.25419027

## Citation
Researchers using these materials are requested to cite the associated manuscript and the relevant Zenodo records.

Another related article examines institutionalization of the national strategy:
[preprint](https://doi.org/10.1101/2025.10.22.25338605)

Another related article examines state implementation strength and CHX use in a multilevel model: 
.............................

For questions about the analysis or to report a discrepancy, contact Jim Ricca, corresponding author, at [jricca1@jh.edu](mailto:jricca1@jh.edu).

## CSV output inventory

A complete run creates 99 CSVs in `R_outputs/`. Each survey also produces a funnel plot in PNG and PDF formats. In the PDF filenames below, `YYYYMMDD_HHMMSS` represents the run date and time. The 2024 DHS script also produces two state-rank scatter plots.

| Survey | Output folder | CSV files | Plot files |
| :--- | :--- | ---: | :--- |
| [2016 MICS](#2016-mics) | `R_outputs/2016MICS outputs/` | 21 | 1 PNG, 1 PDF |
| [2018 DHS](#2018-dhs) | `R_outputs/2018DHS outputs/` | 21 | 1 PNG, 1 PDF |
| [2021 MICS](#2021-mics) | `R_outputs/2021MICS outputs/` | 26 | 1 PNG, 1 PDF |
| [2024 DHS](#2024-dhs) | `R_outputs/2024DHS outputs/` | 31 | 3 PNG, 1 PDF |

Table numbers without an annex label refer to the main manuscript. Each survey’s two Annex 2 Table 2 CSVs contain the same seven contrasts. The 2024 DHS folder holds the outlier summary for both pairs (Annex 3 Table 5) and the state classifications for MICS and DHS (Annex 3 Tables 6a and 6b).

For Annex 2 Table 3 sample distributions, use the subgroup denominators and missingness diagnostics. Section 12 of the 2024 script matches the 37 states/FCT by name and ranks unrounded weighted CHX coverage within each survey (rank 1 = highest; ties receive average ranks). Figure A compares 2021 MICS with 2016 MICS, and Figure B compares 2024 DHS with 2018 DHS. Each plot shows Spearman’s ρ². Section 13 saves both plots and the underlying rank and correlation CSVs. Annexes 1 and 4 draw on survey questionnaires and published international comparisons.

### 2016 MICS

**R script** `2016_MICS_NG_CHX_Horiz_Scale_Analysis.R`

**Output folder** `R_outputs/2016MICS outputs/`

| No. | CSV output filename | Table or analysis |
| ---: | :--- | :--- |
| 1 | `NG_CHX_2016_MICS_manuscript_table1_sample_flow.csv` | Table 1 |
| 2 | `NG_CHX_2016_MICS_manuscript_table1_missingness_diagnostic.csv` | Table 1 note and Annex 2 Table 3 |
| 3 | `NG_CHX_2016_MICS_manuscript_table2_birth_cohort_coverage.csv` | Table 2 |
| 4 | `NG_CHX_2016_MICS_manuscript_table2_cohort_inclusion_counts.csv` | Table 2 cohort eligibility |
| 5 | `NG_CHX_2016_MICS_manuscript_table3_national_coverage.csv` | Table 3 national estimate |
| 6 | `NG_CHX_2016_MICS_manuscript_table3_national_cohort_trends.csv` | Table 3 trend tests |
| 7 | `NG_CHX_2016_MICS_manuscript_table4_birth_location.csv` | Table 4 |
| 8 | `NG_CHX_2016_MICS_manuscript_table4_birth_location_components_summary.csv` | Table 4 support |
| 9 | `NG_CHX_2016_MICS_manuscript_decomposition_birth_location_components.csv` | Decomposition inputs |
| 10 | `NG_CHX_2016_MICS_manuscript_table5_wealth_quintiles.csv` | Table 5 |
| 11 | `NG_CHX_2016_MICS_manuscript_table5_table6_wealth_summary.csv` | Tables 5 and 6 |
| 12 | `NG_CHX_2016_MICS_manuscript_table6_wealth_inequality.csv` | Table 6 |
| 13 | `NG_CHX_2016_MICS_manuscript_table6_wealth_ridit_ranks.csv` | Table 6 model inputs |
| 14 | `NG_CHX_2016_MICS_manuscript_table7_annex3_table2_state_categories.csv` | Table 7, Annex 3 Table 2 |
| 15 | `NG_CHX_2016_MICS_annex2_table1_subgroup_coverage.csv` | Annex 2 Tables 1 and 3 |
| 16 | `NG_CHX_2016_MICS_annex2_table2_endpoint_ratios_and_gaps.csv` | Annex 2 Table 2 |
| 17 | `NG_CHX_2016_MICS_annex2_table2_endpoint_contrasts_summary.csv` | Annex 2 Table 2 |
| 18 | `NG_CHX_2016_MICS_annex3_table1_state_coverage.csv` | Annex 3 Table 1 |
| 19 | `NG_CHX_2016_MICS_annex3_funnel_state_analysis.csv` | Annex 3 funnel plot |
| 20 | `NG_CHX_2016_MICS_annex3_table3_outlier_counts.csv` | Annex 3 Table 3 |
| 21 | `NG_CHX_2016_MICS_annex3_table4_outlier_names.csv` | Annex 3 Table 4 |

**Annex 3 funnel plot**

- `NG_CHX_2016_MICS_annex3_funnel.png`
- `NG_CHX_2016_MICS_annex3_funnel_YYYYMMDD_HHMMSS.pdf`

### 2018 DHS

**R script** `2018_DHS_NG_CHX_Horiz_Scale_Analysis.R`

**Output folder** `R_outputs/2018DHS outputs/`

| No. | CSV output filename | Table or analysis |
| ---: | :--- | :--- |
| 1 | `NG_CHX_2018_DHS_manuscript_table1_sample_flow.csv` | Table 1 |
| 2 | `NG_CHX_2018_DHS_manuscript_table1_missingness_diagnostic.csv` | Table 1 note and Annex 2 Table 3 |
| 3 | `NG_CHX_2018_DHS_manuscript_table2_birth_cohort_coverage.csv` | Table 2 |
| 4 | `NG_CHX_2018_DHS_manuscript_table2_cohort_inclusion_counts.csv` | Table 2 cohort eligibility |
| 5 | `NG_CHX_2018_DHS_manuscript_table3_national_coverage.csv` | Table 3 national estimate |
| 6 | `NG_CHX_2018_DHS_manuscript_table3_national_cohort_trends.csv` | Table 3 trend tests |
| 7 | `NG_CHX_2018_DHS_manuscript_table4_birth_location.csv` | Table 4 |
| 8 | `NG_CHX_2018_DHS_manuscript_table4_birth_location_components_summary.csv` | Table 4 support |
| 9 | `NG_CHX_2018_DHS_manuscript_decomposition_birth_location_components.csv` | Decomposition inputs |
| 10 | `NG_CHX_2018_DHS_manuscript_table5_wealth_quintiles.csv` | Table 5 |
| 11 | `NG_CHX_2018_DHS_manuscript_table5_table6_wealth_summary.csv` | Tables 5 and 6 |
| 12 | `NG_CHX_2018_DHS_manuscript_table6_wealth_inequality.csv` | Table 6 |
| 13 | `NG_CHX_2018_DHS_manuscript_table6_wealth_ridit_ranks.csv` | Table 6 model inputs |
| 14 | `NG_CHX_2018_DHS_manuscript_table7_annex3_table2_state_categories.csv` | Table 7, Annex 3 Table 2 |
| 15 | `NG_CHX_2018_DHS_annex2_table1_subgroup_coverage.csv` | Annex 2 Tables 1 and 3 |
| 16 | `NG_CHX_2018_DHS_annex2_table2_endpoint_ratios_and_gaps.csv` | Annex 2 Table 2 |
| 17 | `NG_CHX_2018_DHS_annex2_table2_endpoint_contrasts_summary.csv` | Annex 2 Table 2 |
| 18 | `NG_CHX_2018_DHS_annex3_table1_state_coverage.csv` | Annex 3 Table 1 |
| 19 | `NG_CHX_2018_DHS_annex3_funnel_state_analysis.csv` | Annex 3 funnel plot |
| 20 | `NG_CHX_2018_DHS_annex3_table3_outlier_counts.csv` | Annex 3 Table 3 |
| 21 | `NG_CHX_2018_DHS_annex3_table4_outlier_names.csv` | Annex 3 Table 4 |

**Annex 3 funnel plot**

- `NG_CHX_2018_DHS_annex3_funnel.png`
- `NG_CHX_2018_DHS_annex3_funnel_YYYYMMDD_HHMMSS.pdf`

### 2021 MICS

**R script** `2021_MICS_NG_CHX_Horiz_Scale_Analysis.R`

**Output folder** `R_outputs/2021MICS outputs/`

| No. | CSV output filename | Table or analysis |
| ---: | :--- | :--- |
| 1 | `NG_CHX_2021_MICS_manuscript_table1_sample_flow.csv` | Table 1 |
| 2 | `NG_CHX_2021_MICS_manuscript_table1_missingness_diagnostic.csv` | Table 1 note and Annex 2 Table 3 |
| 3 | `NG_CHX_2021_MICS_manuscript_table2_birth_cohort_coverage.csv` | Table 2 |
| 4 | `NG_CHX_2021_MICS_manuscript_table2_cohort_inclusion_counts.csv` | Table 2 cohort eligibility |
| 5 | `NG_CHX_2021_MICS_manuscript_table3_national_coverage.csv` | Table 3 national estimate |
| 6 | `NG_CHX_2021_MICS_manuscript_table3_national_cohort_trends.csv` | Table 3 trend tests |
| 7 | `NG_CHX_2021_MICS_manuscript_table4_birth_location.csv` | Table 4 |
| 8 | `NG_CHX_2021_MICS_manuscript_table4_birth_location_components_summary.csv` | Table 4 support |
| 9 | `NG_CHX_2021_MICS_manuscript_decomposition_birth_location_components.csv` | Decomposition inputs |
| 10 | `NG_CHX_2021_MICS_manuscript_table5_wealth_quintiles.csv` | Table 5 |
| 11 | `NG_CHX_2021_MICS_manuscript_table5_table6_wealth_summary.csv` | Tables 5 and 6 |
| 12 | `NG_CHX_2021_MICS_manuscript_table6_wealth_inequality.csv` | Table 6 |
| 13 | `NG_CHX_2021_MICS_manuscript_table6_wealth_ridit_ranks.csv` | Table 6 model inputs |
| 14 | `NG_CHX_2021_MICS_manuscript_table7_annex3_table2_state_categories.csv` | Table 7, Annex 3 Table 2 |
| 15 | `NG_CHX_2021_MICS_annex2_table1_subgroup_coverage.csv` | Annex 2 Tables 1 and 3 |
| 16 | `NG_CHX_2021_MICS_annex2_table2_endpoint_ratios_and_gaps.csv` | Annex 2 Table 2 |
| 17 | `NG_CHX_2021_MICS_annex2_table2_endpoint_contrasts_summary.csv` | Annex 2 Table 2 |
| 18 | `NG_CHX_2021_MICS_annex3_table1_state_coverage.csv` | Annex 3 Table 1 |
| 19 | `NG_CHX_2021_MICS_annex3_funnel_state_analysis.csv` | Annex 3 funnel plot |
| 20 | `NG_CHX_2021_MICS_annex3_table3_outlier_counts.csv` | Annex 3 Table 3 |
| 21 | `NG_CHX_2021_MICS_annex3_table4_outlier_names.csv` | Annex 3 Table 4 |
| 22 | `NG_CHX_2021_MICS_manuscript_decomposition_baseline_reconciliation.csv` | Baseline data check |
| 23 | `NG_CHX_2021_MICS_manuscript_decomposition_joint_moments.csv` | Decomposition CI inputs |
| 24 | `NG_CHX_2021_MICS_manuscript_decomposition_joint_covariance.csv` | Decomposition CI inputs |
| 25 | `NG_CHX_2021_MICS_manuscript_decomposition_Kitagawa_by_location.csv` | Location contributions |
| 26 | `NG_CHX_2021_MICS_manuscript_decomposition_summary.csv` | Decomposition results |

**Annex 3 funnel plot**

- `NG_CHX_2021_MICS_annex3_funnel.png`
- `NG_CHX_2021_MICS_annex3_funnel_YYYYMMDD_HHMMSS.pdf`

### 2024 DHS

**R script** `2024_DHS_NG_CHX_Horiz_Scale_Analysis.R`

**Output folder** `R_outputs/2024DHS outputs/`

| No. | CSV output filename | Table or analysis |
| ---: | :--- | :--- |
| 1 | `NG_CHX_2024_DHS_manuscript_table1_sample_flow.csv` | Table 1 |
| 2 | `NG_CHX_2024_DHS_manuscript_table1_missingness_diagnostic.csv` | Table 1 note and Annex 2 Table 3 |
| 3 | `NG_CHX_2024_DHS_manuscript_table2_birth_cohort_coverage.csv` | Table 2 |
| 4 | `NG_CHX_2024_DHS_manuscript_table2_cohort_inclusion_counts.csv` | Table 2 cohort eligibility |
| 5 | `NG_CHX_2024_DHS_manuscript_table3_national_coverage.csv` | Table 3 national estimate |
| 6 | `NG_CHX_2024_DHS_manuscript_table3_national_cohort_trends.csv` | Table 3 trend tests |
| 7 | `NG_CHX_2024_DHS_manuscript_table4_birth_location.csv` | Table 4 |
| 8 | `NG_CHX_2024_DHS_manuscript_table4_birth_location_components_summary.csv` | Table 4 support |
| 9 | `NG_CHX_2024_DHS_manuscript_decomposition_birth_location_components.csv` | Decomposition inputs |
| 10 | `NG_CHX_2024_DHS_manuscript_table5_wealth_quintiles.csv` | Table 5 |
| 11 | `NG_CHX_2024_DHS_manuscript_table5_table6_wealth_summary.csv` | Tables 5 and 6 |
| 12 | `NG_CHX_2024_DHS_manuscript_table6_wealth_inequality.csv` | Table 6 |
| 13 | `NG_CHX_2024_DHS_manuscript_table6_wealth_ridit_ranks.csv` | Table 6 model inputs |
| 14 | `NG_CHX_2024_DHS_manuscript_table7_annex3_table2_state_categories.csv` | Table 7, Annex 3 Table 2 |
| 15 | `NG_CHX_2024_DHS_annex2_table1_subgroup_coverage.csv` | Annex 2 Tables 1 and 3 |
| 16 | `NG_CHX_2024_DHS_annex2_table2_endpoint_ratios_and_gaps.csv` | Annex 2 Table 2 |
| 17 | `NG_CHX_2024_DHS_annex2_table2_endpoint_contrasts_summary.csv` | Annex 2 Table 2 |
| 18 | `NG_CHX_2024_DHS_annex3_table1_state_coverage.csv` | Annex 3 Table 1 |
| 19 | `NG_CHX_2024_DHS_annex3_funnel_state_analysis.csv` | Annex 3 funnel plot |
| 20 | `NG_CHX_2024_DHS_annex3_table3_outlier_counts.csv` | Annex 3 Table 3 |
| 21 | `NG_CHX_2024_DHS_annex3_table4_outlier_names.csv` | Annex 3 Table 4 |
| 22 | `NG_CHX_2024_DHS_manuscript_decomposition_baseline_reconciliation.csv` | Baseline data check |
| 23 | `NG_CHX_2024_DHS_manuscript_decomposition_joint_moments.csv` | Decomposition CI inputs |
| 24 | `NG_CHX_2024_DHS_manuscript_decomposition_joint_covariance.csv` | Decomposition CI inputs |
| 25 | `NG_CHX_2024_DHS_manuscript_decomposition_Kitagawa_by_location.csv` | Location contributions |
| 26 | `NG_CHX_2024_DHS_manuscript_decomposition_summary.csv` | Decomposition results |
| 27 | `NG_CHX_2024_DHS_annex3_table5_within_type_outlier_summary.csv` | Annex 3 Table 5 |
| 28 | `NG_CHX_2024_DHS_annex3_table6a_MICS_state_classifications.csv` | Annex 3 Table 6a, MICS |
| 29 | `NG_CHX_2024_DHS_annex3_table6b_DHS_state_classifications.csv` | Annex 3 Table 6b, DHS |
| 30 | `NG_CHX_2024_DHS_annex3_state_coverage_ranks.csv` | Figures A and B: four surveys’ coverage estimates and state ranks |
| 31 | `NG_CHX_2024_DHS_annex3_spearman_rank_correlations.csv` | Figures A and B: number of states/FCT, Spearman’s ρ and ρ² |

**Annex 3 funnel plot**

- `NG_CHX_2024_DHS_annex3_funnel.png`
- `NG_CHX_2024_DHS_annex3_funnel_YYYYMMDD_HHMMSS.pdf`

**Annex 3 state-rank scatter plots**

- `NG_CHX_2024_DHS_annex3_figure_A_MICS_ranks.png`
- `NG_CHX_2024_DHS_annex3_figure_B_DHS_ranks.png`
