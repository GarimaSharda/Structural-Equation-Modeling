# Economic Insecurity, Interpersonal Trust, and Institutional Confidence in India

**Structural Equation Modelling | KU Leuven**

## Project Overview

This project investigates the relationship between economic insecurity and confidence in political and legal institutions in India, using data from Wave 7 of the World Values Survey (WVS).

The central research question is:

*To what extent is economic insecurity associated with lower confidence in political and legal institutions in India, and is this association statistically mediated by interpersonal trust?*

Structural equation modelling (SEM) is used to estimate relationships between latent constructs while accounting for measurement error. Because the data are observational and cross-sectional, the analysis examines statistical associations and indirect effects rather than establishing causal mediation.

## Dataset

**Source:** World Values Survey, Wave 7 — India  
**File:** `F00017091-WVS_Wave_7_India_Excel_v6.0.xlsx`  
**Original sample:** 1,692 respondents  
**Primary complete-case sample:** 1,335 respondents

The dataset is not included in this repository. It can be obtained from the [World Values Survey](https://www.worldvaluessurvey.org/).

The R script prompts users to select the original Excel dataset interactively, so no machine-specific file paths are required.

## Variables and Measurement

Three principal latent constructs are examined:

| Construct | WVS variables | Description |
|---|---|---|
| Economic insecurity | Q51, Q53, Q54, Q55 | Experiences of deprivation involving food, medical treatment, cash income and shelter |
| Interpersonal trust | Q59–Q63 | Trust in neighbours, personally known people, strangers and people from different religious or national backgrounds |
| Institutional confidence | Q69–Q74 | Confidence in the police, courts, national government, political parties, parliament and civil services |

Indicators are recoded so that higher values represent greater economic insecurity, interpersonal trust or institutional confidence, respectively.

The adjusted models include sex, age, education, employment status and urban/rural residence as covariates.

## Methodology

The analysis is implemented in R using the `lavaan` package.

The current workflow includes:

1. Data preparation, recoding and missingness assessment.
2. Confirmatory factor analysis (CFA) to evaluate the measurement model.
3. Baseline and covariate-adjusted structural equation models.
4. Estimation of direct, indirect and total associations.
5. Sensitivity analyses using alternative measures of interpersonal trust.
6. Comparisons across models using a common analytical sample.
7. Survey-weighted SEM using the WVS post-stratification weight.
8. A PSU-level cluster-bootstrap sensitivity analysis.

The primary SEM uses weighted least squares with mean- and variance-adjusted test statistics (WLSMV), appropriate for the ordered categorical indicators.

The alternative generalized-trust model uses a binary mediator and a probit specification. Its coefficient product is not interpreted as a natural indirect effect on the probability scale.

## Repository Contents

| File | Purpose |
|---|---|
| `SEM_Analysis.R` | Main analysis script |
| `README.md` | Project documentation |
| `SEM_Final_Report.Rmd` | Planned R Markdown report |
| `SEM_Final_Report.pdf` | Planned final research paper |

The R Markdown and final report will be added as the project progresses.

## Running the Analysis

**Requirements:** R, RStudio (recommended), and the `readxl` and `lavaan` packages.

1. Download the WVS Wave 7 India Excel v6.0 dataset.
2. Open `SEM_Analysis.R` in RStudio.
3. Run the script from the beginning.
4. When prompted, browse to and select the downloaded Excel file.
5. Review the results saved in the automatically generated `results/` directory.

No modification of the input file path is necessary.

The cluster bootstrap is disabled by default to avoid unnecessary computation. It can be enabled by setting:

```r
RUN_BOOTSTRAP <- TRUE
BOOTSTRAP_REPS <- 1000
```

A smaller number of replications, such as 20, can be used to test computational stability. Such a pilot is not sufficient for final bootstrap confidence intervals.

## Current Status

The primary CFA and mediation models, alternative trust specifications, and survey-weighted models have been estimated.

Initial PSU-level bootstrap testing completed successfully with 20 out of 20 replications converging. The full cluster-bootstrap analysis and final methodological checks remain to be completed.

The final report is under development.

## Limitations

Several limitations are important when interpreting the findings:

- The cross-sectional design does not establish causal relationships or causal mediation.
- Complete-case analysis may introduce selection bias if missingness is systematic.
- Survey weighting addresses selected differences in sample composition but does not automatically account for every aspect of the complex sampling design.
- PSU-level bootstrap resampling is used as a sensitivity analysis and should not be interpreted as a fully design-consistent variance estimator.
- The binary generalized-trust model has a different measurement and link-function specification from the latent interpersonal-trust models.

These limitations will be considered when presenting and discussing the final results.

## Project Status

**Work in progress — December 2026**

This repository will be updated as the statistical analysis is finalized and the research paper is completed.
