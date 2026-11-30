# Recreational Cannabis Laws in the United States, 2013–2024

This repository contains data-processing and analysis code for:

Beyond legalization: characterizing distinct recreational cannabis regulatory approaches across US states, 2013-2024
Ariadne E Rivera-Aguirre, Ellicott C Matthay, Álvaro Castillo-Carniglia, Silvia S Martins, Iván Díaz, Magdalena Cerdá
medRxiv 2026.02.26.26346986; doi: https://doi.org/10.64898/2026.02.26.26346986 

## Overview 

This study characterizes recreational cannabis law (RCL) approaches across the 50 US states and the District of Columbia between 2013 and 2024.

The project:

1. Compiles annual state-level recreational cannabis policy data.
2. Creates a policy analytic dataset containing 16 candidate RCL provisions.
3. Uses latent class analysis (LCA) to identify distinct state-year recreational cannabis regulatory approaches.
4. Conducts sensitivity analyses to assess the robustness of the primary LCA solution.
5. Merges LCA results with lagged state-level characteristics.
6. Estimates associations between state characteristics and RCL classes using a manual three-step multinomial modeling approach.

The primary LCA includes 612 state-years (51 jurisdictions × 12 years). The selected four-class solution identifies:

- **No RCL**
- **Pre-commercial**
- **Full Access**
- **Dispensary Access**

## Data access and availability

Data comes from a variety of public data sources as outlined here: 

### Recreational cannabis policy data

| Data source | Use in project | Years |
|---|---|---:|
| National Institute on Alcohol Abuse and Alcoholism Alcohol Policy Information System (APIS), *Recreational Use of Cannabis*, Volumes 1 and 2 | Primary source for state recreational cannabis law provisions | 2013–2024 |
| Martins et al. medical/recreational cannabis policy implementation data | Medical cannabis law timing, medical outlets, and home-cultivation coding | 2013–2024 |
| Network for Public Health Law, Marijuana Policy Project, and state government websites | Cross-checking and supplementary coding of selected policy provisions | As needed |

APIS policy data were coded according to policies in effect on **January 1** of each year.

### State-level characteristics

State characteristics were assembled for 2019–2023 and lagged by one year for analyses of RCL classes in 2020–2024.

| Domain | Variable(s) used | Source | Raw-data years |
|---|---|---|---:|
| Cannabis use | Past-month cannabis use among people aged 12+ | National Survey on Drug Use and Health (NSDUH) state small-area estimates, SAMHSA | 2010–2019; 2021–2023 |
| Cannabis market | Cannabis sales; dispensary counts | State websites; Weedmaps data | 2017–2024 |
| Policy diffusion | Proportion of neighboring states with RCLs | APIS policy data plus state adjacency data from `tigris`/`spdep` | 2013–2024 |
| Prior cannabis policy | Years since medical cannabis law adoption | Martins et al. policy implementation data | 2013–2024 |
| Alcohol policy | Beer excise tax | APIS | 2012–2024 |
| Tobacco policy | Cigarette excise tax | Urban-Brookings Tax Policy Center / Federation of Tax Administrators | 2019–2023 |
| Political context | Republican and Democratic presidential vote share | MIT Election Data and Science Lab | 2012, 2016, 2020 |
| Civic organizations | Establishments in NAICS 813, per capita | U.S. Census County Business Patterns API | 2018–2023 |
| Demographic and socioeconomic characteristics | Population, race/ethnicity, median age, education, household income, Gini coefficient | American Community Survey 5-year estimates | 2012–2023 |
| Urbanicity | Percent urban population | U.S. Census Bureau 2010/2020 Urban-Rural Classification | 2010, 2020 |
| Employment | Unemployment rate | U.S. Bureau of Labor Statistics Local Area Unemployment Statistics | 2012–2023 |
| Other state policy/context measures | Medicaid expansion, ballot initiatives, abortion policy, state financial measures | KFF, NCSL, Urban Institute, and project-specific source files | 2012–2024 |

### Key analytic datasets

| File | Description |
|---|---|
| `data/3_analytic/cannabis_lca_analytic_2013_2024_updated.csv` | Main state-year policy dataset used for LCA and sensitivity analyses |
| `data/3_analytic/cannabis_lca_analytic_2020_2024_updated.csv` | Policy dataset restricted to 2020–2024 |
| `data/3_analytic/lca_provisions_category_labels.csv` | Labels and definitions for policy indicators and response categories |
| `data/3_analytic/analytic_allvars_2020_2024.csv` | Dataset containing policy data, LCA-related identifiers, and lagged state-level characteristics for descriptive and correlates analyses |

## Policy provisions

The project initially considers 16 candidate recreational cannabis law provisions across the following domains:

- Governance
- Products permitted
- Access and retail controls
- Consumption restrictions
- Pricing and taxation
- Marketing
- Underage restrictions
- Driving restrictions

The primary LCA retains 11 indicators:

1. Local authority
2. THC potency limits
3. Retail consumption setting
4. Public-use restrictions
5. Home delivery
6. Taxation regime
7. Pricing controls
8. Packaging/warning-labeling requirements
9. Advertising restrictions
10. Impaired-driving restrictions
11. Open-container restrictions

Detailed definitions and coding rules are provided in:

- `01b_create_table1_provision_descriptions.R`
- `data/3_analytic/lca_provisions_category_labels.csv`
- Appendix Table S1

### Data sources

1. Substance Abuse and Mental Health Services Administration (SAMHSA). National Survey on Drug Use and Health (NSDUH).
2. 
3. 
4. Martins et al. 
5. Alcohol Policy Information System (APIS).
6. 
7. MIT Election Data and Science Lab.
8. National Association of State Budget Officers (NASBO).
9. U.S. Census Bureau, American Community Survey 5-Year Estimates.
10. U.S. Bureau of Labor Statistics, Local Area Unemployment Statistics.
11. U.S. Census Bureau, 2020 Census Urban and Rural Classification.
12. U.S. Census Bureau, Economic Census.


## Computational requirements

### Software

| Software | Version used or recommended | Purpose |
|---|---:|---|
| Python | 3.9+ | Downloading, cleaning, and merging APIS recreational cannabis policy data |
| R | 4.4.2+ | Data cleaning, dataset construction, descriptive analyses, LCA, tables, and figures |
| Stata | 18 | Construction of the main LCA policy analytic dataset |
| Mplus | 8.11 | Latent class analysis, multilevel LCA, and three-step multinomial models |

### R packages

```r
tidyverse
here
haven
readxl
tidycensus
tigris
sf
spdep
MplusAutomation
gt
scales
glue
caret
car
corrplot
pdftools
httr
jsonlite
lmtp
``` 

### Folder structure

```
├── code/
│   ├── 00_data_cleaning/
│   ├── 01_lca_dataset/
│   ├── 02_lca_models/
│   ├── 03_covariate_dataset/
│   ├── 04_correlates/
│   └── 06_revision_and_diagnostics/
│
├── data/
│   ├── 1_raw/                 # Original source files; generally not tracked
│   ├── 2_intermediate/        # Cleaned and intermediate files; generally not tracked
│   └── 3_analytic/            # Analytic datasets and indicator-label files
│
├── results/
│   ├── lca/
│   │   ├── main/
│   │   │   ├── sd/             # Primary standard LCA
│   │   │   ├── ml/             # Multilevel LCA sensitivity analysis
│   │   │   └── knownclass/     # Known-class/anchored-class diagnostic
│   │   └── sensitivity/
│   │       ├── noDC/
│   │       ├── rcl/
│   │       ├── rcl_styr_only/
│   │       ├── years_2020_2024/
│   │       ├── annual_2020_2024/
│   │       └── supplyvars/
│   │
│   ├── correlates/
│   ├── r3step/
│   ├── tables/
│   └── figures/
│
├── LICENSE
└── README.md
```


## Code

All scripts are located in the [`code/`](code/) directory. The workflow is organized numerically: data cleaning (`00`), analytic dataset creation (`01`), latent class analysis (`02`), covariate merging (`03`), descriptive/correlation analyses (`04`), correlates analyses (`05`), and additional diagnostics (`06`).

### 0. Data cleaning and intermediate datasets

| Script | Description |
|---|---|
| [`00a_clean_rml_policydata.ipynb`](code/00a_clean_rml_policydata.ipynb) | Downloads, extracts, and cleans APIS Recreational Use of Cannabis Volumes 1 and 2 data for 2013–2024; creates the intermediate APIS policy dataset. |
| [`00b_clean_NSDUH.R`](code/00b_clean_NSDUH.R) | Cleans NSDUH state small-area estimates, including past-month and past-year cannabis use, perceived risk, incidence, and substance use disorder measures by age group. |
| [`00c_clean_acs.R`](code/00c_clean_acs.R) | Downloads and processes ACS 5-year demographic and socioeconomic measures; also prepares unemployment and urban-population data. |
| [`00d_create_neighbor_rcl.R`](code/00d_create_neighbor_rcl.R) | Creates state-neighbor measures, including whether any neighboring state has an RCL and the percentage of neighboring states with an RCL. |
| [`00e_clean_election_returns.R`](code/00e_clean_election_returns.R) | Processes presidential election returns and calculates state-level vote shares by party. |
| [`00f_compile_other_policies.R`](code/00f_compile_other_policies.R) | Compiles additional state policy and context measures, including Medicaid expansion, abortion policy, ballot initiatives, and state financial measures. |
| [`00g_clean_social_organizations.R`](code/00g_clean_social_organizations.R) | Downloads County Business Patterns data for NAICS 813 social organizations. |
| [`00h_clean_weedmaps.R`](code/00h_clean_weedmaps.R) | Cleans Weedmaps dispensary data and creates annual state-level dispensary counts. |
| [`00i_clean_cigarette_tax.R`](code/00i_clean_cigarette_tax.R) | Extracts annual state cigarette excise-tax rates from Tax Policy Center/Federation of Tax Administrators tables. |

### 1. Create LCA analytic datasets and provision documentation

| Script | Description |
|---|---|
| [`01a_create_lca_analytic_dataset.do`](code/01a_create_lca_analytic_dataset.do) | Creates the primary state-year recreational cannabis policy dataset for LCA. It derives policy measures including medical cannabis law timing, retail sales, home cultivation, delivery, labeling, advertising, taxation, driving, and other cannabis-policy provisions. |
| [`01b_Table1_provision_description.R`](code/01b_Table1_provision_description.R) | Creates Table 1, documents policy provision definitions and category distributions, and writes the policy-indicator label file used in figures and tables. |

Primary analytic datasets:

- [`cannabis_lca_analytic_2013_2024_updated.csv`](data/3_analytic/cannabis_lca_analytic_2013_2024_updated.csv): policy dataset for all 51 jurisdictions and 12 years (2013–2024).
- [`cannabis_lca_analytic_2020_2024_updated.csv`](data/3_analytic/cannabis_lca_analytic_2020_2024_updated.csv): policy dataset restricted to 2020–2024.
- [`lca_provisions_category_labels.csv`](data/3_analytic/lca_provisions_category_labels.csv): labels and definitions for policy indicators and their response categories.

### 2. Latent class analysis

#### Primary models

| Script | Description |
|---|---|
| [`02a_main_sd.R`](code/02a_main_sd.R) | Runs the primary pooled standard LCA for 2013–2024. Fits 1- through 5-class models, produces model-fit statistics, creates item-response probability tables, and generates the main state-year LCA figure. |
| [`02abis_main_sd_Figure2.R`](code/02abis_main_sd_Figure2.R) | Creates Figure 2 from the selected primary standard-LCA solution. |
| [`02abis_models_lca_2013_2024.qmd`](code/02abis_models_lca_2013_2024.qmd) | Quarto document used to summarize and present LCA model results for 2013–2024. |
| [`02abis_models_lca_2013_2024.html`](code/02abis_models_lca_2013_2024.html) | Rendered HTML version of the LCA model-results document. |
| [`02b_main_ml.R`](code/02b_main_ml.R) | Runs the multilevel LCA sensitivity analysis, accounting for clustering of state-years within states. |

#### Sensitivity analyses

| Script | Description |
|---|---|
| [`02c_sensitivity_exclude_dc.R`](code/02c_sensitivity_exclude_dc.R) | Re-estimates four-class standard and multilevel LCA models excluding the District of Columbia. |
| [`02d_sensitivity_rcl_states.R`](code/02d_sensitivity_rcl_states.R) | Re-estimates the standard LCA among jurisdictions that adopted an RCL at any point during 2013–2024, retaining all years for those jurisdictions. |
| [`02e_sensitivity_rcl_stateyears_only.R`](code/02e_sensitivity_rcl_stateyears_only.R) | Estimates a three-class standard LCA restricted to state-years in which an RCL was in effect. |
| [`02f_sensitivity_2020_2024.R`](code/02f_sensitivity_2020_2024.R) | Re-estimates standard and multilevel four-class LCA models restricted to 2020–2024. |
| [`02g_sensitivity_annual_2020_2024.R`](code/02g_sensitivity_annual_2020_2024.R) | Estimates separate annual four-class standard LCAs for each year from 2020 through 2024. |
| [`02h_all_indicators_lca.R`](code/02h_all_indicators_lca.R) | Conducts an exploratory LCA using a broader set of policy indicators. |
| [`02i_classification_agreement_sensitivity.R`](code/02i_classification_agreement_sensitivity.R) | Compares class assignments from the primary and sensitivity models using classification accuracy and Cohen’s kappa. |
| [`02c_accuracykappa_sensitivtyanalysis.R`](code/02c_accuracykappa_sensitivtyanalysis.R) | Earlier/alternate script for classification-agreement and sensitivity-analysis checks. |

### 3. Merge LCA results with state characteristics

| Script | Description |
|---|---|
| [`03_merge_lcaresults_covariates.R`](code/03_merge_lcaresults_covariates.R) | Merges primary LCA assignments with one-year-lagged state-level characteristics for 2020–2024, including cannabis use, sales, dispensaries, policy diffusion, demographics, socioeconomic measures, taxes, and political characteristics. |

### 4. Descriptive, correlation, and multicollinearity analyses

| Script | Description |
|---|---|
| [`04_correlation_vif_diagnostics`](code/04_correlation_vif_diagnostics) | Calculates pairwise correlations and variance inflation factors for candidate state-level correlates. |
| [`04b_Table2_StateYear_Characteristics_RCL_2020_2024.R`](code/04b_Table2_StateYear_Characteristics_RCL_2020_2024.R) | Creates the descriptive state-year characteristics table by RCL class for 2020–2024 (Table 2). |

### 5. Correlates of recreational cannabis regulatory approaches

| Script | Description |
|---|---|
| [`05a_manual_3step_multinomial_correlates.R`](code/05a_manual_3step_multinomial_correlates.R) | Implements the manual three-step multinomial model. It incorporates classification error from the primary four-class LCA and estimates associations between lagged state characteristics and RCL class membership in 2020–2024. Produces Table 3. |

### 6. Additional diagnostics and robustness checks

| Script | Description |
|---|---|
| [`06a_knownclass_no_rcl_diagnostic.R`](code/06a_knownclass_no_rcl_diagnostic.R) | Uses the Mplus `TRAINING` option to fix No-RCL state-years to a known class and compares results with the primary model. |
| [`06b_local_dependence_alternative_models.R`](code/06b_local_dependence_alternative_models.R) | Runs alternative LCA specifications to assess local dependence and evaluate indicator-collapsing strategies. |
| [`06c_local_dependence_comparison.R`](code/06c_local_dependence_comparison.R) | Extracts and summarizes TECH10 bivariate residual diagnostics; compares model fit and class stability across alternative indicator codings. |
| [`06d_vertical_integration_sensitivity.R`](code/06d_vertical_integration_sensitivity.R) | Conducts an exploratory sensitivity analysis that adds vertical-integration restrictions as a supply-side policy indicator. |

### Recommended order of execution

```text
00a–00i  Clean and prepare raw policy and covariate source data
01a      Create the LCA policy analytic dataset
01b      Create provision documentation, labels, and Table 1
02a      Run the primary standard LCA
02abis   Generate Figure 2 and model-results documentation
02b      Run the multilevel LCA sensitivity analysis
02c–02h Run additional LCA sensitivity analyses
02i      Compare primary and sensitivity-model classifications
03       Merge LCA results with lagged state characteristics
04       Produce Table 2 and correlation/VIF diagnostics
05a      Run the manual three-step multinomial correlates analysis
06a–06d Run additional diagnostics and robustness checks