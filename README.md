# Socio-Spatial Patterns of Suicide Mortality and Social Network Exposure (2010–2022)

## 1. Data Description
This repository integrates multiple county-level datasets:

- **Mortality Data:**  
  The 2010-2022 NVSS analyses assign suicide deaths (underlying cause X60-X84 or Y87.0) to the deceased's county of residence. Rates are per 100,000 residents.

- **Social Connectedness:**  
  Meta’s *Social Connectedness Index (SCI)*, quantifying relative probabilities of Facebook friendship ties between counties.

- **Sociodemographic and Economic Covariates:**  
  - Agency for Healthcare Research and Quality (AHRQ) community-level indicators (2010–2020).  
  - American Community Survey (ACS) 5-year estimates for years not covered by AHRQ.  
  - Variables include: population density, age distribution, racial/ethnic composition, median household income, unemployment rate, educational attainment, and limited English proficiency.

---

## 2. Hypotheses
- **H1:** A one–standard deviation (1-SD) increase in the SCI-weighted average suicide mortality rate in socially connected counties is positively associated with suicide mortality in the focal county, controlling for spatial exposure.  
- **H2:** A one–standard deviation (1-SD) increase in *ERPO (Extreme Risk Protection Order)* social exposure is negatively associated with suicide mortality in the focal county.

---

## 3. Metric Construction

### Social Proximity to Suicide Deaths
The SCI-weighted average suicide mortality rate in counties socially connected to county *i* at time *t* is:

```
s_{-it} = Σ_{j ≠ i} w_{ij} y_{jt}
```
where the weights are:
```
w_{ij} = [n_j × SCI_{ij}] / Σ_{k ≠ i} [n_k × SCI_{ik}]
```

- `y_{jt}`: suicide mortality rate in county *j* at time *t*
- `n_j`: mean population of county *j* across study years
- `SCI_{ij}`: Social Connectedness Index between counties *i* and *j*

---
  

### Spatial Proximity to Suicide Deaths
The spatially weighted average suicide mortality rate in counties geographically close to county *i* at time *t* is:

```
d_{-it} = Σ_{j ≠ i} a_{ij} y_{jt}
```
where the weights are:
```
a_{ij} = [1/d_{ij}] / Σ_{k ≠ i} [1/d_{ik}]
```

- `y_{jt}`: suicide mortality rate in county *j* at time *t*
- `d_{ij}`: great-circle distance between centroids of counties *i* and *j*

### ERPO Social Exposure

The ERPO Social Exposure for county *i* at time *t* is:

```
ERPO_Social_Exposure_{it} = Σ_{s(i) ≠ s(j)} 1[ERPO in state s(j)]_t × [SCI_{ij} / Σ_h SCI_{ih}]
```

where:
- `1[ERPO in state s(j)]_t`: indicator if state *j* has an ERPO law at time *t*
- `SCI_{ij}`: Social Connectedness Index between counties *i* and *j*
- The sum is over all counties *j* in a different state than *i*

---

### ERPO Spatial Exposure

The ERPO Spatial Exposure for county *i* at time *t* is:

```
ERPO_Spatial_Exposure_{it} = Σ_{s(i) ≠ s(j)} 1[ERPO in state s(j)]_t × [1/d_{ij} / Σ_{k ≠ i} (1/d_{ik})]
```

where:
- `d_{ij}`: great-circle distance between centroids of counties *i* and *j*
- The sum is over all counties *j* in a different state than *i*

---

## 4. Regression Specifications

### Equation (3): Social and Spatial Influence

The regression model for social and spatial influence is:

```
y_{it} = ζ₁ s_{-it} + ζ₂ d_{-it} + ζ₃ᵗ X_{it} + μ_i + φ_t + ε_{it}
```

where:
- `y_{it}`: suicide mortality in county *i*, year *t*
- `s_{-it}`: SCI-weighted average suicide mortality rate in socially connected counties
- `d_{-it}`: spatially weighted average suicide mortality rate in geographically close counties
- `X_{it}`: time-varying covariates
- `μ_i`: county fixed effects
- `φ_t`: year fixed effects
- `ε_{it}`: error term

---

### Equation (8): ERPO Social and Spatial Exposure

The regression model for ERPO social and spatial exposure is:

```
y_{it} = θ₁ ERPO_Social_Exposure_{it} + θ₂ ERPO_Spatial_Exposure_{it} + θ₃ᵗ X_{it} + φ_i + γ_{st} + ε_{it}
```

where:
- `ERPO_Social_Exposure_{it}`: ERPO social exposure for county *i* at time *t*
- `ERPO_Spatial_Exposure_{it}`: ERPO spatial exposure for county *i* at time *t*
- `X_{it}`: time-varying covariates
- `φ_i`: county fixed effects
- `γ_{st}`: state-by-year fixed effects
- `ε_{it}`: error term

---

## 5. Geography, weighting and inference

`R/nvss_residence.R` uses residence state and county for suicides and for NVSS overdose and alcohol mortality controls. It keeps US residents in the 50 states and DC, including people who died outside their home county or state (resident status 1, 2 or 3). It excludes foreign residents and warns about unusable domestic residence codes. Review these warnings and `unmatched_county_years` before interpreting any estimates. There is no fallback to place of death.

| Analysis | Weight for each county-year | Standard errors |
| --- | --- | --- |
| Main, alternative SCI and age-adjusted fixed-effects regressions | Annual ACS population (`ACS_TOT_POP_WT`) | Clustered by state |
| Subgroup regressions | Corresponding subgroup population | Clustered by state |
| Matched fixed-effects comparisons | Annual ACS population and equal weights, separately | Clustered by state |
| Spatial-error comparisons | Annual ACS population and equal weights, separately | Model-based |

The SCI and distance matrices determine exposures. A separate row-standardized nearest-neighbor matrix determines the spatial error process. For each of 5, 6, 8 and 10 neighbors, `R/weighted_sem.R` fits a Gaussian spatial-error model with county and year fixed effects. The filtered innovations have variance inversely proportional to the observation weight. The two profile likelihood fits use the same balanced sample and controls as the matched regressions. Both use likelihood-based standard errors. The original unweighted `splm::spml` within estimator is a separate sensitivity check. The significance threshold is 0.05.

## 6. Regenerating the 2010-2022 analysis

Run from the repository root in the approved data environment after configuring local file paths. Rebuild the panels, exposures, regressions, tables and figures from the original inputs. Earlier outputs may use different geography or weights.

1. Run `nvss_indirect_exposure_2010_2022.R` for the main estimates. Keep `main_residence` in memory for the next step.
2. In that session run `populaiton_estimate_by_age_group_2010_2022.R` to build `pop_all`, then `sensitivity_analysis_with_age_adjusted_suicide_rates.R`. A fresh session runs the main script first and reads a prepared `age_group_population.csv` if `pop_all` is absent. The script reconciles resident counts before excluding unknown ages, uses CDC age-specific denominators and the [2000 US standard population](https://seer.cancer.gov/stdpopulations/stdpop.19ages.html) in 18 bands, and recomputes both mortality exposures using the main matrices. Resolve missing denominators before fitting the models.
3. In clean sessions, rerun `cohorot_analysis_and_added_covarites_pipeline.R`, `robustness_check_sci_2025_nvss_indirect_exposure_2010_2022.R` and `spatial_panel_model_with_updated_covariates.R`. For the spatial comparison, check the matched sample size and the model and weighting columns in the coefficient files.

Run the synthetic checks without mortality files using R with dplyr, tidyr, purrr, tigris, Matrix and spdep installed.

```sh
Rscript --vanilla tests/state_fips.R
Rscript --vanilla tests/age_standardization.R
Rscript --vanilla tests/model_consistency.R
Rscript --vanilla tests/weighted_sem.R
```
