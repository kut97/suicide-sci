# Run from the repository root after the main analysis. A fresh R session
# builds the same residence panel first. No cached crude-outcome CSV is read.
if (!exists("main_residence") || is.null(main_residence)) {
  source("nvss_indirect_exposure_2010_2022.R", local = TRUE)
}
source("R/age_standardization.R", local = TRUE)

# Prefer the freshly prepared age denominators when running in one session.
pop_raw <- if (exists("pop_all", inherits = FALSE)) {
  pop_all
} else {
  read_csv("C:/Users/kusha/Downloads/age_group_population.csv",
           col_types = cols(GEOID = col_character(), Age.Group.Code = col_character(),
                            year = col_integer(), Population = col_double()))
}

my_data_with_spatial_g <- age_adjust_panel(main_residence, pop_raw)

### estimating the effects  ###
did_no_spill <- felm(
  age_adjusted_rate_per_100k ~ D_it+ population_density +
    prop_black + prop_asian + prop_other + prop_hispanic +     
    ACS_MEDIAN_HH_INC + 
    ACS_PCT_ENGL_NOT_WELL + 
    ACS_PCT_UNEMPLOY + ACS_PCT_LT_HS + political_affiliation
  + covid_deaths_per_100k + overdose_deaths_per_100k + alcohol_deaths_per_100k
  + poor_mental_health_days
  + fa_waiting_period + fa_cap + fa_min_age_21
  | GEOID + year        # Fixed Effects
  | 0                    # No instrumental variables
  | state,               # Cluster by state
  data =my_data_with_spatial_g,
  weights = my_data_with_spatial_g$ACS_TOT_POP_WT
)
summary(did_no_spill)

### spatial spillover

did_spill_spatial <- felm(
  age_adjusted_rate_per_100k ~ InvDist_exposure+
    population_density + 
    prop_black + prop_asian + prop_other + prop_hispanic +     
    ACS_MEDIAN_HH_INC + 
    ACS_PCT_ENGL_NOT_WELL + 
    ACS_PCT_UNEMPLOY + ACS_PCT_LT_HS + political_affiliation
  + covid_deaths_per_100k + overdose_deaths_per_100k + alcohol_deaths_per_100k
  + poor_mental_health_days
  | GEOID + state_year | 0 | state, 
  data = my_data_with_spatial_g,
  weights = my_data_with_spatial_g$ACS_TOT_POP_WT
)

summary(did_spill_spatial)

### social spillover ###
did_spill_social <- felm(
  age_adjusted_rate_per_100k ~  ERPO_exposure +
    population_density + 
    prop_black + prop_asian + prop_other + prop_hispanic +     
    ACS_MEDIAN_HH_INC + 
    ACS_PCT_ENGL_NOT_WELL + 
    ACS_PCT_UNEMPLOY + ACS_PCT_LT_HS + political_affiliation
  + covid_deaths_per_100k + overdose_deaths_per_100k + alcohol_deaths_per_100k
  + poor_mental_health_days
  | GEOID + state_year | 0 | state, 
  data = my_data_with_spatial_g,
  weights = my_data_with_spatial_g$ACS_TOT_POP_WT
)

summary(did_spill_social)

### social-spatial exposure ###
did_spill_social_spatial <- felm(
  age_adjusted_rate_per_100k~ ERPO_exposure +  InvDist_exposure + population_density +
    prop_black + prop_asian + prop_other + prop_hispanic +     
    ACS_MEDIAN_HH_INC + 
    ACS_PCT_ENGL_NOT_WELL + 
    ACS_PCT_UNEMPLOY + ACS_PCT_LT_HS + political_affiliation
  + covid_deaths_per_100k + overdose_deaths_per_100k + alcohol_deaths_per_100k
  + poor_mental_health_days
  | GEOID + state_year | 0 |state ,
  data = my_data_with_spatial_g,
  weights = my_data_with_spatial_g$ACS_TOT_POP_WT
)

summary(did_spill_social_spatial)

### creating plots ### 
ci_df <- bind_rows(
  tidy(did_spill_social,            conf.int = TRUE) |> mutate(model = "indirect social network exposure"),
  tidy(did_spill_social_spatial, conf.int = TRUE) |> mutate(model = "indirect social network exposure (controls for Spatial Exposure)")
) |>
  filter(term == "ERPO_exposure")

ggplot(ci_df,
       aes(x = estimate,
           y = factor(model, levels = c(
             "indirect social network exposure",
             "indirect social network exposure (controls for Spatial Exposure)"
           )),
           colour = model)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.6) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0, linewidth = 0.9) +
  geom_point(size = 3) +
  scale_colour_manual(values = c(
    "indirect social network exposure" = "red",
    "indirect social network exposure (controls for Spatial Exposure)" = "blue"
  ), guide = "none") +
  scale_y_discrete(labels = c(
    "indirect social network exposure" = "indirect social network exposure",
    "indirect social network exposure (controls for Spatial Exposure)" =
      "indirect social network exposure\n(controls for Spatial Exposure)"
  ))  +
  labs(x = "Change in focal-county age-adjusted suicide mortality (per 100,000)\nfor a one-SD increase in ERPO social exposure", y = NULL) +
  theme_classic(base_size = 12) +
  theme(
    panel.grid.major.y = element_line(colour = "grey85"),
    axis.ticks.y      = element_blank()
  )

### getting the stargrazer table -- UPDATED covariate.labels ###
stargazer(
  did_no_spill, 
  did_spill_social, 
  did_spill_social_spatial,
  type = "latex",
  title = "Effect of Policy Exposure on Death Rates",
  column.labels = c("Direct Effect", "Indirect Social Network Exposure", "Robust Indirect Social Network Exposure"),
  dep.var.labels = "Deaths per 100K",
  covariate.labels = c(
    "ERPO",
    "ERPO Social Exposure",
    "ERPO Spatial Exposure",
    "Population density",
    "Percent Black",
    "Percent Asian",
    "Percent Other",
    "Percent Hispanic",
    "Median household income ",
    "Percent with limited English proficiency",
    "Percent unemployed",
    "Percent with less than high school education",
    "Political Affiliation",
    "COVID-19 deaths per 100k",
    "Drug-overdose deaths per 100k",
    "Alcohol-related deaths per 100k",
    "Poor mental health days",
    "Firearm: waiting period",
    "Firearm: child-access prevention",
    "Firearm: minimum purchase age 21"
  ),
  keep.stat = c("n", "rsq", "adj.rsq", "f"),
  no.space = TRUE,
  omit.stat = "ser",
  omit.table.layout = "n",
  column.sep.width = "1pt",
  out = "age_adjusted_erpo.tex"
)

## two-way fixed effect for social and spatial proximity -- UPDATED covariates
proximity <- felm(
  age_adjusted_rate_per_100k ~ s_minus_i_z +
    population_density +
    prop_black + prop_asian + prop_other + prop_hispanic +     
    ACS_MEDIAN_HH_INC + 
    ACS_PCT_ENGL_NOT_WELL + 
    ACS_PCT_UNEMPLOY + ACS_PCT_LT_HS 
  + covid_deaths_per_100k + overdose_deaths_per_100k + alcohol_deaths_per_100k
  + poor_mental_health_days
  + fa_waiting_period + fa_cap + fa_min_age_21
  | GEOID + year | 0 | state, 
  data = my_data_with_spatial_g,
  weights = my_data_with_spatial_g$ACS_TOT_POP_WT
)

summary(proximity)

socio_spatial_proximity <-  felm(
  age_adjusted_rate_per_100k ~ s_minus_i_z + d_minus_i_z+
    population_density +
    prop_black + prop_asian + prop_other + prop_hispanic +     
    ACS_MEDIAN_HH_INC + 
    ACS_PCT_ENGL_NOT_WELL + 
    ACS_PCT_UNEMPLOY + ACS_PCT_LT_HS 
  + covid_deaths_per_100k + overdose_deaths_per_100k + alcohol_deaths_per_100k
  + poor_mental_health_days
  + fa_waiting_period + fa_cap + fa_min_age_21
  | GEOID + year | 0 | state, 
  data = my_data_with_spatial_g,
  weights = my_data_with_spatial_g$ACS_TOT_POP_WT
)

summary(socio_spatial_proximity)

## 1 ▸ Extract 95% CIs for the two peer-exposure terms
ci_df <- bind_rows(
  tidy(proximity,            conf.int = TRUE) |> mutate(model = "social"),
  tidy(socio_spatial_proximity, conf.int = TRUE) |> mutate(model = "socio-spatial")
) |>
  filter(term == "s_minus_i_z")

ggplot(ci_df,
       aes(x = estimate,
           y = factor(model, levels = c("socio-spatial", "social")),
           colour = model)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.6) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0, linewidth = 0.9) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("social" = "red",
                                 "socio-spatial" = "blue"),
                      guide = "none") +
  scale_y_discrete(labels = c("socio-spatial" = "Model 2",
                              "social"         = "Model 1")) +
  labs(
    x = "Change in focal-county age-adjusted suicide mortality (per 100,000)\nfor a one-SD increase in socially proximal counties suicide rate",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x  = element_text(size = 13),
    axis.title.x = element_text(size = 13),
    axis.text.y  = element_text(size = 13)
  )

### creating the table for reression results relating to proximity -- UPDATED covariate.labels ###
stargazer(
  proximity,
  socio_spatial_proximity,
  type = "latex",
  title = paste0(
    "Two-way fixed effect estimates of socio-spatial influence on \\textit{age-adjusted} suicide mortality. ",
    "Column~(1) presents estimates from a model regressing county-level age-adjusted suicide mortality ($\\tilde{y}_{it}$) ",
    "on standardized deaths in socially connected counties ($\\tilde{s}_{-it}$). Column~(2) additionally controls for ",
    "standardized deaths in spatial proximity ($\\tilde{d}_{-it}$) to isolate social influence from geographic proximity. ",
    "Both models include county and year fixed effects and control for population density, racial composition (percentages Asian, Black, and Other races), ",
    "ethnicity (percentage Hispanic), median household income, percentage with limited English proficiency, unemployment rate, ",
    "and percentage with less than a high school education. Age distribution variables are excluded, as the dependent variable ",
    "is already adjusted for population structure. Standard errors are clustered at the state level."
  ),
  column.labels = c("Social Proximity Only", "Socio-Spatial Proximity"),
  dep.var.labels = "Age-adjusted deaths per 100K",
  covariate.labels = c(
    "$\\tilde{s}_{-it}$",
    "$\\tilde{d}_{-it}$",
    "Population Density",
    "Percent Black",
    "Percent Asian",
    "Percent Other",
    "Percent Hispanic",
    "Median Household Income",
    "Percent of population who do not speak English that well",
    "Percent unemployed",
    "Percent with less than high school education",
    "COVID-19 deaths per 100k",
    "Drug-overdose deaths per 100k",
    "Alcohol-related deaths per 100k",
    "Poor mental health days",
    "Firearm: waiting period",
    "Firearm: child-access prevention",
    "Firearm: minimum purchase age 21"
  ),
  keep.stat = c("n", "rsq", "adj.rsq", "f"),
  no.space = TRUE,
  omit.stat = "ser",
  omit.table.layout = "n",
  column.sep.width = "1pt",
  out = "sensitivity_socio_spatial_table.tex"
)


## robustness check with age_adjusted mortality including social proximity -- UPDATED covariates
did_spill_social_spatial_robustness_age_adjusted <- felm(
  age_adjusted_rate_per_100k~  ERPO_exposure +  InvDist_exposure + s_minus_i_z + population_density +
    prop_black + prop_asian + prop_other + prop_hispanic +     
    ACS_MEDIAN_HH_INC + 
    ACS_PCT_ENGL_NOT_WELL + 
    ACS_PCT_UNEMPLOY + ACS_PCT_LT_HS + political_affiliation
  + covid_deaths_per_100k + overdose_deaths_per_100k + alcohol_deaths_per_100k
  + poor_mental_health_days
  | GEOID + state_year | 0 |state ,
  data = my_data_with_spatial_g,
  weights = my_data_with_spatial_g$ACS_TOT_POP_WT
)

summary(did_spill_social_spatial_robustness_age_adjusted)


# Use the crude estimate from the same residence-based run.
### creating confidence interval plot ###
ci_df_robust <-
  bind_rows(
    tidy(did_spill_social_spatial_robustness_age_adjusted, conf.int = TRUE) |>
      mutate(spec = "age-adjusted"),
    main_residence$crude_erpo |>
      mutate(spec = "without age-adjustment")
  ) |>
  filter(term == "ERPO_exposure") |>
  mutate(
    spec = factor(spec,
                  levels = c("age-adjusted", "without age-adjustment"))
  )

ggplot(ci_df_robust,
       aes(x = estimate,
           y = spec,
           colour = spec)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 0.6) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0, linewidth = 0.9) +
  geom_point(size = 3) +
  scale_colour_manual(values = c("age-adjusted" = "blue",
                                 "without age-adjustment" = "red"),
                      guide = "none") +
  labs(
    x = "Change in suicide mortality (per 100,000)\nfor a one-SD increase in ERPO social exposure",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    axis.text.x  = element_text(size = 13),
    axis.title.x = element_text(size = 13),
    axis.text.y  = element_text(size = 13)
  )

stargazer(
  did_spill_social_spatial_robustness_age_adjusted,
  type = "latex",
  title = "Effect of Policy Exposure on Death Rates",
  column.labels = "Robustness Check controlling for $s_{-it}$",
  dep.var.labels = "Deaths per 100K",
  covariate.labels = c(
    "ERPO Social Exposure",
    "ERPO Spatial Exposure",
    "Deaths in social proximity $\\tilde{s}_{-it}$",
    "Population density",
    "Percent Black",
    "Percent Asian",
    "Percent Other",
    "Percent Hispanic",
    "Median household income ",
    "Percent with limited English proficiency",
    "Percent unemployed",
    "Percent with less than high school education",
    "Political Affiliation",
    "COVID-19 deaths per 100k",
    "Drug-overdose deaths per 100k",
    "Alcohol-related deaths per 100k",
    "Poor mental health days"
  ),
  keep.stat = c("n", "rsq", "adj.rsq", "f"),
  no.space = TRUE,
  omit.stat = "ser",
  omit.table.layout = "n",
  column.sep.width = "1pt",
  out = "age_adjusted_erpo_with_proximity.tex"
)
