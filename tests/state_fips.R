# Run from the repository root with Rscript --vanilla tests/state_fips.R.
# Only evaluate the lookup, aggregation and panel assignments. Sourcing a
# whole analysis would read restricted files, call APIs and fit models.
suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tidyr)
})

scripts <- c(
  "nvss_indirect_exposure_2010_2022.R",
  "robustness_check_sci_2025_nvss_indirect_exposure_2010_2022.R",
  "cohorot_analysis_and_added_covarites_pipeline.R",
  "spatial_panel_model_with_updated_covariates.R"
)

# Independent expected codes. These four states have consecutive odd county
# codes starting at 001. All have 031, but only Illinois reaches 203.
county_fixture <- function(state, prefix, last) {
  county <- seq.int(1L, last, by = 2L)
  tibble(state = state, county = county, GEOID = paste0(prefix, sprintf("%03d", county)))
}
expected <- bind_rows(
  county_fixture("ID", "16", 87L),  # Cassia 16031
  county_fixture("IL", "17", 203L), # Cook 17031
  county_fixture("IN", "18", 183L),
  county_fixture("IA", "19", 197L),
  county_fixture("AL", "01", 1L),   # Leading zero
  county_fixture("DC", "11", 1L)
) %>% mutate(total_deaths = row_number())

# Give every county a different count, so even valid-to-valid swaps fail.
records <- expected %>%
  uncount(total_deaths) %>%
  transmute(state.residence = state, county.residence = county,
            state.occurrence = "PA", county.occurrence = 3L, resident.status = 3L,
            data.year = 2020L, ucod.icd.10 = "X70", age = "1050", sex = "F")

check_script <- function(path, years) {
  message("Checking ", path)
  env <- new.env()
  env$mort_list <- list(`2020` = records, `2022` = mutate(records, data.year = 2022L))
  env$years <- years
  env$has_year_col <- FALSE
  env$ref_geoids_all <- expected$GEOID

  assignments <- c("suicide_panel_all", "exclude_geoids",
                   "firearm3", "decode_age_band", "extract_suicides",
                   "complete_suicide_panel_ref", "additional_years", "additional_panel",
                   "unmatched_county_years")
  for (expr in parse(path, encoding = "UTF-8")) {
    if (identical(expr, quote(source("R/nvss_residence.R", local = TRUE)))) eval(expr, env)
    if (is.call(expr) && identical(expr[[1L]], quote(`<-`)) &&
        is.symbol(expr[[2L]]) && as.character(expr[[2L]]) %in% assignments) {
      eval(expr, env)
    }
  }

  codes <- env$state_codes
  stopifnot(nrow(codes) == 51L, setequal(codes$state_abbr, c(state.abb, "DC")),
            !anyDuplicated(codes$state_fips), all(grepl("^[0-9]{2}$", codes$state_fips)))
  observed <- filter(env$suicide_panel_all, year == 2020L)
  stopifnot(setequal(observed$GEOID, expected$GEOID))
  if (grepl("cohorot", path)) {
    stopifnot(identical(env$extract_suicides(records)$GEOID,
                        rep(expected$GEOID, expected$total_deaths)))
  }

  # Check both reference joins and reverse state labels. Only 2021, which
  # has no synthetic deaths, should be filled with zeros.
  for (yr in 2020:2022) {
    panel <- filter(env$complete_suicide_panel_ref, year == yr)
    i <- match(expected$GEOID, panel$GEOID)
    counts <- if (yr == 2021L) rep(0L, nrow(expected)) else expected$total_deaths
    stopifnot(nrow(panel) == nrow(expected), !anyNA(i),
              all(panel$state[i] == expected$state),
              all(panel$total_deaths[i] == counts))
  }
  stopifnot(identical(nrow(env$unmatched_county_years), 0L))
}

for (path in scripts) {
  check_script(path, 2020L)        # Extend the reference with 2021-2022.
  check_script(path, 2020:2022)    # Do not double count existing rows.
}
source("R/nvss_residence.R")
cases <- tibble(
  resident.status = c(1, 2, 3, 4), state.residence = c("IL", "IL", "IL", "ZZ"),
  county.residence = c("031", "089", "203", "000"),
  state.occurrence = c("IL", "IL", "IN", "IL"), county.occurrence = "031",
  data.year = 2020L, ucod.icd.10 = c("X70", "X72", "Y870", "X71")
)
ids <- c("17031", "17089", "17203")
stopifnot(identical(resident_suicides(cases)$GEOID, ids),
          identical(summarise_overdoses(mutate(cases, ucod.icd.10 = "X40"))$GEOID, ids),
          identical(summarise_alcohol(mutate(cases, ucod.icd.10 = "K70"))$GEOID, ids),
          nrow(resident_suicides(filter(cases, resident.status == 4))) == 0L)
bad <- mutate(cases, county.residence = NA_character_)
stopifnot(nrow(suppressWarnings(resident_suicides(bad))) == 0L)
message("All state and county FIPS checks passed.")
