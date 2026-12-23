# NVSS US mortality files. Status 2 and 3 include people who died outside
# their home county or state. Preserve both and use residence in every case.
# Keep each abbreviation paired with its Census code in both join directions.
state_codes <- tigris::fips_codes %>%
  dplyr::filter(state %in% c(datasets::state.abb, "DC")) %>%
  dplyr::distinct(state_abbr = state, state_fips = state_code)
stopifnot(nrow(state_codes) == 51L, !anyDuplicated(state_codes$state_abbr),
          !anyDuplicated(state_codes$state_fips), all(grepl("^[0-9]{2}$", state_codes$state_fips)))

by_residence <- function(records) {
  stopifnot(all(c("resident.status", "state.residence", "county.residence",
                  "data.year", "ucod.icd.10") %in% names(records)))
  status <- as.character(records$resident.status)
  state <- toupper(trimws(as.character(records$state.residence)))
  county <- trimws(as.character(records$county.residence))
  if (any(!status %in% c("1", "2", "3", "4"))) {
    stop("Check the NVSS resident status field before aggregating deaths.")
  }
  domestic <- status %in% c("1", "2", "3")
  valid <- state %in% state_codes$state_abbr & grepl("^[0-9]{1,3}$", county) &
    !county %in% c("0", "00", "000", "999")
  if (any(domestic & !valid)) {
    warning("Excluding US residents with missing or invalid residence. Check the source geography fields.")
  }
  keep <- domestic & valid
  out <- records[keep, , drop = FALSE]
  out$state <- state[keep]
  out$state_fips <- state_codes$state_fips[match(out$state, state_codes$state_abbr)]
  out$county_fips <- sprintf("%03d", as.integer(county[keep]))
  out$GEOID <- paste0(out$state_fips, out$county_fips, recycle0 = TRUE)
  out$year <- as.integer(out$data.year)
  out
}

# The four-character NVSS field stores Y87.0 without the decimal.
resident_suicides <- function(mort_df) {
  code <- mort_df$ucod.icd.10
  take <- substr(code, 1, 3) %in% sprintf("X%02d", 60:84) | code %in% c("Y870", "Y87.0")
  by_residence(mort_df[take, , drop = FALSE])
}

summarise_suicides <- function(mort_df) {
  resident_suicides(mort_df) %>%
    dplyr::count(year, state, state_fips, county_fips, GEOID, name = "total_deaths")
}

# Exclude intentional poisonings already counted in the suicide outcome.
summarise_overdoses <- function(mort_df) {
  codes <- c(sprintf("X%02d", 40:44), "X85", sprintf("Y%02d", 10:14))
  mort_df %>%
    dplyr::filter(ucod.icd.10 %in% codes) %>%
    by_residence() %>%
    dplyr::count(year, GEOID, name = "overdose_deaths")
}

summarise_alcohol <- function(mort_df) {
  pattern <- "^(E244|F10|G312|G621|G721|I426|K292|K70|K852|K860|R780|X45|Y15)"
  mort_df %>%
    dplyr::filter(grepl(pattern, ucod.icd.10)) %>%
    by_residence() %>%
    dplyr::count(year, GEOID, name = "alcohol_deaths")
}
