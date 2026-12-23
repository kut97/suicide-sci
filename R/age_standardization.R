# Census P25-1130, 2000 US standard population, combining <1 and 1-4.
# https://seer.cancer.gov/stdpopulations/stdpop.19ages.html
us2000 <- c(
  "0-4" = 3794901 + 15191619, "5-9" = 19919840, "10-14" = 20056779,
  "15-19" = 19819518, "20-24" = 18257225, "25-29" = 17722067,
  "30-34" = 19511370, "35-39" = 22179956, "40-44" = 22479229,
  "45-49" = 19805793, "50-54" = 17224359, "55-59" = 13307234,
  "60-64" = 10654272, "65-69" = 9409940, "70-74" = 8725574,
  "75-79" = 7414559, "80-84" = 4900234, "85+" = 4259173
)
stopifnot(sum(us2000) == 274633642)

# NVSS age recode 27: 01-06 are under five, 23-26 are 85+, 27 unknown.
nvss_age_group <- function(code) {
  labels <- names(us2000)[c(rep(1L, 6L), 2:17, rep(18L, 4L))]
  labels[match(as.integer(code), 1:26)]
}

population_age_group <- function(label) {
  age <- gsub("[\u2013\u2014]", "-", trimws(as.character(label)))
  age <- sub(" years?$", "", age)
  age <- gsub(" ", "", age, fixed = TRUE)
  age[age %in% c("<1", "1-4", "Under1")] <- "0-4"
  age[age %in% c("85yearsandover", "85andover")] <- "85+"
  age
}

age_adjust_panel <- function(main, pop_raw) {
  panel <- main$panel
  keys <- c("GEOID", "year")
  stopifnot(!anyDuplicated(panel[keys]), all(is.finite(panel$ACS_TOT_POP_WT)),
            all(panel$ACS_TOT_POP_WT > 0))
  # Reconcile before excluding unknown ages. No record may migrate across
  # counties when switching from crude to age-specific numerators.
  deaths <- semi_join(main$by_age, panel, by = keys)
  counts <- deaths %>% group_by(GEOID, year) %>%
    summarise(n_events = sum(deaths), .groups = "drop")
  audit <- left_join(panel, counts, by = keys)
  stopifnot(all(audit$total_deaths == coalesce(audit$n_events, 0L)))
  deaths <- deaths %>% mutate(age_group = nvss_age_group(age.recode.27))
  if (anyNA(deaths$age_group)) message("Excluding unknown ages from direct standardization.")
  deaths <- deaths %>% filter(!is.na(age_group)) %>%
    group_by(GEOID, year, age_group) %>%
    summarise(events = sum(deaths), .groups = "drop")

  pop <- pop_raw %>%
    transmute(GEOID = sprintf("%05d", as.integer(GEOID)), year = as.integer(year),
              age_group = population_age_group(Age.Group.Code), Population) %>%
    semi_join(panel, by = keys) %>% filter(age_group %in% names(us2000)) %>%
    group_by(GEOID, year, age_group) %>%
    summarise(pop = sum(Population), .groups = "drop")
  if (nrow(pop) != length(us2000) * nrow(panel) ||
      any(!is.finite(pop$pop)) || any(pop$pop < 0)) {
    stop("Check the CDC population file. Each county-year needs all 18 age groups.")
  }
  cells <- pop %>% left_join(deaths, by = c(keys, "age_group")) %>%
    mutate(events = coalesce(events, 0L), share = unname(us2000[age_group]) / sum(us2000))
  if (any(cells$pop == 0 & cells$events > 0)) {
    stop("A resident death has a zero age-specific population denominator.")
  }
  rates <- cells %>% group_by(GEOID, year) %>%
    summarise(age_adjusted_rate_per_100k =
                1e5 * sum(share * if_else(pop > 0, events / pop, 0)), .groups = "drop")
  panel <- left_join(panel, rates, by = keys)
  # Recompute mortality exposures with the exact main-analysis matrices.
  # Keep annual ACS observation weights, covariates and ERPO exposures fixed.
  for (yr in unique(panel$year)) {
    rows <- which(panel$year == yr)
    idx <- rows[match(main$ids, panel$GEOID[rows])]
    stopifnot(length(idx) == length(rows), !anyNA(idx), !anyDuplicated(idx))
    y <- panel$age_adjusted_rate_per_100k[idx]
    panel$s_minus_i[idx] <- as.numeric(main$W %*% y)
    panel$d_minus_i[idx] <- as.numeric(main$A %*% y)
  }
  mutate(panel, s_minus_i_z = as.numeric(scale(s_minus_i)),
         d_minus_i_z = as.numeric(scale(d_minus_i)))
}
