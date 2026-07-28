library(lfe)
library(tidyverse)
library(igraph)
library(zipcodeR)
library(tidyverse)
library(tigris) # for fips_codes data
library(rvest) #for web scrapping
library(zipcodeR) #for ZIP codes
library(fuzzyjoin)
library(tidycensus)
library(geodist)
library(haven)
library(scales)
library(tidycensus)
library(tigris)### for lat and lng
library(sf)### for lat and lng 
library(readxl)
library(spdep)
library(lmtest)
library(sandwich)
library(did)
library(DRDID)
library(lubridate)
library(zoo)
library(SDPDmod)
library(readr)
library(stargazer)
library(modelsummary)
library(broom)      
library(dplyr)      
library(ggplot2)    
library(data.table)
library(dplyr)
library(viridis)
library(fixest)


read_us_mortality_data <- function(file_path) {
  positions <- list(
    resident.status         = c(20, 20),
    state.occurrence        = c(21, 22),
    county.occurrence       = c(23, 25),
    state.residence         = c(29, 30),
    county.residence        = c(35, 37),
    education.1989          = c(61, 62),
    education.2003          = c(63, 63),
    education.flag          = c(64, 64),
    `month.of-death`        = c(65, 66),
    sex                     = c(69, 69),
    age                     = c(70, 73),
    age.flag                = c(74, 74),
    age.recode.52           = c(75, 76),
    age.recode.27           = c(77, 78),
    age.recode.12           = c(79, 80),
    age.recode.22           = c(81, 82),
    place.of.death          = c(83, 83),
    marital.status          = c(84, 84),
    `day.of-week.of-death`  = c(85, 85),
    data.year               = c(102, 105),
    injury.at.work          = c(106, 106),
    `manner.of-death`       = c(107, 107),
    `method.of-disposition` = c(108, 108),
    autopsy                 = c(109, 109),
    `activity.code`         = c(144, 144),
    `place.of.injury`       = c(145, 145),
    `ucod.icd.10`           = c(146, 149),
    `ucod.recode.358`       = c(150, 152),
    `ucod.recode.113`       = c(154, 156),
    `ucod.recode.130`       = c(157, 159),
    `ucod.recode.39`        = c(160, 161),
    entity.n                = c(163, 164),
    entity.1                = c(165, 171),
    entity.2                = c(172, 178),
    entity.3                = c(179, 185),
    entity.4                = c(186, 192),
    entity.5                = c(193, 199),
    entity.6                = c(200, 206),
    entity.7                = c(207, 213),
    entity.8                = c(214, 220),
    entity.9                = c(221, 227),
    entity.10               = c(228, 234),
    entity.11               = c(235, 241),
    entity.12               = c(242, 248),
    entity.13               = c(249, 255),
    entity.14               = c(256, 262),
    entity.15               = c(263, 269),
    entity.16               = c(270, 276),
    entity.17               = c(277, 283),
    entity.18               = c(284, 290),
    entity.19               = c(291, 297),
    entity.20               = c(298, 304),
    record.n                = c(341, 342),
    record.1                = c(344, 348),
    record.2                = c(349, 353),
    record.3                = c(354, 358),
    record.4                = c(359, 363),
    record.5                = c(364, 368),
    record.6                = c(369, 373),
    record.7                = c(374, 378),
    record.8                = c(379, 383),
    record.9                = c(384, 388),
    record.10               = c(389, 393),
    record.11               = c(394, 398),
    record.12               = c(399, 403),
    record.13               = c(404, 408),
    record.14               = c(409, 413),
    record.15               = c(414, 418),
    record.16               = c(419, 423),
    record.17               = c(424, 428),
    record.18               = c(429, 433),
    record.19               = c(434, 438),
    record.20               = c(439, 443),
    race                    = c(445, 446),
    race.flag.bridged       = c(447, 447),
    race.flag.imputation    = c(448, 448),
    race.recode.3           = c(449, 449),
    race.recode.5           = c(450, 450),
    hispanic                = c(484, 486),
    hispanic.recode         = c(488, 488),
    race.recode.40          = c(489, 490),
    `occupation.4`          = c(806, 809),
    `occupation.2`          = c(810, 811),
    `industry.4`            = c(812, 815),
    `industry.2`            = c(816, 817)
  )
  
  ss <- vapply(positions, function(x) as.integer(x[1]), integer(1))
  ee <- vapply(positions, function(x) as.integer(x[2]), integer(1))
  nn <- names(positions)
  
  readr::read_fwf(
    file = file_path,
    col_positions = readr::fwf_positions(start = ss, end = ee, col_names = nn)
  )
}

mort_2010 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2010.USPSAllCnty/MULT2010.USAllCnty.txt")
mort_2011 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2011.USPSAllCnty/MULT2011.USAllCnty.txt")
mort_2012 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2012.USPSAllCnty/MULT2012.USAllCnty.txt")
mort_2013 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2013.USPSAllCnty/MULT2013.USAllCnty.txt")
mort_2014 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2014.USPSAllCnty/MULT2014.USAllCnty.txt")
mort_2015 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2015.USPSAllCnty/MULT2015.USAllCnty.txt")
mort_2016 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2016.USPSAllCnty/MULT2016.USAllCnty.txt")
mort_2017 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2017.USPSAllCnty/MULT2017.USAllCnty.txt")
mort_2018  <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2018.USPSAllCnty/Mort2018US.AllCnty.txt")
mort_2019 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2019.USPSAllCnty/MULT2019US.AllCnty.txt")
mort_2020 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2020.AllCnty/MULT2020.USAllCnty.txt")
mort_2021 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2021.AllCnty/MULT2021US.AllCnty.txt")
mort_2022 <- read_us_mortality_data("C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/m_files/MULT2022_AllCnty/MULT2022US.AllCnty.txt")


suicide_codes <- c(sprintf("X%02d", 60:84), "Y87.0")

mort_list <- list(
  `2010` = mort_2010, `2011` = mort_2011, `2012` = mort_2012,
  `2013` = mort_2013, `2014` = mort_2014, `2015` = mort_2015,
  `2016` = mort_2016, `2017` = mort_2017, `2018` = mort_2018,
  `2019` = mort_2019, `2020` = mort_2020, `2021` = mort_2021,
  `2022` = mort_2022
)
# ================== Suicide UCOD codes ==================
suicide_codes <- c(sprintf("X%02d", 60:84), "Y87.0")

# ================== Age Recode 27 -> label ==================
map_age27_label <- function(a27) dplyr::case_when(
  a27 ==  1L ~ "Under 1 month",
  a27 ==  2L ~ "1–11 months",
  a27 ==  3L ~ "1 year",
  a27 ==  4L ~ "2 years",
  a27 ==  5L ~ "3 years",
  a27 ==  6L ~ "4 years",
  a27 ==  7L ~ "5–9 years",
  a27 ==  8L ~ "10–14 years",
  a27 ==  9L ~ "15–19 years",
  a27 == 10L ~ "20–24 years",
  a27 == 11L ~ "25–29 years",
  a27 == 12L ~ "30–34 years",
  a27 == 13L ~ "35–39 years",
  a27 == 14L ~ "40–44 years",
  a27 == 15L ~ "45–49 years",
  a27 == 16L ~ "50–54 years",
  a27 == 17L ~ "55–59 years",
  a27 == 18L ~ "60–64 years",
  a27 == 19L ~ "65–69 years",
  a27 == 20L ~ "70–74 years",
  a27 == 21L ~ "75–79 years",
  a27 == 22L ~ "80–84 years",
  a27 == 23L ~ "85–89 years",
  a27 == 24L ~ "90–94 years",
  a27 == 25L ~ "95–99 years",
  a27 == 26L ~ "100+ years",
  a27 == 27L ~ "Age not stated",
  TRUE       ~ NA_character_
)

age27_levels <- c(
  "Under 1 month","1–11 months","1 year","2 years","3 years","4 years",
  "5–9 years","10–14 years","15–19 years","20–24 years","25–29 years","30–34 years",
  "35–39 years","40–44 years","45–49 years","50–54 years","55–59 years","60–64 years",
  "65–69 years","70–74 years","75–79 years","80–84 years","85–89 years","90–94 years",
  "95–99 years","100+ years","Age not stated"
)

# ================== One-to-one state FIPS map (no joins) ==================
state_fips_lookup <- c(
  AL="01", AK="02", AZ="04", AR="05", CA="06", CO="08", CT="09", DE="10", FL="12", GA="13",
  HI="15", ID="16", IL="17", IN="18", IA="19", KS="20", KY="21", LA="22", ME="23", MD="24",
  MA="25", MI="26", MN="27", MS="28", MO="29", MT="30", NE="31", NV="32", NH="33", NJ="34",
  NM="35", NY="36", NC="37", ND="38", OH="39", OK="40", OR="41", PA="42", RI="44", SC="45",
  SD="46", TN="47", TX="48", UT="49", VT="50", VA="51", WA="53", WV="54", WI="55", WY="56",
  DC="11", PR="72", GU="66", VI="78", AS="60", MP="69"
)

# ================== GEOID builder (vectorized, no recycling) ==================
build_geoid <- function(state_abbr, county_code) {
  s <- toupper(str_trim(as.character(state_abbr)))
  c <- str_trim(as.character(county_code))
  
  county_fips <- if_else(str_detect(c, "^[0-9]+$"),
                         str_pad(c, width = 3, pad = "0"),
                         NA_character_)
  state_fips  <- unname(state_fips_lookup[s])  # NA if unknown abbr
  
  tibble::tibble(
    state_abbr = s,
    state_fips = state_fips,
    county_fips = county_fips
  ) %>%
    mutate(
      GEOID = if_else(!is.na(state_fips) & !is.na(county_fips) & county_fips != "000",
                      paste0(state_fips, county_fips),
                      NA_character_),
      geoid_issue = case_when(
        is.na(state_fips)        ~ "bad_state_abbr",
        is.na(county_fips)       ~ "non_numeric_county",
        county_fips == "000"     ~ "unknown_county",
        TRUE                     ~ NA_character_
      )
    )
}

# ================== Summarizer: year × GEOID × Age27 label ==================
summarise_suicides_by_age27_label <- function(mort_df, drop_not_stated = TRUE) {
  core <- mort_df %>%
    filter(ucod.icd.10 %in% suicide_codes) %>%
    transmute(
      year      = suppressWarnings(as.integer(data.year)),
      st_abbr   = as.character(state.residence),    # county of residence
      cnty_raw  = as.character(county.residence),
      age27     = readr::parse_integer(as.character(age.recode.27), trim_ws = TRUE),
      age_label = map_age27_label(age27)
    ) %>%
    filter(!is.na(age_label),
           age_label != "Age not stated" | !drop_not_stated)
  
  geo <- build_geoid(core$st_abbr, core$cnty_raw)     # same row count as 'core'
  
  # No bind_cols mismatch because 'geo' and 'core' have equal nrow
  bind_cols(core, geo) %>%
    filter(is.na(geoid_issue)) %>%                    # keep only valid GEOIDs
    mutate(age_label = factor(age_label, levels = age27_levels, ordered = TRUE)) %>%
    group_by(year, GEOID, age_label) %>%
    summarise(deaths = n(), .groups = "drop")
}

# ================== Apply to all years ==================
mort_list <- list(
  `2010` = mort_2010, `2011` = mort_2011, `2012` = mort_2012,
  `2013` = mort_2013, `2014` = mort_2014, `2015` = mort_2015,
  `2016` = mort_2016, `2017` = mort_2017, `2018` = mort_2018,
  `2019` = mort_2019, `2020` = mort_2020, `2021` = mort_2021,
  `2022` = mort_2022
)

suicide_by_age27 <- bind_rows(lapply(mort_list, summarise_suicides_by_age27_label))

# ================== Collapse to target age groups ==================
levels_out <- c("0-4 years","5-9 years","10-14 years","15-19 years","20-24 years",
                "25-29 years","30-34 years","35-39 years","40-44 years","45-49 years",
                "50-54 years","55-59 years","60-64 years","65-69 years","70-74 years",
                "75-79 years","80-84 years","85+ years")

normalize_label <- function(x) {
  x %>% str_replace_all("[\u2013\u2014]", "-") %>% str_squish()
}

collapse_age27_to_target <- function(lbl) {
  z <- normalize_label(lbl)
  case_when(
    z %in% c("Under 1 month","1-11 months","1 year","2 years","3 years","4 years") ~ "0-4 years",
    z == "5-9 years"   ~ "5-9 years",
    z == "10-14 years" ~ "10-14 years",
    z == "15-19 years" ~ "15-19 years",
    z == "20-24 years" ~ "20-24 years",
    z == "25-29 years" ~ "25-29 years",
    z == "30-34 years" ~ "30-34 years",
    z == "35-39 years" ~ "35-39 years",
    z == "40-44 years" ~ "40-44 years",
    z == "45-49 years" ~ "45-49 years",
    z == "50-54 years" ~ "50-54 years",
    z == "55-59 years" ~ "55-59 years",
    str_detect(z, "^60-64\\b") ~ "60-64 years",  # trims stray spaces
    z == "65-69 years" ~ "65-69 years",
    z == "70-74 years" ~ "70-74 years",
    z == "75-79 years" ~ "75-79 years",
    z == "80-84 years" ~ "80-84 years",
    z %in% c("85-89 years","90-94 years","95-99 years","100+ years") ~ "85+ years",
    z == "Age not stated" | z == "" ~ NA_character_,
    TRUE ~ NA_character_
  )
}

# Collapsed deaths by year × GEOID × target age group
suicide_by_age18 <- suicide_by_age27 %>%
  mutate(age_group = collapse_age27_to_target(as.character(age_label)),
         is_unknown = is.na(age_group)) %>%
  group_by(year, GEOID, age_group, is_unknown) %>%
  summarise(deaths = sum(deaths, na.rm = TRUE), .groups = "drop") %>%
  filter(!is_unknown) %>%
  mutate(age_group = factor(age_group, levels = levels_out, ordered = TRUE)) %>%
  arrange(year, GEOID, age_group)

# ================== Diagnostics ==================
# (1) Unknown age excluded after collapse
suicide_age_unknown <- suicide_by_age27 %>%
  mutate(age_group = collapse_age27_to_target(as.character(age_label))) %>%
  filter(is.na(age_group)) %>%
  group_by(year, GEOID) %>%
  summarise(deaths_unknown_age = sum(deaths), .groups = "drop")

# (2) GEOID issues (how many records were dropped before grouping)
geoid_issues_yearly <- purrr::imap_dfr(mort_list, function(df, y) {
  core <- df %>%
    filter(ucod.icd.10 %in% suicide_codes) %>%
    transmute(st_abbr = as.character(state.residence),
              cnty_raw = as.character(county.residence))
  geo <- build_geoid(core$st_abbr, core$cnty_raw)
  geo %>%
    filter(!is.na(geoid_issue)) %>%
    count(geoid_issue, name = "n") %>%
    mutate(year = as.integer(y))
}) %>% arrange(year, desc(n))

# ===== Outputs =====
levels_out <- c("0-4 years","5-9 years","10-14 years","15-19 years","20-24 years",
                "25-29 years","30-34 years","35-39 years","40-44 years","45-49 years",
                "50-54 years","55-59 years","60-64 years","65-69 years","70-74 years",
                "75-79 years","80-84 years","85+ years")

normalize_age_label <- function(x) {
  x %>%
    str_replace_all("[\u2013\u2014]", "-") %>%      # en/em dash -> hyphen
    str_replace_all("\\s*years?$", " years") %>%    # "year"/"years" -> " years"
    str_squish()
}

map_pop_label_to_18 <- function(lbl) {
  z <- normalize_age_label(lbl)
  case_when(
    z %in% c("0-4 years","0-4")     ~ "0-4 years",
    z %in% c("5-9 years","5-9")     ~ "5-9 years",
    z %in% c("10-14 years","10-14") ~ "10-14 years",
    z %in% c("15-19 years","15-19") ~ "15-19 years",
    z %in% c("20-24 years","20-24") ~ "20-24 years",
    z %in% c("25-29 years","25-29") ~ "25-29 years",
    z %in% c("30-34 years","30-34") ~ "30-34 years",
    z %in% c("35-39 years","35-39") ~ "35-39 years",
    z %in% c("40-44 years","40-44") ~ "40-44 years",
    z %in% c("45-49 years","45-49") ~ "45-49 years",
    z %in% c("50-54 years","50-54") ~ "50-54 years",
    z %in% c("55-59 years","55-59") ~ "55-59 years",
    str_detect(z, "^60-64")         ~ "60-64 years",   # trims stray spaces
    z == "65-69 years"              ~ "65-69 years",
    z == "70-74 years"              ~ "70-74 years",
    z == "75-79 years"              ~ "75-79 years",
    z == "80-84 years"              ~ "80-84 years",
    z %in% c("85+ years","85+")     ~ "85+ years",
    TRUE                            ~ NA_character_
  )
}

collapse_population_to_18 <- function(pop_df) {
  pop_df <- pop_df %>% select(-any_of("...1"))
  
  tmp <- pop_df %>%
    transmute(
      year       = suppressWarnings(as.integer(.data$year)),
      GEOID      = str_pad(as.character(.data$GEOID), width = 5, pad = "0"),
      age_raw    = as.character(.data$Age.Group.Code),
      age_group  = map_pop_label_to_18(age_raw),
      Population = suppressWarnings(as.numeric(.data$Population))
    ) %>%
    filter(!is.na(year), !is.na(GEOID))
  
  unmapped <- tmp %>%
    filter(is.na(age_group) | is.na(age_raw) | age_raw == "") %>%
    count(age_raw, name = "n_rows") %>%
    arrange(desc(n_rows))
  
  pop18 <- tmp %>%
    filter(!is.na(age_group)) %>%
    group_by(year, GEOID, age_group) %>%
    summarise(Population = sum(Population, na.rm = TRUE), .groups = "drop") %>%
    mutate(age_group = factor(age_group, levels = levels_out, ordered = TRUE)) %>%
    arrange(year, GEOID, age_group)
  
  list(pop18 = pop18, unmapped = unmapped)
}


pop_raw <- read_csv("C:/Users/kusha/Downloads/age_group_population.csv",
                    col_types = cols(
                      GEOID = col_guess(),
                      Age.Group.Code = col_character(),
                      year = col_integer(),
                      Population = col_double(),
                      .default = col_guess()
                    ))

res   <- collapse_population_to_18(pop_raw)
pop18 <- res$pop18
unmapped_labels <- res$unmapped

panel18 <- pop18 %>%
  select(year, GEOID, age_group) %>%
  left_join(suicide_by_age18, by = c("year","GEOID","age_group")) %>%
  mutate(deaths = tidyr::replace_na(deaths, 0L))

panel18 <- pop18 %>%
  dplyr::select(year, GEOID, age_group) %>%
  dplyr::left_join(suicide_by_age18, by = c("year","GEOID","age_group")) %>%
  dplyr::mutate(deaths = tidyr::replace_na(deaths, 0L)) %>%
  dplyr::mutate(age_group = factor(age_group, levels = levels(suicide_by_age18$age_group), ordered = TRUE))

# 0) Rebuild panel18 so it includes Population (overwrite previous panel18)
panel18 <- pop18 %>%
  left_join(suicide_by_age18, by = c("year","GEOID","age_group")) %>%
  mutate(deaths = replace_na(deaths, 0L)) %>%
  arrange(year, GEOID, age_group)

# 1) Age-specific rates per 100,000
panel18 <- panel18 %>%
  mutate(
    asr        = if_else(Population > 0, deaths / Population, NA_real_),   # per person
    asr_100k   = 1e5 * asr
  )

# 2) Internal standard weights (sum to 1 across the 18 groups)
std_wts18 <- pop18 %>%
  group_by(age_group) %>%
  summarise(w = sum(Population, na.rm = TRUE), .groups = "drop") %>%
  mutate(w = w / sum(w)) %>%
  arrange(age_group)

# 3) Direct age-adjusted rate per 100k (Wald CI)
rates_aar <- panel18 %>%
  left_join(std_wts18, by = "age_group") %>%
  group_by(year, GEOID) %>%
  summarise(
    aar_100k = 1e5 * sum(if_else(Population > 0, w * (deaths / Population), 0), na.rm = TRUE),
    var_aar  = 1e10 * sum(if_else(Population > 0, w^2 * (deaths / Population^2), 0), na.rm = TRUE),
    se_aar   = sqrt(var_aar),
    lcl_95   = aar_100k - 1.96 * se_aar,
    ucl_95   = aar_100k + 1.96 * se_aar,
    deaths   = sum(deaths, na.rm = TRUE),
    pop_tot  = sum(Population, na.rm = TRUE),
    crude_100k = if_else(pop_tot > 0, 1e5 * deaths / pop_tot, NA_real_),
    .groups = "drop"
  ) %>%
  arrange(year, GEOID)

# 4) Optional: keep age-specific table too
age_specific <- panel18 %>%
  select(year, GEOID, age_group, deaths, Population, asr_100k)

# 5) Quick diagnostics
stopifnot(!any(is.na(panel18$Population)))
panel18 %>%
  group_by(year, GEOID) %>%
  summarise(pop_tot = sum(Population, na.rm = TRUE), .groups = "drop") %>%
  filter(pop_tot == 0) %>% nrow() -> n_zero_pop
if (n_zero_pop > 0) warning(sprintf("%d county-years have zero total population.", n_zero_pop))

# 6) (Optional) save
aar_min <- rates_aar %>%
  dplyr::transmute(
    GEOID,
    year,
    age_adjusted_rate_per_100k = aar_100k
  )

aar_full <- rates_aar %>%
  dplyr::transmute(
    GEOID,
    year,
    population_total = pop_tot,
    deaths_total     = deaths,
    crude_rate_per_100k = crude_100k,
    age_adjusted_rate_per_100k = aar_100k,
    lcl_95,
    ucl_95
  )

# reading the nvss mortality file ##
my_data_with_spatial_g <- read_csv(
  "C:/Users/kusha/Downloads/df_mortality_nvss_2010_2022.csv",
  col_types = cols(GEOID = col_character())
)
my_data_with_spatial_g <- my_data_with_spatial_g[,-1]

# 1) Robust state lookup (no joins)
state_fips_lookup <- c(
  AL="01", AK="02", AZ="04", AR="05", CA="06", CO="08", CT="09", DE="10", FL="12", GA="13",
  HI="15", ID="16", IL="17", IN="18", IA="19", KS="20", KY="21", LA="22", ME="23", MD="24",
  MA="25", MI="26", MN="27", MS="28", MO="29", MT="30", NE="31", NV="32", NH="33", NJ="34",
  NM="35", NY="36", NC="37", ND="38", OH="39", OK="40", OR="41", PA="42", RI="44", SC="45",
  SD="46", TN="47", TX="48", UT="49", VT="50", VA="51", WA="53", WV="54", WI="55", WY="56",
  DC="11", PR="72", GU="66", VI="78", AS="60", MP="69"
)
state_name_lookup <- c(
  setNames(state.name, state.abb),
  DC="District of Columbia", PR="Puerto Rico", GU="Guam",
  VI="U.S. Virgin Islands", AS="American Samoa", MP="Northern Mariana Islands"
)
abbr_from_fips <- setNames(names(state_fips_lookup), unname(state_fips_lookup))
name_from_abbr <- state_name_lookup

# 2) Standardize `aar_full` and add state fields
aar_full <- aar_full %>%
  mutate(
    GEOID      = str_pad(as.character(GEOID), 5, pad = "0"),
    year       = as.integer(year),
    state_fips = substr(GEOID, 1, 2),
    state_abbr = unname(abbr_from_fips[state_fips]),
    state_name = unname(name_from_abbr[state_abbr]),
    state      = state_abbr
  ) %>%
  select(GEOID, state_fips, state_abbr, state_name, state, year,
         population_total, deaths_total, crude_rate_per_100k,
         age_adjusted_rate_per_100k, lcl_95, ucl_95)

stopifnot(!any(is.na(aar_full$state_abbr)))

# 3) Reference county-year set from your file
stopifnot(exists("my_data_with_spatial_g"))
my_data_with_spatial_g <- my_data_with_spatial_g %>%
  mutate(GEOID = str_pad(as.character(GEOID), 5, pad = "0"),
         year  = as.integer(year))
years <- sort(unique(my_data_with_spatial_g$year))

ref_geoids_by_year <- my_data_with_spatial_g %>%
  filter(!is.na(GEOID), !is.na(year)) %>%
  group_by(year) %>%
  summarise(ref_geoids = list(unique(GEOID)), .groups = "drop")

exclude_geoids <- c("02158","02261","46102","15005")

# 4) COMPLETE reference panel, attach AAR (no duplicate state cols; fill state if AAR is NA)
complete_aar_panel_ref <- map_dfr(years, function(y) {
  geoids_ref <- ref_geoids_by_year %>% filter(year == y) %>% pull(ref_geoids)
  geoids_ref <- if (length(geoids_ref) == 1L) geoids_ref[[1]] else character(0)
  
  tibble(GEOID = geoids_ref, year = y) %>%
    mutate(county_fips = substr(GEOID, 3, 5)) %>%
    left_join(
      aar_full %>% select(GEOID, year,
                          state_fips, state_abbr, state_name, state,
                          population_total, deaths_total, crude_rate_per_100k,
                          age_adjusted_rate_per_100k, lcl_95, ucl_95),
      by = c("GEOID","year")
    ) %>%
    mutate(
      state_fips = if_else(is.na(state_fips), substr(GEOID, 1, 2), state_fips),
      state_abbr = if_else(is.na(state_abbr),
                           unname(abbr_from_fips[state_fips]), state_abbr),
      state_name = if_else(is.na(state_name),
                           unname(name_from_abbr[state_abbr]), state_name),
      state      = if_else(is.na(state), state_abbr, state)
    )
}) %>%
  filter(!GEOID %in% exclude_geoids)

# 5) QA
panel_size_check <- complete_aar_panel_ref %>%
  group_by(year) %>% summarise(n_counties = n(), .groups = "drop")

missing_in_aar <- complete_aar_panel_ref %>%
  filter(is.na(age_adjusted_rate_per_100k)) %>%
  select(year, state_abbr, GEOID)

extra_in_aar <- aar_full %>%
  anti_join(my_data_with_spatial_g %>% distinct(GEOID, year),
            by = c("GEOID","year")) %>%
  select(year, GEOID)

# 6) Final cleaned (valid AAR only)
aar_clean <- complete_aar_panel_ref %>%
  filter(!is.na(age_adjusted_rate_per_100k)) %>%
  arrange(year, GEOID)

# 7) Merge covariates
covars <- c(
  "ACS_TOT_POP_WT","prop_black","prop_asian","prop_other","prop_hispanic",
  "ACS_MEDIAN_HH_INC","ACS_PCT_UNEMPLOY","ACS_PCT_LT_HS","ACS_PCT_AGE_18_44",
  "ACS_PCT_AGE_45_64","ACS_PCT_AGE_U18","ACS_PCT_AGE_ABOVE65","ACS_PCT_ENGL_NOT_WELL",
  "Longitude","Latitude","area_sq_km","population_density"
)

md <- my_data_with_spatial_g %>%
  mutate(GEOID = str_pad(as.character(GEOID), 5, pad = "0"),
         year  = as.integer(year))

dups <- md %>% count(GEOID, year, name = "n") %>% filter(n > 1)
if (nrow(dups) > 0) {
  warning(sprintf("Found %d duplicate GEOID–year rows in my_data_with_spatial_g; aggregating.", nrow(dups)))
  exposures <- md %>%
    group_by(GEOID, year) %>%
    summarise(
      across(all_of(covars),
             ~ if (is.numeric(.)) mean(., na.rm = TRUE) else dplyr::first(.)),
      .groups = "drop"
    )
} else {
  exposures <- md %>% select(GEOID, year, any_of(covars))
}

aar_clean <- aar_clean %>%
  left_join(exposures, by = c("GEOID","year")) %>%
  relocate(GEOID, state_fips, state_abbr, state_name, state, year)

# 8) Optional: % missing by covariate
missing_summary <- aar_clean %>%
  summarise(across(all_of(covars), ~ mean(is.na(.)) * 100))

### to calculate exposure ###
my_data_with_spatial_g <- aar_clean

# ============================================================================
#  R3.3 ADDITIONAL CONFOUNDERS -- UPDATED
#  Changes from the previous version:
#   (a) COVID-19: fixed to true ANNUAL deaths (was cumulative-to-date)
#   (c) CHR: simplified to poor_mental_health_days ONLY -- mental_health_
#       providers, frequent_mental_distress, excessive_drinking removed,
#       matching the crude-mortality script
#   (NEW) Alcohol-related deaths per 100k, computed directly from NVSS,
#       residence-based via build_geoid() to match this script's convention
# ============================================================================
zstd_narm <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

CHR_DIR   <- "C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/chr_csvs"
RAND_XLSX <- "C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/RAND_DATA/TL-A243-2-v4 State Firearm Law Database 6.0.xlsx"

pop_lookup <- my_data_with_spatial_g %>%
  transmute(GEOID = sprintf("%05d", as.integer(GEOID)), year = as.integer(year),
            pop = population_total) %>% distinct()
scaffold_conf <- expand.grid(GEOID = unique(pop_lookup$GEOID), year = 2010:2022,
                             stringsAsFactors = FALSE) %>% as_tibble()

## (a) COVID-19 deaths per 100k -- FIXED to true annual counts ---------------
## NYT's own documentation confirms `deaths` is a cumulative running total,
## not a period count. This differences consecutive year-end cumulative
## values, per county, to get the true annual count. pmax(...,0) guards
## against NYT's documented rare downward revisions.
covid_summary <- readr::read_csv(
  "https://raw.githubusercontent.com/nytimes/covid-19-data/master/us-counties.csv",
  show_col_types = FALSE) %>%
  filter(!is.na(fips)) %>%
  mutate(GEOID = sprintf("%05d", as.integer(fips)), year = lubridate::year(date)) %>%
  group_by(GEOID, year) %>%
  summarise(covid_deaths_cum_year_end = max(deaths, na.rm = TRUE), .groups = "drop") %>%
  arrange(GEOID, year) %>%
  group_by(GEOID) %>%
  mutate(covid_deaths_annual = covid_deaths_cum_year_end - lag(covid_deaths_cum_year_end, default = 0),
         covid_deaths_annual = pmax(covid_deaths_annual, 0)) %>%
  ungroup() %>%
  select(GEOID, year, covid_deaths_annual)

covid_full <- scaffold_conf %>%
  left_join(covid_summary, by = c("GEOID","year")) %>%
  mutate(covid_deaths_annual = replace_na(covid_deaths_annual, 0)) %>%
  left_join(pop_lookup, by = c("GEOID","year")) %>%
  mutate(covid_deaths_per_100k = if_else(!is.na(pop) & pop > 0, covid_deaths_annual / pop * 1e5, 0)) %>%
  select(GEOID, year, covid_deaths_per_100k)

## (b) Drug-overdose deaths per 100k -- RESIDENCE-based, EXCLUDES X60-X64 -----
overdose_codes <- c(sprintf("X%02d", 40:44), "X85", sprintf("Y%02d", 10:14))
overdose_summary <- bind_rows(lapply(mort_list, function(mort_df) {
  core <- mort_df %>% filter(ucod.icd.10 %in% overdose_codes) %>%
    transmute(year     = suppressWarnings(as.integer(data.year)),
              st_abbr  = as.character(state.residence),
              cnty_raw = as.character(county.residence))
  geo <- build_geoid(core$st_abbr, core$cnty_raw)
  bind_cols(core, geo) %>% filter(is.na(geoid_issue)) %>%
    group_by(year, GEOID) %>% summarise(overdose_deaths = n(), .groups = "drop")
}))
overdose_full <- scaffold_conf %>%
  left_join(overdose_summary, by = c("GEOID","year")) %>%
  mutate(overdose_deaths = replace_na(overdose_deaths, 0L)) %>%
  left_join(pop_lookup, by = c("GEOID","year")) %>%
  mutate(overdose_deaths_per_100k = if_else(!is.na(pop) & pop > 0, overdose_deaths / pop * 1e5, 0)) %>%
  select(GEOID, year, overdose_deaths_per_100k)

## (c) County Health Rankings -- poor_mental_health_days ONLY ----------------
## mental_health_providers, frequent_mental_distress, and excessive_drinking
## removed to match the crude-mortality script. poor_mental_health_days is
## the most complete of the four and is retained.
dir.create(CHR_DIR, showWarnings = FALSE, recursive = TRUE)
mh_patterns <- c(poor_mental_health_days  = "^v042_rawvalue$|poor.*mental.*health.*day|mentally.*unhealthy")
.b1 <- "https://www.countyhealthrankings.org/sites/default/files/"
.b2 <- "https://www.countyhealthrankings.org/sites/default/files/media/document/"
chr_urls <- c("2010"=paste0(.b1,"analytic_data2010.csv"),"2011"=paste0(.b1,"analytic_data2011.csv"),
              "2012"=paste0(.b1,"analytic_data2012.csv"),"2013"=paste0(.b1,"analytic_data2013.csv"),
              "2014"=paste0(.b1,"analytic_data2014.csv"),"2015"=paste0(.b1,"analytic_data2015.csv"),
              "2016"=paste0(.b1,"analytic_data2016.csv"),"2017"=paste0(.b1,"analytic_data2017.csv"),
              "2018"=paste0(.b1,"analytic_data2018_0.csv"),"2019"=paste0(.b2,"analytic_data2019.csv"),
              "2020"=paste0(.b2,"analytic_data2020_0.csv"),"2021"=paste0(.b2,"analytic_data2021.csv"),
              "2022"=paste0(.b2,"analytic_data2022.csv"))
for (yr in names(chr_urls)) {
  dest <- file.path(CHR_DIR, paste0("analytic_data", yr, ".csv"))
  if (!file.exists(dest)) tryCatch(download.file(chr_urls[[yr]], dest, mode = "wb", quiet = TRUE),
                                   error = function(e) message("CHR download failed ", yr, ": ", conditionMessage(e)))
}
read_chr_year <- function(f) {
  yr <- as.integer(stringr::str_extract(basename(f), "\\d{4}"))
  d  <- readr::read_csv(f, show_col_types = FALSE, col_types = cols(.default = "c")) %>% rename_with(tolower)
  fips_col <- intersect(c("fipscode","fips","5-digit fips code"), names(d))[1]
  if (is.na(fips_col) && all(c("statecode","countycode") %in% names(d))) {
    d$.fips <- paste0(sprintf("%02d", as.integer(d$statecode)), sprintf("%03d", as.integer(d$countycode)))
    fips_col <- ".fips"
  }
  if (is.na(fips_col)) return(NULL)
  out <- tibble(GEOID = sprintf("%05d", as.integer(d[[fips_col]])), year = yr)
  for (nm in names(mh_patterns)) {
    col <- grep(mh_patterns[[nm]], names(d), value = TRUE)[1]
    out[[nm]] <- if (!is.na(col)) suppressWarnings(as.numeric(d[[col]])) else NA_real_
  }
  out %>% filter(!grepl("NA", GEOID), substr(GEOID,3,5) != "000")
}
chr_panel <- map_dfr(list.files(CHR_DIR, pattern = "analytic_data\\d{4}\\.csv$", full.names = TRUE),
                     read_chr_year) %>% distinct(GEOID, year, .keep_all = TRUE)

## (NEW) Alcohol-related deaths per 100k -- RESIDENCE-based ------------------
## NCHS standard "alcohol-induced deaths" definition. X65 (intentional
## self-poisoning by alcohol) is DELIBERATELY EXCLUDED: it falls inside
## suicide_codes (X60:X84), and including it would double-count deaths
## already captured in the outcome variable -- the same reason overdose_codes
## starts at X40, not X60. str_detect() with prefix matching is used because
## several NCHS codes are only valid at the 4-character subcode level (e.g.
## E24.4, not all of E24), while others (F10, K70) are valid as whole
## 3-character chapters.
alcohol_prefixes <- c(
  "E244",   # Alcohol-induced pseudo-Cushing's syndrome
  "F10",    # Mental/behavioural disorders due to alcohol use (whole chapter)
  "G312",   # Degeneration of nervous system due to alcohol
  "G621",   # Alcoholic polyneuropathy
  "G721",   # Alcoholic myopathy
  "I426",   # Alcoholic cardiomyopathy
  "K292",   # Alcoholic gastritis
  "K70",    # Alcoholic liver disease (whole chapter)
  "K852",   # Alcohol-induced acute pancreatitis
  "K860",   # Alcohol-induced chronic pancreatitis
  "R780",   # Finding of alcohol in blood
  "X45",    # Accidental poisoning by alcohol
  "Y15"     # Poisoning by alcohol, undetermined intent
  # X65 (intentional self-poisoning by alcohol) intentionally omitted --
  # overlaps with suicide_codes (X60:X84).
)
alcohol_pattern <- paste0("^(", paste(alcohol_prefixes, collapse = "|"), ")")

alcohol_summary <- bind_rows(lapply(mort_list, function(mort_df) {
  core <- mort_df %>% filter(stringr::str_detect(ucod.icd.10, alcohol_pattern)) %>%
    transmute(year     = suppressWarnings(as.integer(data.year)),
              st_abbr  = as.character(state.residence),
              cnty_raw = as.character(county.residence))
  geo <- build_geoid(core$st_abbr, core$cnty_raw)
  bind_cols(core, geo) %>% filter(is.na(geoid_issue)) %>%
    group_by(year, GEOID) %>% summarise(alcohol_deaths = n(), .groups = "drop")
}))
alcohol_full <- scaffold_conf %>%
  left_join(alcohol_summary, by = c("GEOID","year")) %>%
  mutate(alcohol_deaths = replace_na(alcohol_deaths, 0L)) %>%
  left_join(pop_lookup, by = c("GEOID","year")) %>%
  mutate(alcohol_deaths_per_100k = if_else(!is.na(pop) & pop > 0, alcohol_deaths / pop * 1e5, 0)) %>%
  select(GEOID, year, alcohol_deaths_per_100k)

# Verify before trusting this: confirm no overlap with the suicide outcome.
# This should return 0 rows.
# bind_rows(lapply(mort_list, function(df) df %>% select(ucod.icd.10))) %>%
#   filter(ucod.icd.10 %in% suicide_codes,
#         stringr::str_detect(ucod.icd.10, alcohol_pattern)) %>%
#   nrow()

## (d) RAND firearm policies (state x year; binary in-force flags) -----------
if (file.exists(RAND_XLSX)) {
  db <- read_excel(RAND_XLSX, sheet = "Database") %>%
    transmute(state=`State Postal Abbreviation`, class=`Law Class`, subtype=`Law Class Subtype`,
              guns=`Handguns or Long Guns`, effect=`Effect`, change=`Type of Change`,
              eff_year=suppressWarnings(as.integer(`Effective Date Year`)),
              age=suppressWarnings(as.integer(`Age for Minimum Age Laws`))) %>% filter(!is.na(eff_year))
  ev <- db %>% filter(class %in% c("waiting period","child access laws","minimum age")) %>%
    mutate(delta = case_when(change=="Implement" & effect=="Restrictive" ~ 1L,
                             change=="Repeal" & effect=="Permissive" ~ -1L, TRUE ~ 0L)) %>%
    group_by(state, class, year = eff_year) %>% summarise(delta = sum(delta), .groups = "drop")
  in_force <- ev %>% distinct(state, class) %>% tidyr::crossing(year = min(ev$year):2022L) %>%
    left_join(ev, by = c("state","class","year")) %>% mutate(delta = replace_na(delta, 0L)) %>%
    arrange(state, class, year) %>% group_by(state, class) %>%
    mutate(in_force = as.integer(cumsum(delta) > 0)) %>% ungroup() %>% filter(year %in% 2010:2022)
  firearm_binary <- in_force %>%
    mutate(key = recode(class, "waiting period"="fa_waiting_period","child access laws"="fa_cap","minimum age"="fa_min_age")) %>%
    select(state, year, key, in_force) %>% pivot_wider(names_from = key, values_from = in_force, values_fill = 0)
  first21 <- db %>% filter(class=="minimum age", effect=="Restrictive",
                           grepl("purchase|sale", tolower(subtype)), grepl("handgun", tolower(guns)),
                           !is.na(age), age >= 21) %>% group_by(state) %>% summarise(first21 = min(eff_year), .groups="drop")
  firearm_min21 <- tidyr::crossing(state = unique(firearm_binary$state), year = 2010:2022L) %>%
    left_join(first21, by = "state") %>% mutate(fa_min_age_21 = as.integer(!is.na(first21) & year >= first21)) %>%
    select(state, year, fa_min_age_21)
  firearm_policy <- firearm_binary %>% left_join(firearm_min21, by = c("state","year"))
} else {
  warning("RAND xlsx not found; firearm columns set to 0.")
  firearm_policy <- tidyr::crossing(state = unique(my_data_with_spatial_g$state), year = 2010:2022L) %>%
    mutate(fa_waiting_period = 0L, fa_cap = 0L, fa_min_age = 0L, fa_min_age_21 = 0L)
}

## (e) merge into the panel, bridge CHR gaps, standardize continuous ---------
my_data_with_spatial_g <- my_data_with_spatial_g %>%
  mutate(GEOID = sprintf("%05d", as.integer(GEOID)), year = as.integer(year)) %>%
  left_join(covid_full,     by = c("GEOID","year")) %>%
  left_join(overdose_full,  by = c("GEOID","year")) %>%
  left_join(alcohol_full,   by = c("GEOID","year")) %>%
  left_join(chr_panel,      by = c("GEOID","year")) %>%
  left_join(firearm_policy, by = c("state","year")) %>%
  mutate(covid_deaths_per_100k    = replace_na(covid_deaths_per_100k, 0),
         overdose_deaths_per_100k = replace_na(overdose_deaths_per_100k, 0),
         alcohol_deaths_per_100k  = replace_na(alcohol_deaths_per_100k, 0),
         across(any_of(c("fa_waiting_period","fa_cap","fa_min_age","fa_min_age_21")), ~ replace_na(.x, 0L)))
my_data_with_spatial_g <- my_data_with_spatial_g %>% arrange(GEOID, year) %>% group_by(GEOID) %>%
  fill(any_of(names(mh_patterns)), .direction = "downup") %>% ungroup()
.new_cont <- c("covid_deaths_per_100k","overdose_deaths_per_100k","alcohol_deaths_per_100k", names(mh_patterns))
my_data_with_spatial_g[.new_cont] <- lapply(my_data_with_spatial_g[.new_cont], zstd_narm)
my_data_with_spatial_g <- my_data_with_spatial_g %>%
  mutate(across(any_of(names(mh_patterns)), ~ replace_na(.x, 0)))
# ---- end R3.3 ADDITIONAL CONFOUNDERS ---------------------------------------

### calculating exposures ####
### red flag law social exposure ### 
policy_data <- data.frame(
  state      = c("CT","IN","CA","WA","OR","FL","VT","MD","RI","DE",
                 "MA","NJ","IL","NY","DC","CO","NV","HI","NM","VA"),
  start_year = c(1999,2005,2016,2016,2018,2018,2018,2018,2018,2018,
                 2018,2019,2019,2019,2019,2020,2020,2020,2020,2020)
)

### out of state social spillover ###
t_1 <- left_join(my_data_with_spatial_g, policy_data, by = "state") %>%
  mutate(start_year = replace_na(start_year, 0))

t_1 <- t_1 %>%
  mutate(
    ever_treated = if_else(start_year > 0, 1, 0),
    post         = if_else(year >= start_year & start_year > 0, 1, 0)
  )
t_1 <- t_1 %>%
  mutate(D_it = as.numeric(ever_treated * post))

### ERPO exposure ###
pad5 <- function(x) sprintf("%05d", as.integer(x))

sci  <- fread("C:/Users/kusha/Desktop/opioid-sci/Data for Paper/SCI/county_county.tsv")
meta <- fread("C:/Users/kusha/Downloads/county_data.csv",
              select = c("GEOID", "state")) |> unique()

if (!all(c("i_fips","j_fips") %in% names(sci))) {
  setnames(sci,
           old = names(sci)[1:2],
           new = c("i_fips","j_fips"))
}
sci[,  `:=`(i_fips = pad5(i_fips),
            j_fips = pad5(j_fips))]
meta[, GEOID := pad5(GEOID)]

if (!"SCI" %in% names(sci)) {
  num_cols <- names(Filter(is.numeric, sci))
  num_cols <- setdiff(num_cols, c("i_fips","j_fips"))
  if (length(num_cols) != 1)
    stop("Cannot unambiguously identify SCI column.")
  setnames(sci, num_cols, "SCI")
}

if ("i.state" %in% names(sci)) setnames(sci, "i.state", "i_state")
if ("state"   %in% names(sci)) setnames(sci, "state",   "j_state")

if (!"i_state" %in% names(sci)) {
  sci <- sci[meta, on = .(i_fips = GEOID), nomatch = 0]
  setnames(sci, "state", "i_state")
}
if (!"j_state" %in% names(sci)) {
  sci <- sci[meta, on = .(j_fips = GEOID), nomatch = 0, allow.cartesian = TRUE]
  setnames(sci, "state", "j_state")
}

sci[, totalSCI := sum(SCI), by = i_fips]
sci[, w_ij     := SCI / totalSCI]

w_i_state <- sci[i_state != j_state,
                 .(w_is = sum(w_ij)),
                 by = .(i_fips, j_state)]

policy_data <- data.table(
  state      = c("CT","IN","CA","WA","OR","FL","VT","MD","RI","DE",
                 "MA","NJ","IL","NY","DC","CO","NV","HI","NM","VA"),
  start_year = c(1999,2005,2016,2016,2018,2018,2018,2018,2018,2018,
                 2018,2019,2019,2019,2019,2020,2020,2020,2020,2020)
)

years_panel <- sort(unique(my_data_with_spatial_g$year))

state_year <- CJ(state = unique(meta$state), year = years_panel)[
  policy_data, on = "state"][
    , ERPO_active := as.integer(!is.na(start_year) &
                                  year >= start_year)][
                                    , start_year := NULL]

expo <- w_i_state[state_year,
                  on = .(j_state = state),
                  allow.cartesian = TRUE][
                    ERPO_active == 1L,
                    .(ERPO_exposure = sum(w_is)),
                    by = .(i_fips, year)]

my_data_with_spatial_g <- my_data_with_spatial_g %>%
  mutate(GEOID = pad5(GEOID)) %>%
  left_join(expo, by = c("GEOID" = "i_fips", "year")) %>%
  mutate(ERPO_exposure = replace_na(ERPO_exposure, 0))

unique_counties <- my_data_with_spatial_g %>%
  dplyr::distinct(GEOID, Longitude, Latitude) %>%
  dplyr::arrange(GEOID)

distance_km <- geodist::geodist(unique_counties[, c("Longitude","Latitude")],
                                measure = "geodesic") / 1000

gravity_matrix <- InvDistMat(distance_km)

rownames(gravity_matrix) <- unique_counties$GEOID
colnames(gravity_matrix) <- unique_counties$GEOID

diag(gravity_matrix) <- 0
row_sums <- rowSums(gravity_matrix)
gravity_matrix <- sweep(gravity_matrix, 1, row_sums, FUN = "/")

gravity_dt <- as.data.table(as.table(gravity_matrix))
setnames(gravity_dt, c("i_fips","j_fips","w_ij"))

gravity_dt[, `:=`( i_fips = pad5(as.character(i_fips)),
                   j_fips = pad5(as.character(j_fips)) )]

gravity_dt <- gravity_dt[meta, on = .(j_fips = GEOID), nomatch = 0]
setnames(gravity_dt, "state", "j_state")

gravity_dt <- gravity_dt[meta, on = .(i_fips = GEOID), nomatch = 0]
setnames(gravity_dt, "state", "i_state")

expo_dist <- gravity_dt[state_year,
                        on = .(j_state = state), allow.cartesian = TRUE][
                          i_state != j_state &
                            ERPO_active == 1L,
                          .(InvDist_exposure = sum(w_ij)),
                          by = .(i_fips, year)]
my_data_with_spatial_g <- my_data_with_spatial_g %>%
  mutate(GEOID = pad5(GEOID)) %>%
  left_join(expo_dist, by = c("GEOID" = "i_fips", "year")) %>%
  mutate(InvDist_exposure = replace_na(InvDist_exposure, 0))

## --- Add ERPO treatment indicator D_it ---------------------------------
my_data_with_spatial_g <- my_data_with_spatial_g %>% 
  left_join(policy_data, by = "state") %>%
  mutate(
    start_year   = replace_na(start_year, 0L),
    ever_treated = as.integer(start_year > 0L),
    post         = as.integer(year >= start_year &
                                start_year > 0L),
    D_it         = ever_treated * post
  )

### all three did models ###
my_data_with_spatial_g$state_year <- interaction(my_data_with_spatial_g$state, my_data_with_spatial_g$year, drop = TRUE)

## experimenting with network exposure ####
covariates <- c("ERPO_exposure","InvDist_exposure",
                "population_density","ACS_PCT_AGE_U18", "ACS_PCT_AGE_18_44", "ACS_PCT_AGE_45_64", "ACS_PCT_AGE_ABOVE65",
                "prop_black", "prop_asian", "prop_other", "prop_hispanic",
                "ACS_MEDIAN_HH_INC", "ACS_PCT_ENGL_NOT_WELL",
                "ACS_PCT_UNEMPLOY", "ACS_PCT_LT_HS"
)

normalised <- function(x)
{
  (x - mean(x)) / sd(x)
}

my_data_with_spatial_g[covariates] <- as.data.frame(lapply(my_data_with_spatial_g[covariates], normalised))

# Political Affiliation Integration for Suicide Analysis (2010-2022)

process_election_data_0816 <- function(file_path) {
  
  if (!file.exists(file_path)) {
    cat("Warning: File not found:", file_path, "\n")
    return(tibble())
  }
  
  election_0816 <- read_csv(file_path, show_col_types = FALSE)
  
  political_results <- tibble()
  
  election_2008 <- election_0816 %>%
    select(fips_code, dem_2008, gop_2008) %>%
    filter(!is.na(fips_code), !is.na(dem_2008), !is.na(gop_2008)) %>%
    mutate(
      GEOID = str_pad(as.character(fips_code), width = 5, pad = "0"),
      political_affiliation = as.integer(gop_2008 > dem_2008),
      election_year = 2008
    ) %>%
    select(GEOID, political_affiliation, election_year)
  
  election_2012 <- election_0816 %>%
    select(fips_code, dem_2012, gop_2012) %>%
    filter(!is.na(fips_code), !is.na(dem_2012), !is.na(gop_2012)) %>%
    mutate(
      GEOID = str_pad(as.character(fips_code), width = 5, pad = "0"),
      political_affiliation = as.integer(gop_2012 > dem_2012),
      election_year = 2012
    ) %>%
    select(GEOID, political_affiliation, election_year)
  
  election_2016 <- election_0816 %>%
    select(fips_code, dem_2016, gop_2016) %>%
    filter(!is.na(fips_code), !is.na(dem_2016), !is.na(gop_2016)) %>%
    mutate(
      GEOID = str_pad(as.character(fips_code), width = 5, pad = "0"),
      political_affiliation = as.integer(gop_2016 > dem_2016),
      election_year = 2016
    ) %>%
    select(GEOID, political_affiliation, election_year)
  
  political_results <- bind_rows(election_2008, election_2012, election_2016)
  
  return(political_results)
}

process_election_data_2020 <- function(file_path) {
  
  if (!file.exists(file_path)) {
    cat("Warning: File not found:", file_path, "\n")
    return(tibble())
  }
  
  election_2020 <- read_csv(file_path, show_col_types = FALSE)
  
  election_2020 <- election_2020 %>%
    filter(!is.na(county_fips), !is.na(votes_dem), !is.na(votes_gop)) %>%
    mutate(
      GEOID = str_pad(as.character(county_fips), width = 5, pad = "0"),
      political_affiliation = as.integer(votes_gop > votes_dem),
      election_year = 2020
    ) %>%
    select(GEOID, political_affiliation, election_year)
  
  return(election_2020)
}

cat("Processing 2008-2016 election data...\n")
political_0816 <- process_election_data_0816("C:/Users/kusha/Downloads/US_County_Level_Presidential_Results_08-16.csv")

cat("Processing 2020 election data...\n") 
political_2020 <- process_election_data_2020("C:/Users/kusha/Downloads/US_County_Level_Presidential_Results_2020.csv")

all_political_results <- bind_rows(political_0816, political_2020)

if (nrow(all_political_results) == 0) {
  cat("ERROR: No political data loaded. Check file paths:\n")
  cat("- C:/Users/kusha/Downloads/US_County_Level_Presidential_Results_08-16.csv\n")
  cat("- C:/Users/kusha/Downloads/US_County_Level_Presidential_Results_2020.csv\n")
  cat("Skipping political affiliation analysis...\n")
} else {
  all_political_results <- all_political_results %>%
    mutate(GEOID = ifelse(GEOID == "46113", "46102", GEOID))
  
  cat("\nElection data summary:\n")
  all_political_results %>%
    group_by(election_year) %>%
    summarise(
      counties = n(),
      pct_republican = round(mean(political_affiliation, na.rm = TRUE) * 100, 1),
      .groups = "drop"
    ) %>%
    print()
  
  assign_political_affiliation <- function() {
    
    year_assignments <- tibble(
      analysis_year = 2010:2022,
      election_year = case_when(
        analysis_year %in% c(2010, 2011) ~ 2008,
        analysis_year == 2012 ~ 2012,
        analysis_year %in% c(2013, 2014, 2015) ~ 2012,
        analysis_year == 2016 ~ 2016,
        analysis_year %in% c(2017, 2018, 2019) ~ 2016,
        analysis_year == 2020 ~ 2020,
        analysis_year %in% c(2021, 2022) ~ 2020,
        TRUE ~ NA_real_
      )
    )
    
    cat("Year assignment logic:\n")
    print(year_assignments)
    
    political_panel <- year_assignments %>%
      left_join(all_political_results, by = "election_year") %>%
      select(GEOID, analysis_year, political_affiliation) %>%
      rename(year = analysis_year) %>%
      filter(!is.na(GEOID), !is.na(political_affiliation))
    
    return(political_panel)
  }
  
  political_panel <- assign_political_affiliation()
  
  if (exists("my_data_with_spatial_g")) {
    
    analysis_counties <- unique(my_data_with_spatial_g$GEOID)
    political_counties <- unique(political_panel$GEOID)
    matched_counties <- intersect(analysis_counties, political_counties)
    missing_counties <- setdiff(analysis_counties, political_counties)
    
    cat("\nCounty matching summary:\n")
    cat("Analysis counties:", length(analysis_counties), "\n")
    cat("Political counties:", length(political_counties), "\n")
    cat("Matched counties:", length(matched_counties), "\n")
    cat("Missing from political data:", length(missing_counties), "\n")
    
    if (length(missing_counties) > 0) {
      cat("\nMissing counties (GEOID):\n")
      print(missing_counties)
      
      missing_county_details <- my_data_with_spatial_g %>%
        filter(GEOID %in% missing_counties) %>%
        select(GEOID, state, county_fips, state_fips) %>%
        distinct() %>%
        arrange(state, GEOID)
      
      cat("\nMissing counties details:\n")
      print(missing_county_details)
    }
    
    cat("\nMerging political affiliation into main dataset...\n")
    
    my_data_with_spatial_g <- my_data_with_spatial_g %>%
      left_join(
        political_panel %>% select(GEOID, year, political_affiliation),
        by = c("GEOID", "year")
      )
    
    if (!"political_affiliation" %in% names(my_data_with_spatial_g)) {
      cat("ERROR: political_affiliation column not created properly.\n")
    } else {
      total_observations <- nrow(my_data_with_spatial_g)
      successful_merges <- my_data_with_spatial_g %>%
        filter(!is.na(political_affiliation)) %>%
        nrow()
      
      missing_observations <- my_data_with_spatial_g %>%
        filter(is.na(political_affiliation)) %>%
        nrow()
      
      cat("Political affiliation successfully merged!\n")
      cat("Successful merges:", successful_merges, "out of", total_observations, "observations\n")
      cat("Missing observations:", missing_observations, "\n")
      
      if (missing_observations > 0) {
        cat("\nDetailed analysis of missing observations:\n")
        
        missing_obs_details <- my_data_with_spatial_g %>%
          filter(is.na(political_affiliation)) %>%
          group_by(GEOID, state) %>%
          summarise(
            years_missing = n(),
            first_year = min(year),
            last_year = max(year),
            .groups = "drop"
          ) %>%
          arrange(state, GEOID)
        
        cat("Counties with missing political affiliation data:\n")
        print(missing_obs_details)
        
        cat("\nMissing observations by state:\n")
        missing_by_state <- my_data_with_spatial_g %>%
          filter(is.na(political_affiliation)) %>%
          group_by(state) %>%
          summarise(
            missing_observations = n(),
            unique_counties = n_distinct(GEOID),
            .groups = "drop"
          ) %>%
          arrange(desc(missing_observations))
        
        print(missing_by_state)
      }
      
      if (exists("covariates")) {
        covariates_updated <- c(covariates, "political_affiliation")
        assign("covariates", covariates_updated, envir = .GlobalEnv)
        cat("\nUpdated covariates list includes: political_affiliation\n")
      }
      
      if (missing_observations > 0) {
        cat("\nApplying Alaska county imputation...\n")
        
        alaska_imputation <- tribble(
          ~GEOID, ~year, ~political_affiliation, ~source,
          
          "02013", 2010, 1, "actual_election",  "02013", 2011, 1, "actual_election",
          "02013", 2012, 1, "actual_election",  "02013", 2013, 1, "actual_election",
          "02013", 2014, 1, "actual_election",  "02013", 2015, 1, "actual_election",
          "02013", 2016, 1, "actual_election",  "02013", 2017, 1, "actual_election",
          "02013", 2018, 1, "actual_election",  "02013", 2019, 1, "actual_election",
          "02013", 2020, 1, "actual_election",  "02013", 2021, 1, "actual_election",
          "02013", 2022, 1, "actual_election",
          
          "02016", 2010, 1, "actual_election",  "02016", 2011, 1, "actual_election",
          "02016", 2012, 0, "actual_election",  "02016", 2013, 0, "actual_election",
          "02016", 2014, 0, "actual_election",  "02016", 2015, 0, "actual_election",
          "02016", 2016, 0, "actual_election",  "02016", 2017, 0, "actual_election",
          "02016", 2018, 0, "actual_election",  "02016", 2019, 0, "actual_election",
          "02016", 2020, 0, "actual_election",  "02016", 2021, 0, "actual_election",
          "02016", 2022, 0, "actual_election",
          
          "02020", 2010, 1, "actual_election",  "02020", 2011, 1, "actual_election",
          "02020", 2012, 1, "actual_election",  "02020", 2013, 1, "actual_election",
          "02020", 2014, 1, "actual_election",  "02020", 2015, 1, "actual_election",
          "02020", 2016, 0, "actual_election",  "02020", 2017, 0, "actual_election",
          "02020", 2018, 0, "actual_election",  "02020", 2019, 0, "actual_election",
          "02020", 2020, 0, "actual_election",  "02020", 2021, 0, "actual_election",
          "02020", 2022, 0, "actual_election"
        ) %>%
          bind_rows(
            expand_grid(
              GEOID = c("02050", "02060", "02068", "02070", "02090", "02100", "02105", 
                        "02110", "02122", "02130", "02150", "02164", "02170", "02180", 
                        "02185", "02188", "02195", "02198", "02220", "02230", "02240", 
                        "02275", "02282", "02290"),
              year = 2010:2022
            ) %>%
              mutate(
                political_affiliation = 1,
                source = "alaska_pattern"
              )
          )
        
        my_data_with_spatial_g <- my_data_with_spatial_g %>%
          left_join(
            alaska_imputation %>% 
              filter(GEOID %in% missing_counties) %>%
              select(GEOID, year, political_affiliation, source),
            by = c("GEOID", "year"),
            suffix = c("", "_alaska")
          ) %>%
          mutate(
            political_affiliation = coalesce(political_affiliation, political_affiliation_alaska),
            political_imputed = ifelse(!is.na(political_affiliation_alaska), 1, 0)
          ) %>%
          select(-political_affiliation_alaska, -source)
        
        final_missing <- sum(is.na(my_data_with_spatial_g$political_affiliation))
        alaska_imputed <- sum(my_data_with_spatial_g$political_imputed == 1, na.rm = TRUE)
        
        cat("Alaska imputation results:\n")
        cat("Alaska observations imputed:", alaska_imputed, "\n")
        cat("Final missing political_affiliation:", final_missing, "\n")
        
        if (final_missing == 0) {
          cat("SUCCESS: All political affiliation data complete!\n")
        }
      }
      
      cat("\nPolitical affiliation integration complete!\n")
      cat("Use 'political_affiliation' variable in your models (1=Republican, 0=Democrat)\n")
    }
    
  } else {
    cat("Error: my_data_with_spatial_g dataset not found in environment.\n")
    cat("Please ensure your main analysis dataset is loaded before running this script.\n")
  }
}


# =============================================================================
# REGRESSIONS -- UPDATED
# mental_health_providers, frequent_mental_distress, and excessive_drinking
# REMOVED from every model below. alcohol_deaths_per_100k ADDED.
# poor_mental_health_days RETAINED. Controls otherwise match the crude-
# mortality script's model set exactly.
# =============================================================================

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
  weights = my_data_with_spatial_g$population_total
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
  weights = my_data_with_spatial_g$population_total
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
  weights = my_data_with_spatial_g$population_total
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
    "Percent Asian",
    "Percent Black",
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
  out = "output_table.tex"
)

### social proximity and spatial proximity ####
social_df <- my_data_with_spatial_g[, c("GEOID", "population_total", "age_adjusted_rate_per_100k")]
colnames(social_df)[1] <- "fr_loc"
colnames(social_df)[3] <- "deaths_per_capita"
social_df <- social_df[order(social_df$fr_loc), ]

df_0 <- read_tsv("C:/Users/kusha/Desktop/opioid-sci/Data for Paper/SCI/county_county.tsv")
df_1 <- df_0 %>%
  filter(user_loc %in% social_df$fr_loc & fr_loc %in% social_df$fr_loc) %>%
  filter(!duplicated(paste0(pmax(user_loc, fr_loc), pmin(user_loc, fr_loc))))

df_for_matrix_weights <- df_1 %>% select(user_loc, fr_loc, scaled_sci)
nodes <- social_df %>% select(fr_loc) %>% distinct()

k <- graph.data.frame(df_for_matrix_weights, directed = FALSE, vertices = nodes)

population <- my_data_with_spatial_g %>%
  group_by(GEOID) %>%
  summarise(population = round(mean(population_total, na.rm = TRUE))) %>%
  filter(GEOID %in% nodes$fr_loc) %>%
  arrange(match(GEOID, nodes$fr_loc))

pop_vector <- population$population

W   <- as_adjacency_matrix(k, attr = "scaled_sci", sparse = TRUE)
diag(W) <- 0

W   <- sweep(W, 2, pop_vector, `*`)

W   <- sweep(W, 1, rowSums(W), `/`)
W[is.na(W)] <- 0                        

A   <- InvDistMat(distance_km)
diag(A) <- 0
A  <- sweep(A, 1, rowSums(A), '/')

setDT(my_data_with_spatial_g)
setkey(my_data_with_spatial_g, GEOID)

my_data_with_spatial_g[, `:=` (s_minus_i = NA_real_,
                               d_minus_i = NA_real_)]

years <- sort(unique(my_data_with_spatial_g$year))

for (yr in years) {
  
  idx <- match(my_data_with_spatial_g[year == yr, GEOID], nodes$fr_loc)
  
  y_t <- my_data_with_spatial_g[year == yr][order(idx), age_adjusted_rate_per_100k]
  
  svec <- W[idx, , drop = FALSE] %*% y_t
  
  dvec <- A[idx, , drop = FALSE] %*% y_t
  
  my_data_with_spatial_g[year == yr, `:=` (s_minus_i = as.numeric(svec),
                                           d_minus_i = as.numeric(dvec))]
}

my_data_with_spatial_g[,  s_minus_i_z := as.numeric(scale(s_minus_i))]
my_data_with_spatial_g[,  d_minus_i_z := as.numeric(scale(d_minus_i))]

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
  weights = my_data_with_spatial_g$population_total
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
  weights = my_data_with_spatial_g$population_total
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


### reading without age_adjusted_mortality file ####
df_suicide_mortality_2010_2022 <- read_csv(
  "C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/without_age_adjusted_mortality_nvss_2010_2022.csv",
  col_types = cols(GEOID = col_character())
)

df_suicide_mortality_2010_2022 <- df_suicide_mortality_2010_2022[,-1]

# attach the same R3.3 confounders to the non-age-adjusted file (county x year);
# firearm omitted -- this model is state_year-FE, which absorbs it.
df_suicide_mortality_2010_2022 <- df_suicide_mortality_2010_2022 %>%
  mutate(GEOID = sprintf("%05d", as.integer(GEOID)), year = as.integer(year)) %>%
  left_join(covid_full,    by = c("GEOID","year")) %>%
  left_join(overdose_full, by = c("GEOID","year")) %>%
  left_join(alcohol_full,  by = c("GEOID","year")) %>%
  left_join(chr_panel,     by = c("GEOID","year")) %>%
  mutate(covid_deaths_per_100k    = replace_na(covid_deaths_per_100k, 0),
         overdose_deaths_per_100k = replace_na(overdose_deaths_per_100k, 0),
         alcohol_deaths_per_100k  = replace_na(alcohol_deaths_per_100k, 0)) %>%
  arrange(GEOID, year) %>% group_by(GEOID) %>%
  fill(any_of(names(mh_patterns)), .direction = "downup") %>% ungroup()
df_suicide_mortality_2010_2022[.new_cont] <- lapply(df_suicide_mortality_2010_2022[.new_cont], zstd_narm)
df_suicide_mortality_2010_2022 <- df_suicide_mortality_2010_2022 %>%
  mutate(across(any_of(names(mh_patterns)), ~ replace_na(.x, 0)))


did_spill_social_spatial_robustness <- felm(
  death_rates_per_100_k ~ ERPO_exposure +  InvDist_exposure+  s_minus_i_z +
    population_density +ACS_PCT_AGE_U18+ ACS_PCT_AGE_18_44 
  + ACS_PCT_AGE_45_64+ prop_asian +
    prop_black +  prop_other + prop_hispanic +     
    ACS_MEDIAN_HH_INC + 
    ACS_PCT_ENGL_NOT_WELL + 
    ACS_PCT_UNEMPLOY + ACS_PCT_LT_HS + political_affiliation
  + covid_deaths_per_100k + overdose_deaths_per_100k + alcohol_deaths_per_100k
  + poor_mental_health_days
  | GEOID + state_year | 0 |state ,
  data = df_suicide_mortality_2010_2022,
  weights = df_suicide_mortality_2010_2022$ACS_TOT_POP_WT
)

summary(did_spill_social_spatial_robustness)


### creating confidence interval plot ###
ci_df_robust <-
  bind_rows(
    tidy(did_spill_social_spatial_robustness_age_adjusted, conf.int = TRUE) |>
      mutate(spec = "age-adjusted"),
    tidy(did_spill_social_spatial_robustness, conf.int = TRUE) |>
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

### stargrazer table -- UPDATED covariate.labels #####
stargazer(
  did_spill_social_spatial_robustness,
  type = "latex",
  title = "Effect of Policy Exposure on Death Rates",
  column.labels = "Robustness Check controlling for $s_{-it}$",
  dep.var.labels = "Deaths per 100K",
  covariate.labels = c(
    "ERPO Social Exposure",
    "ERPO Spatial Exposure",
    "Deaths in social proximity $s_{-it}$", 
    "Population density",
    "Percent aged below 18",
    "Percent aged 18-44", 
    "Percent aged 45-64",
    "Percent Asian",
    "Percent Black",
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
  out = "output_table.tex"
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
    "Percent Asian",
    "Percent Black",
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
  out = "output_table.tex"
)