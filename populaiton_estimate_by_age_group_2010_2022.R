# Both periods use the same two CDC population extracts per year.
# Keep missing denominators visible for the checks in age_adjust_panel().
library(dplyr)
source("R/age_standardization.R", local = TRUE)
base_dir    <- "C:/Users/kusha/Desktop/Suide Ideation Data Request Form/suicide-ideation-social-networks/age_group_population_file"

read_age_population <- function(year_value, directory) {
  parts <- lapply(c("before", "after"), function(side) {
    path <- file.path(directory, sprintf("%d_pop_group_estimates_%s_new_york.csv", year_value, side))
    read.csv(path, colClasses = "character") %>%
      filter(!is.na(Age.Group), trimws(Age.Group) != "") %>%
      transmute(GEOID = sprintf("%05d", as.integer(County.Code)),
                Age.Group.Code = population_age_group(Age.Group),
                Population = as.numeric(Population), year = year_value)
  })
  # Combine <1 and 1-4 in the same way in every year, including 2021-22.
  bind_rows(parts) %>%
    group_by(GEOID, Age.Group.Code, year) %>%
    summarise(Population = sum(Population), .groups = "drop")
}

pop_all <- bind_rows(lapply(2010:2022, read_age_population, directory = base_dir)) %>%
  arrange(GEOID, year, Age.Group.Code)
