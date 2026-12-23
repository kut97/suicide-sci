suppressPackageStartupMessages({library(dplyr); library(tidyr)})
source("R/age_standardization.R")
# Exercise the actual CDC importer on a small mock extract for every year.
local({
  base_dir <- tempfile()
  dir.create(base_dir)
  for (yr in 2010:2022) {
    for (side in c("before", "after")) {
      part <- data.frame(County.Code = if (side == "before") "1001" else "17031",
                         Age.Group = c("< 1 year", "1-4 years", "85+ years"),
                         Population = c(20, 80, NA))
      write.csv(part, file.path(base_dir, sprintf("%d_pop_group_estimates_%s_new_york.csv", yr, side)),
                row.names = FALSE)
    }
  }
  for (expr in parse("populaiton_estimate_by_age_group_2010_2022.R", encoding = "UTF-8")) {
    if (identical(expr[[1]], quote(`<-`)) && !identical(expr[[2]], quote(base_dir))) eval(expr)
  }
  stopifnot(nrow(pop_all) == 52L, setequal(pop_all$GEOID, c("01001", "17031")),
            all(pop_all$Population[pop_all$Age.Group.Code == "0-4"] == 100),
            all(is.na(pop_all$Population[pop_all$Age.Group.Code == "85+"])))
})
stopifnot(identical(nvss_age_group(c(1, 6, 7, 22, 23, 26, 27)),
                    c("0-4", "0-4", "5-9", "80-84", "85+", "85+", NA_character_)))
# Different ACS weights and age-specific populations. Deliberately shuffle
# the rows and place all events in different age bands within each county.
ids <- c("16031", "17031", "18031", "19031")
d <- tibble(GEOID = ids, year = 2020L, total_deaths = 1:4,
            ACS_TOT_POP_WT = c(5400, 45000, 10200, 6100),
            s_minus_i = 0, d_minus_i = 0, ERPO_exposure = c(0, 0.4, 0.3, 1))
main <- list(panel = d[c(3, 2, 4, 1), ], ids = ids,
             W = diag(4)[c(2, 3, 4, 1), ], A = diag(4)[c(4, 1, 2, 3), ],
             by_age = transmute(d, GEOID, year, deaths = total_deaths,
                                age.recode.27 = c(3, 7, 22, 24)))
pop <- expand_grid(GEOID = ids, Age.Group.Code = paste(names(us2000), "years")) %>%
  mutate(year = 2020L, Population = 1000)
panel <- age_adjust_panel(main, pop)
rates <- 100 * (1:4) * c(18986520, 19919840, 4900234, 4259173) / 274633642
i <- match(ids, panel$GEOID)
stopifnot(isTRUE(all.equal(panel$age_adjusted_rate_per_100k[i], rates)),
          isTRUE(all.equal(panel$s_minus_i[i], rates[c(2, 3, 4, 1)])),
          isTRUE(all.equal(panel$d_minus_i[i], rates[c(4, 1, 2, 3)])),
          identical(panel$ACS_TOT_POP_WT[i], d$ACS_TOT_POP_WT),
          identical(panel$ERPO_exposure[i], d$ERPO_exposure))
fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
stopifnot(fails(age_adjust_panel(main, pop[-1, ])))
main$panel$total_deaths[1] <- 0
stopifnot(fails(age_adjust_panel(main, pop)))
message("Residence counts, age weights, exposure order and regression weights passed.")
