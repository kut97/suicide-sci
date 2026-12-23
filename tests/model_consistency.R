# Compare the actual regression calls without running any data collection.
models <- function(path) {
  out <- list()
  for (expr in parse(path, encoding = "UTF-8")) {
    if (!is.call(expr) || !identical(expr[[1]], quote(`<-`))) next
    fit <- expr[[3]]
    if (!is.call(fit) || !identical(fit[[1]], quote(felm))) next
    name <- sub("_age_adjusted$", "", as.character(expr[[2]]))
    stopifnot(is.null(out[[name]]), identical(fit$data, quote(my_data_with_spatial_g)),
              identical(fit$weights, quote(my_data_with_spatial_g$ACS_TOT_POP_WT)))
    # Unpack "outcome ~ predictors | fixed effects | 0 | state".
    formula <- fit[[2]]
    rhs <- formula[[3]]
    stopifnot(identical(rhs[[3]], quote(state)), identical(rhs[[2]][[3]], 0))
    out[[name]] <- list(outcome = as.character(formula[[2]]),
                        controls = sort(all.vars(rhs[[2]][[2]][[2]])),
                        fixed = rhs[[2]][[2]][[3]])
  }
  out
}

main <- models("nvss_indirect_exposure_2010_2022.R")
alt <- models("robustness_check_sci_2025_nvss_indirect_exposure_2010_2022.R")
age <- models("sensitivity_analysis_with_age_adjusted_suicide_rates.R")
stopifnot(length(main) == 7L, identical(main, alt), setequal(names(main), names(age)))
age_shares <- c("ACS_PCT_AGE_U18", "ACS_PCT_AGE_18_44", "ACS_PCT_AGE_45_64")
for (name in names(main)) {
  crude <- main[[name]]
  adjusted <- age[[name]]
  stopifnot(crude$outcome == "death_rates_per_100_k",
            adjusted$outcome == "age_adjusted_rate_per_100k",
            identical(crude$fixed, adjusted$fixed),
            all(age_shares %in% crude$controls),
            setequal(adjusted$controls, setdiff(crude$controls, age_shares)))
}
message("All seven specifications agree across main, alternative SCI and age-adjusted models.")
