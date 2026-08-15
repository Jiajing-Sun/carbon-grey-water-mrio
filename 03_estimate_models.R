source("00_config.R")
require_packages(c("data.table", "fixest"))

library(data.table)
library(fixest)

controls <- "log_gdp_pc_lag1 + manufacturing_lag1 + trade_lag1"
outcomes <- c(
  "rel_grey", "rel_industrial_grey", "rel_blue", "grey_minus_blue",
  "industrial_grey_minus_blue", "balance_carbon", "balance_total_grey",
  "balance_industrial_grey", "balance_total_blue"
)

product <- prepare_panel(panel_files[["product"]])
stopifnot(nrow(product) == 9000L, uniqueN(product$country) == 40L)

pooled <- rbindlist(lapply(names(panel_files), function(method) {
  data <- prepare_panel(panel_files[[method]])
  fe_map <- c(ci = "ci", q_vintage = "ci_qv", account_era = "ci_era")
  rbindlist(lapply(names(fe_map), function(fe_name) {
    fe <- fe_map[[fe_name]]
    rbindlist(lapply(c("rel_grey", "balance_carbon", "balance_total_grey"), function(outcome) {
      fit_clustered(
        data, outcome, paste("eps_lag1", controls, sep = " + "),
        paste(fe, "+ iy"), "eps_lag1",
        method_id = method, method = unname(panel_labels[[method]]),
        fixed_effects = fe_name, outcome = outcome,
        clusters = uniqueN(data$country)
      )
    }), fill = TRUE)
  }), fill = TRUE)
}), fill = TRUE)
fwrite(pooled, file.path(results_dir, "pooled_benchmark.csv"))

family_fe <- c(q_vintage = "ci_qv", account_era = "ci_era")
industry_family <- rbindlist(lapply(names(family_fe), function(fe_name) {
  fe <- family_fe[[fe_name]]
  rbindlist(lapply(goods_industries, function(industry) {
    data <- product[industry_id == industry | industry_id %in% service_industries]
    data[, eps_treated := eps_lag1 * as.integer(industry_id == industry)]
    fit_clustered(
      data, "rel_grey", "eps_treated", paste(fe, "+ cy + iy"), "eps_treated",
      industry_id = industry, industry = industry_labels[[industry]],
      fe_scheme = fe_name, clusters = uniqueN(data$country)
    )
  }), fill = TRUE)
}), fill = TRUE)
industry_family[, `:=`(
  p_holm_14 = p.adjust(p_value, method = "holm"),
  q_bh_14 = p.adjust(p_value, method = "BH")
), by = fe_scheme]
setorder(industry_family, fe_scheme, p_value)
fwrite(industry_family, file.path(results_dir, "industry_family.csv"))

single_industry <- rbindlist(lapply(1:25, function(industry) {
  data <- product[industry_id == industry]
  fe_map <- c(country_year = "country + year", q_vintage = "ci_qv + year")
  rbindlist(lapply(names(fe_map), function(fe_name) {
    fe <- fe_map[[fe_name]]
    rbindlist(lapply(outcomes, function(outcome) {
      fit_clustered(
        data, outcome, paste("eps_lag1", controls, sep = " + "), fe, "eps_lag1",
        industry_id = industry, industry = industry_labels[[industry]],
        fixed_effects = fe_name, outcome = outcome,
        clusters = uniqueN(data$country)
      )
    }), fill = TRUE)
  }), fill = TRUE)
}), fill = TRUE)
single_industry[, `:=`(
  p_holm_25 = p.adjust(p_value, method = "holm"),
  q_bh_25 = p.adjust(p_value, method = "BH")
), by = .(fixed_effects, outcome)]
fwrite(single_industry, file.path(results_dir, "single_industry_estimates.csv"))

mining_allocations <- rbindlist(lapply(names(panel_files), function(method) {
  data <- prepare_panel(panel_files[[method]])[
    industry_id == mining_industry | industry_id %in% service_industries
  ]
  data[, eps_mining := eps_lag1 * as.integer(industry_id == mining_industry)]
  fe_map <- c(q_vintage = "ci_qv", account_era = "ci_era")
  rbindlist(lapply(names(fe_map), function(fe_name) {
    fe <- fe_map[[fe_name]]
    rbindlist(lapply(c(
      "rel_grey", "grey_minus_blue", "balance_carbon",
      "balance_total_grey", "balance_total_blue"
    ), function(outcome) {
      fit_clustered(
        data, outcome, "eps_mining", paste(fe, "+ cy + iy"), "eps_mining",
        method_id = method, method = unname(panel_labels[[method]]),
        fe_scheme = fe_name, outcome = outcome,
        clusters = uniqueN(data$country)
      )
    }), fill = TRUE)
  }), fill = TRUE)
}), fill = TRUE)
mining_allocations[, `:=`(
  p_holm_4 = p.adjust(p_value, method = "holm"),
  q_bh_4 = p.adjust(p_value, method = "BH")
), by = .(fe_scheme, outcome)]
fwrite(mining_allocations, file.path(results_dir, "mining_allocation_sensitivity.csv"))

mining_sample <- product[
  industry_id == mining_industry | industry_id %in% service_industries
]
mining_sample[, eps_mining := eps_lag1 * as.integer(industry_id == mining_industry)]

mining_components <- rbindlist(lapply(outcomes, function(outcome) {
  fit_clustered(
    mining_sample, outcome, "eps_mining", "ci_qv + cy + iy", "eps_mining",
    outcome = outcome, specification = "Q-vintage",
    clusters = uniqueN(mining_sample$country)
  )
}), fill = TRUE)
fwrite(mining_components, file.path(results_dir, "mining_components.csv"))

industry_groups <- list(
  agriculture_nutrient = c(1L, 2L, 4L),
  narrow_water_manufacturing = c(5L, 6L, 12L),
  core_water_manufacturing = c(4L, 5L, 6L, 7L, 8L, 11L, 12L),
  carbon_water_heavy = c(7L, 8L, 13L),
  all_manufacturing = 4L:12L,
  tradable_goods_utilities = 1L:13L
)
group_labels <- c(
  agriculture_nutrient = "Agriculture, fishing and food",
  narrow_water_manufacturing = "Narrow water-polluting manufacturing",
  core_water_manufacturing = "Core water-polluting manufacturing",
  carbon_water_heavy = "Carbon-water overlap heavy industry",
  all_manufacturing = "All manufacturing",
  tradable_goods_utilities = "All tradable goods and utilities"
)

group_results <- rbindlist(lapply(names(industry_groups), function(group) {
  treated <- industry_groups[[group]]
  data <- product[industry_id %in% c(treated, service_industries)]
  data[, eps_treated := eps_lag1 * as.integer(industry_id %in% treated)]
  fe_map <- c(q_vintage = "ci_qv", account_era = "ci_era")
  rbindlist(lapply(names(fe_map), function(fe_name) {
    fe <- fe_map[[fe_name]]
    fit_clustered(
      data, "rel_grey", "eps_treated", paste(fe, "+ cy + iy"), "eps_treated",
      group_id = group, group = unname(group_labels[[group]]),
      industry_ids = paste(treated, collapse = ","), fe_scheme = fe_name,
      clusters = uniqueN(data$country)
    )
  }), fill = TRUE)
}), fill = TRUE)
group_results[, `:=`(
  p_holm_6 = p.adjust(p_value, method = "holm"),
  q_bh_6 = p.adjust(p_value, method = "BH")
), by = fe_scheme]
fwrite(group_results, file.path(results_dir, "industry_groups.csv"))

cohort_sample <- copy(mining_sample)
cohort_sample[, `:=`(
  mining = as.integer(industry_id == mining_industry),
  non_high = as.integer(country %in% non_high_income_countries)
)]
cohort_sample[, `:=`(
  eps_mining = eps_lag1 * mining,
  eps_mining_high = eps_lag1 * mining * (1L - non_high),
  eps_mining_nonhigh = eps_lag1 * mining * non_high
)]

cohort_fe <- c(q_vintage = "ci_qv", account_era = "ci_era")
cohort_split <- rbindlist(lapply(names(cohort_fe), function(fe_name) {
  fe <- cohort_fe[[fe_name]]
  rbindlist(lapply(sort(unique(cohort_sample$cohort)), function(group) {
    data <- cohort_sample[cohort == group]
    rbindlist(lapply(c(
      "rel_grey", "grey_minus_blue", "balance_carbon",
      "balance_total_grey", "balance_total_blue"
    ), function(outcome) {
      fit_clustered(
        data, outcome, "eps_mining", paste(fe, "+ cy + iy"), "eps_mining",
        fe_scheme = fe_name, cohort = group, outcome = outcome,
        clusters = uniqueN(data$country)
      )
    }), fill = TRUE)
  }), fill = TRUE)
}), fill = TRUE)
fwrite(cohort_split, file.path(results_dir, "income_cohort_estimates.csv"))

contrast_rows <- list()
for (fe_name in c("q_vintage", "account_era")) {
  base_fe <- if (fe_name == "q_vintage") "ci_qv" else "ci_era"
  for (iy_name in c("common", "cohort_specific")) {
    iy_fe <- if (iy_name == "common") "iy" else "cohort_iy"
    for (outcome in c(
      "rel_grey", "grey_minus_blue", "balance_carbon",
      "balance_total_grey", "balance_total_blue"
    )) {
      model <- feols(
        as.formula(sprintf(
          "%s ~ eps_mining_high + eps_mining_nonhigh | %s + cy + %s",
          outcome, base_fe, iy_fe
        )),
        data = cohort_sample, cluster = ~country, warn = FALSE, notes = FALSE
      )
      b <- coef(model)
      V <- vcov(model)
      difference <- unname(b[["eps_mining_high"]] - b[["eps_mining_nonhigh"]])
      se <- sqrt(
        V["eps_mining_high", "eps_mining_high"] +
          V["eps_mining_nonhigh", "eps_mining_nonhigh"] -
          2 * V["eps_mining_high", "eps_mining_nonhigh"]
      )
      statistic <- difference / se
      contrast_rows[[length(contrast_rows) + 1L]] <- data.table(
        fe_scheme = fe_name,
        industry_year_structure = iy_name,
        outcome = outcome,
        high_estimate = unname(b[["eps_mining_high"]]),
        nonhigh_estimate = unname(b[["eps_mining_nonhigh"]]),
        high_minus_nonhigh = difference,
        difference_se = se,
        difference_t = statistic,
        difference_p = 2 * pt(-abs(statistic), df = uniqueN(cohort_sample$country) - 1L),
        n = nobs(model),
        clusters = uniqueN(cohort_sample$country)
      )
    }
  }
}
fwrite(rbindlist(contrast_rows), file.path(results_dir, "income_cohort_contrasts.csv"))

period_label <- function(year) {
  fifelse(
    year <= 2013L, "early_2010_2013",
    fifelse(year >= 2016L, "late_2016_2018", NA_character_)
  )
}
descriptive <- product[
  industry_id == mining_industry | industry_id %in% service_industries
]
descriptive[, group := fifelse(industry_id == mining_industry, "mining", "services")]
descriptive[, period := period_label(year)]
descriptive <- descriptive[!is.na(period), .(rel_grey = mean(rel_grey)), by = .(country, group, period)]
descriptive <- dcast(descriptive, country + period ~ group, value.var = "rel_grey")
descriptive[, mining_minus_services := mining - services]
descriptive <- dcast(
  descriptive, country ~ period, value.var = "mining_minus_services"
)
setnames(descriptive, c("country", "early", "late"))
descriptive[, outcome_change := late - early]

eps_changes <- unique(product[, .(country, year, eps_lag1)])
eps_changes[, period := period_label(year)]
eps_changes <- dcast(
  eps_changes[!is.na(period), .(eps_lag1 = mean(eps_lag1)), by = .(country, period)],
  country ~ period, value.var = "eps_lag1"
)
setnames(eps_changes, c("country", "eps_early", "eps_late"))
eps_changes[, eps_change := eps_late - eps_early]

map_data <- merge(descriptive, eps_changes, by = "country")
map_data[, cohort := fifelse(
  country %in% non_high_income_countries, "Non-high-income sample", "High-income sample"
)]
fwrite(map_data, file.path(results_dir, "country_descriptive_changes.csv"))

cat("Pooled product estimate:\n")
print(pooled[method_id == "product" & fixed_effects == "q_vintage" & outcome == "rel_grey"])
cat("\nMining estimate:\n")
print(industry_family[industry_id == mining_industry])
