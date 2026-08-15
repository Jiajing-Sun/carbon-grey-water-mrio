source("00_config.R")
require_packages(c("data.table", "fixest"))

library(data.table)
library(fixest)

panel <- prepare_panel(panel_files[["product"]])
setorder(panel, country, year, industry_id)
panel[, eps_lead1 := shift(eps_same, type = "lead"), by = .(country, industry_id)]
panel[, `:=`(
  mining = as.integer(industry_id == mining_industry),
  gross_carbon = export_carbon + import_carbon,
  gross_grey = export_total_grey + import_total_grey,
  gross_fd_value = fd_export_value + fd_import_value
)]
panel[, `:=`(
  eps_mining = eps_lag1 * mining,
  eps_mining_same = eps_same * mining,
  eps_mining_lag2 = eps_lag2 * mining,
  eps_mining_lead = eps_lead1 * mining,
  ci_post = interaction(country, industry_id, year >= 2016L, drop = TRUE)
)]

pre_weights <- panel[year %in% 2010:2012, .(
  weight_fd = mean(gross_fd_value, na.rm = TRUE),
  weight_carbon = mean(gross_carbon, na.rm = TRUE)
), by = .(country, industry_id)]
panel <- merge(panel, pre_weights, by = c("country", "industry_id"), all.x = TRUE)

mining_sample <- panel[
  industry_id == mining_industry | industry_id %in% service_industries
]
stopifnot(nrow(mining_sample) == 4320L, uniqueN(mining_sample$country) == 40L)

water_outcomes <- c(
  "rel_grey", "rel_industrial_grey", "rel_blue",
  "grey_minus_blue", "industrial_grey_minus_blue",
  "balance_carbon", "balance_total_grey",
  "balance_industrial_grey", "balance_total_blue"
)

water_specificity <- rbindlist(lapply(water_outcomes, function(outcome) {
  fit_clustered(
    mining_sample, outcome, "eps_mining", "ci_qv + cy + iy", "eps_mining",
    outcome = outcome, specification = "Q-vintage"
  )
}), fill = TRUE)
fwrite(water_specificity, file.path(results_dir, "water_specificity.csv"))

identity_values <- water_specificity[, setNames(estimate, outcome)]
identity_checks <- data.table(
  identity = c(
    "grey minus blue",
    "industrial grey minus blue",
    "grey minus carbon"
  ),
  estimated = c(
    identity_values[["grey_minus_blue"]],
    identity_values[["industrial_grey_minus_blue"]],
    identity_values[["rel_grey"]]
  ),
  component_difference = c(
    identity_values[["balance_total_grey"]] - identity_values[["balance_total_blue"]],
    identity_values[["balance_industrial_grey"]] - identity_values[["balance_total_blue"]],
    identity_values[["balance_total_grey"]] - identity_values[["balance_carbon"]]
  )
)
identity_checks[, absolute_error := abs(estimated - component_difference)]
fwrite(identity_checks, file.path(results_dir, "outcome_identity_checks.csv"))

mining_sample[, mining_trend := mining * (year - 2014L)]
specifications <- list(
  q_vintage = list(data = mining_sample, fixed_effects = "ci_qv + cy + iy", rhs = "eps_mining"),
  country_industry = list(data = mining_sample, fixed_effects = "ci + cy + iy", rhs = "eps_mining"),
  account_era = list(data = mining_sample, fixed_effects = "ci_era + cy + iy", rhs = "eps_mining"),
  post_2015 = list(data = mining_sample, fixed_effects = "ci_post + cy + iy", rhs = "eps_mining"),
  regular_years = list(
    data = mining_sample[!year %in% c(2014L, 2015L)],
    fixed_effects = "ci + cy + iy", rhs = "eps_mining"
  ),
  early_2010_2013 = list(
    data = mining_sample[year <= 2013L],
    fixed_effects = "ci + cy + iy", rhs = "eps_mining"
  ),
  late_2016_2018 = list(
    data = mining_sample[year >= 2016L],
    fixed_effects = "ci + cy + iy", rhs = "eps_mining"
  ),
  mining_country_trends = list(
    data = mining_sample, fixed_effects = "ci_qv + cy + iy",
    rhs = "eps_mining + i(country, mining_trend)"
  )
)

account_timing <- rbindlist(lapply(names(specifications), function(name) {
  item <- specifications[[name]]
  rbindlist(lapply(c(
    "rel_grey", "grey_minus_blue", "balance_carbon", "balance_total_grey"
  ), function(outcome) {
    fit_clustered(
      item$data, outcome, item$rhs, item$fixed_effects, "eps_mining",
      outcome = outcome, specification = name,
      years = paste(sort(unique(item$data$year)), collapse = ",")
    )
  }), fill = TRUE)
}), fill = TRUE)
fwrite(account_timing, file.path(results_dir, "account_and_period_checks.csv"))

timing_terms <- c(
  future_eps = "eps_mining_lead",
  contemporaneous_eps = "eps_mining_same",
  lag_one_year = "eps_mining",
  lag_two_years = "eps_mining_lag2"
)
lead_lag <- rbindlist(lapply(names(timing_terms), function(name) {
  term <- timing_terms[[name]]
  data <- mining_sample[!is.na(get(term))]
  rbindlist(lapply(c("rel_grey", "grey_minus_blue"), function(outcome) {
    fit_clustered(
      data, outcome, term, "ci_qv + cy + iy", term,
      outcome = outcome, timing = name
    )
  }), fill = TRUE)
}), fill = TRUE)
fwrite(lead_lag, file.path(results_dir, "lead_lag_checks.csv"))

setorder(mining_sample, country, industry_id, year)
first_difference <- copy(mining_sample)
first_difference[, `:=`(
  previous_year = shift(year),
  d_rel_grey = rel_grey - shift(rel_grey),
  d_grey_minus_blue = grey_minus_blue - shift(grey_minus_blue),
  d_eps = eps_lag1 - shift(eps_lag1)
), by = .(country, industry_id)]
first_difference <- first_difference[
  !is.na(d_eps) & year - previous_year == 1L
]
first_difference[, d_eps_mining := d_eps * mining]

fd_samples <- list(
  all_adjacent_years = first_difference,
  regular_account_transitions = first_difference[!year %in% c(2014L, 2015L, 2016L)]
)
fd_results <- rbindlist(lapply(names(fd_samples), function(name) {
  data <- fd_samples[[name]]
  rbindlist(lapply(c("d_rel_grey", "d_grey_minus_blue"), function(outcome) {
    fit_clustered(
      data, outcome, "d_eps_mining", "cy + iy", "d_eps_mining",
      outcome = outcome, specification = name,
      transitions = paste(sort(unique(data$year)), collapse = ",")
    )
  }), fill = TRUE)
}), fill = TRUE)
fwrite(fd_results, file.path(results_dir, "first_difference_checks.csv"))

leave_one_out <- rbindlist(lapply(sort(unique(mining_sample$country)), function(country_out) {
  data <- mining_sample[country != country_out]
  fit_clustered(
    data, "rel_grey", "eps_mining", "ci_qv + cy + iy", "eps_mining",
    country_excluded = country_out, clusters = uniqueN(data$country)
  )
}), fill = TRUE)
fwrite(leave_one_out, file.path(results_dir, "leave_one_country_out.csv"))

weighted <- rbindlist(list(
  fit_clustered(
    mining_sample, "rel_grey", "eps_mining", "ci_qv + cy + iy", "eps_mining",
    specification = "unweighted"
  ),
  fit_clustered(
    mining_sample, "rel_grey", "eps_mining", "ci_qv + cy + iy", "eps_mining",
    weight_variable = "weight_fd", specification = "pre-period final-demand trade weights"
  ),
  fit_clustered(
    mining_sample, "rel_grey", "eps_mining", "ci_qv + cy + iy", "eps_mining",
    weight_variable = "weight_carbon", specification = "pre-period gross carbon weights"
  )
), fill = TRUE)

cell_weights <- unique(mining_sample[, .(country, industry_id, weight_carbon)])
trimmed <- rbindlist(lapply(c(0.10, 0.25), function(probability) {
  cutoff <- quantile(cell_weights$weight_carbon, probability, na.rm = TRUE)
  data <- mining_sample[weight_carbon >= cutoff]
  fit_clustered(
    data, "rel_grey", "eps_mining", "ci_qv + cy + iy", "eps_mining",
    specification = sprintf("drop below %.0fth percentile", 100 * probability),
    cutoff = cutoff
  )
}), fill = TRUE)
fwrite(rbindlist(list(weighted, trimmed), fill = TRUE), file.path(results_dir, "weighting_and_trimming.csv"))

cat("Headline and robustness estimates written to", results_dir, "\n")
