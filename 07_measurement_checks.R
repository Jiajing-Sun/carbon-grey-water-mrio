source("00_config.R")
source("02_build_mrio_panels.R")
require_packages("data.table")

library(data.table)

years <- parse_years(2010:2018)

carbon_rows <- rbindlist(lapply(years, function(year) {
  archive <- archive_for_year(year)
  labels <- read_labels(archive, "labels_Q.txt")
  rows <- find_q_rows(labels)$carbon
  rbindlist(lapply(rows, function(row) {
    fields <- trimws(labels[[row]])
    data.table(
      year = year,
      q_row = row,
      row_label = fields[[1]],
      sub_label = if (length(fields) >= 2L) fields[[2]] else "",
      unit = "Gg CO2"
    )
  }))
}))
fwrite(carbon_rows, file.path(results_dir, "carbon_satellite_rows.csv"))

panel <- prepare_panel(panel_files[["product"]])
pollutants <- c("carbon", "total_grey", "industrial_grey", "total_blue")
flow_checks <- rbindlist(lapply(pollutants, function(pollutant) {
  rbindlist(lapply(c(sort(unique(panel$year)), -1L), function(year) {
    data <- if (year == -1L) panel else panel[panel$year == year]
    exports <- data[[paste0("export_", pollutant)]]
    imports <- data[[paste0("import_", pollutant)]]
    balance <- data[[paste0("balance_", pollutant)]]
    data.table(
      pollutant = pollutant,
      year = year,
      n = nrow(data),
      min_export = min(exports, na.rm = TRUE),
      min_import = min(imports, na.rm = TRUE),
      min_gross = min(exports + imports, na.rm = TRUE),
      negative_exports = sum(exports < 0, na.rm = TRUE),
      negative_imports = sum(imports < 0, na.rm = TRUE),
      zero_gross = sum(exports + imports == 0, na.rm = TRUE),
      balances_outside_unit_interval = sum(abs(balance) > 1, na.rm = TRUE),
      maximum_absolute_balance = max(abs(balance), na.rm = TRUE),
      missing_balances = sum(is.na(balance))
    )
  }))
}))
fwrite(flow_checks, file.path(results_dir, "flow_nonnegativity.csv"))

panel[, industry_group := fifelse(
  industry_id == mining_industry, "mining",
  fifelse(industry_id %in% service_industries, "services", "other_goods")
)]
gross_distributions <- rbindlist(lapply(c("carbon", "total_grey"), function(pollutant) {
  panel[, .(
    n = .N,
    minimum = min(get(paste0("export_", pollutant)) + get(paste0("import_", pollutant))),
    p01 = quantile(get(paste0("export_", pollutant)) + get(paste0("import_", pollutant)), 0.01),
    p10 = quantile(get(paste0("export_", pollutant)) + get(paste0("import_", pollutant)), 0.10),
    median = median(get(paste0("export_", pollutant)) + get(paste0("import_", pollutant))),
    p90 = quantile(get(paste0("export_", pollutant)) + get(paste0("import_", pollutant)), 0.90),
    maximum = max(get(paste0("export_", pollutant)) + get(paste0("import_", pollutant)))
  ), by = industry_group][, pollutant := pollutant]
}))
fwrite(gross_distributions, file.path(results_dir, "gross_footprint_distributions.csv"))

sample_countries <- sort(unique(panel$country))

decompose_year <- function(year) {
  input <- read_year_inputs(year)
  transactions <- input$transactions
  final_demand <- input$final_demand
  Z <- transactions[seq_len(n_sectors), seq_len(n_sectors), drop = FALSE]
  Y <- aggregate_columns(
    final_demand[seq_len(n_sectors), seq_len(n_final_columns), drop = FALSE],
    n_final_categories, n_countries
  )
  intermediate <- aggregate_columns(Z, n_industries, n_countries)
  output <- rowSums(transactions[seq_len(n_sectors), , drop = FALSE]) +
    rowSums(final_demand[seq_len(n_sectors), , drop = FALSE])
  rm(transactions, final_demand)

  row_country <- rep(input$country_codes, each = n_industries)
  row_industry <- rep(seq_len(n_industries), times = n_countries)
  mining_rows <- which(
    row_industry == mining_industry & row_country %in% sample_countries
  )

  q <- cbind(
    carbon = input$q$carbon[seq_len(n_sectors)],
    total_grey = input$q$total_grey[seq_len(n_sectors)]
  )
  positive <- output > 0
  safe_output <- ifelse(positive, output, 1)
  intensity <- sweep(q, 1L, safe_output, "/")
  intensity[!positive, ] <- 0

  A <- sweep(Z, 2L, safe_output, "/")
  A[, !positive] <- 0
  M <- -A
  diag(M) <- diag(M) + 1
  rm(A, Z)
  gc(FALSE)

  selector <- matrix(0, nrow = n_sectors, ncol = length(mining_rows))
  selector[cbind(mining_rows, seq_along(mining_rows))] <- 1
  leontief_columns <- solve(M, selector)
  leontief_rows <- t(solve(t(M), selector))

  source_composition <- rbindlist(lapply(seq_along(mining_rows), function(column) {
    product_row <- mining_rows[[column]]
    rbindlist(lapply(colnames(intensity), function(pollutant) {
      contribution <- intensity[, pollutant] * leontief_columns[, column]
      total <- sum(contribution)
      data.table(
        year = year,
        country = row_country[[product_row]],
        pollutant = pollutant,
        multiplier = total,
        share_generated_in_mining = sum(contribution[row_industry == mining_industry]) / total,
        share_generated_in_own_country_mining = sum(
          contribution[
            row_industry == mining_industry &
              row_country == row_country[[product_row]]
          ]
        ) / total
      )
    }))
  }))

  final_product_distribution <- rbindlist(lapply(seq_along(mining_rows), function(row) {
    source_row <- mining_rows[[row]]
    requirements <- leontief_rows[row, ] * rowSums(Y)
    rbindlist(lapply(colnames(intensity), function(pollutant) {
      pollution <- intensity[source_row, pollutant] * requirements
      total <- sum(pollution)
      data.table(
        year = year,
        country = row_country[[source_row]],
        pollutant = pollutant,
        total_source_pollution = total,
        share_assigned_to_mining_final_products =
          sum(pollution[row_industry == mining_industry]) / total
      )
    }))
  }))

  final_pair <- export_import(Y)
  total_pair <- export_import(intermediate + Y)
  output_matrix <- matrix(output, nrow = n_countries, ncol = n_industries, byrow = TRUE)
  country_index <- match(sample_countries, input$country_codes)
  final_demand_base <- data.table(
    year = year,
    country = sample_countries,
    gross_output = output_matrix[country_index, mining_industry],
    final_demand_exports = final_pair$exports[country_index, mining_industry],
    total_exports = total_pair$exports[country_index, mining_industry]
  )
  final_demand_base[, `:=`(
    final_demand_export_share_of_output = final_demand_exports / gross_output,
    final_demand_share_of_total_exports = final_demand_exports / total_exports
  )]

  list(
    source_composition = source_composition,
    final_product_distribution = final_product_distribution,
    final_demand_base = final_demand_base
  )
}

source_rows <- list()
destination_rows <- list()
base_rows <- list()
for (year in years) {
  started <- proc.time()[[3]]
  result <- decompose_year(year)
  source_rows[[as.character(year)]] <- result$source_composition
  destination_rows[[as.character(year)]] <- result$final_product_distribution
  base_rows[[as.character(year)]] <- result$final_demand_base
  cat("Decomposition completed for", year, "in", round(proc.time()[[3]] - started, 1), "seconds\n")
  rm(result)
  gc(FALSE)
}

source_table <- rbindlist(source_rows)
destination_table <- rbindlist(destination_rows)
base_table <- rbindlist(base_rows)
fwrite(source_table, file.path(results_dir, "mining_multiplier_source_composition.csv"))
fwrite(destination_table, file.path(results_dir, "mining_source_final_product_distribution.csv"))
fwrite(base_table, file.path(results_dir, "mining_final_demand_base.csv"))

summary <- rbindlist(list(
  source_table[, .(
    statistic = "median share of mining-labelled multiplier generated in mining",
    value = median(share_generated_in_mining, na.rm = TRUE)
  ), by = pollutant],
  destination_table[, .(
    statistic = "median share of mining-source pollution assigned to mining final products",
    value = median(share_assigned_to_mining_final_products, na.rm = TRUE)
  ), by = pollutant],
  base_table[, .(
    pollutant = "not applicable",
    statistic = "median final-demand share of mining total exports",
    value = median(final_demand_share_of_total_exports, na.rm = TRUE)
  )]
), fill = TRUE)
fwrite(summary, file.path(results_dir, "mining_estimand_summary.csv"))
print(summary)
