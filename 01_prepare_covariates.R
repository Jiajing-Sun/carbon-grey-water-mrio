source("00_config.R")
require_packages(c("data.table", "jsonlite"))

library(data.table)

eps_url <- paste0(
  "https://sdmx.oecd.org/public/rest/v1/data/",
  "OECD.ECO.MAD,DSD_EPS@DF_EPS,1.0/.A..EPS?",
  "startPeriod=2008&endPeriod=2020&dimensionAtObservation=AllDimensions&format=csvfile"
)

eps_raw <- fread(eps_url)
required_eps_columns <- c("REF_AREA", "TIME_PERIOD", "OBS_VALUE", "MEASURE", "CLIM_POL")
if (!all(required_eps_columns %in% names(eps_raw))) {
  stop("The OECD response does not contain the expected EPS columns")
}

eps <- eps_raw[
  MEASURE == "POL_STRINGENCY" & CLIM_POL == "EPS",
  .(
    country = REF_AREA,
    policy_year = as.integer(TIME_PERIOD),
    eps = as.numeric(OBS_VALUE)
  )
]

eps_countries <- paste(sort(unique(eps$country)), collapse = ";")

get_wdi <- function(indicator, variable) {
  url <- sprintf(
    paste0(
      "https://api.worldbank.org/v2/country/%s/indicator/%s?",
      "format=json&per_page=20000&date=2008:2020"
    ),
    eps_countries,
    indicator
  )
  response <- jsonlite::fromJSON(url)
  values <- as.data.table(response[[2]])
  out <- values[
    nzchar(countryiso3code),
    .(
      country = countryiso3code,
      policy_year = as.integer(date),
      value = as.numeric(value)
    )
  ]
  setnames(out, "value", variable)
  out
}

gdp <- get_wdi("NY.GDP.PCAP.KD", "gdp_pc")
manufacturing <- get_wdi("NV.IND.MANF.ZS", "manufacturing")
trade <- get_wdi("NE.TRD.GNFS.ZS", "trade")

covariates <- Reduce(
  function(x, y) merge(x, y, by = c("country", "policy_year"), all = TRUE),
  list(eps, gdp, manufacturing, trade)
)
covariates[, log_gdp_pc := log(gdp_pc)]

rename_measurements <- function(data, suffix, year_offset) {
  out <- copy(data)
  out[, year := policy_year + year_offset]
  variables <- c("eps", "gdp_pc", "manufacturing", "trade", "log_gdp_pc")
  setnames(out, variables, paste0(variables, suffix))
  out
}

same <- rename_measurements(covariates, "_same", 0L)
lag1 <- rename_measurements(covariates, "_lag1", 1L)
lag2 <- rename_measurements(covariates, "_lag2", 2L)

same <- same[, .(
  country, year,
  eps_same, gdp_pc_same, manufacturing_same, trade_same, log_gdp_pc_same
)]
lag1 <- lag1[, .(
  country, year, policy_year_lag1 = policy_year,
  eps_lag1, gdp_pc_lag1, manufacturing_lag1, trade_lag1, log_gdp_pc_lag1
)]
lag2 <- lag2[, .(
  country, year,
  eps_lag2, gdp_pc_lag2, manufacturing_lag2, trade_lag2, log_gdp_pc_lag2
)]

output <- Reduce(
  function(x, y) merge(x, y, by = c("country", "year"), all = TRUE),
  list(same, lag1, lag2)
)
setorder(output, country, year)

output_file <- file.path(data_dir, "policy_covariates.csv")
fwrite(output, output_file)
cat("Wrote", output_file, "with", nrow(output), "country-year rows\n")
