options(stringsAsFactors = FALSE, timeout = 300)

repository_root <- normalizePath(
  Sys.getenv("REPLICATION_ROOT", unset = getwd()),
  mustWork = TRUE
)
eora_dir <- Sys.getenv("EORA_DIR", unset = file.path(repository_root, "Eora"))
data_dir <- Sys.getenv("DATA_DIR", unset = file.path(repository_root, "data"))
results_dir <- Sys.getenv("RESULTS_DIR", unset = file.path(repository_root, "results"))
figures_dir <- Sys.getenv("FIGURES_DIR", unset = file.path(repository_root, "figures"))

dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)

parse_years <- function(default = 2010:2018) {
  value <- Sys.getenv("YEARS", unset = "")
  if (!nzchar(value)) return(default)
  years <- as.integer(strsplit(value, ",", fixed = TRUE)[[1]])
  if (anyNA(years)) stop("YEARS must be a comma-separated list of years")
  years
}

require_packages <- function(packages) {
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Install the following R packages before continuing: ", paste(missing, collapse = ", "))
  }
}

n_countries <- 189L
n_industries <- 26L
n_sectors <- n_countries * n_industries
n_final_categories <- 6L
n_final_columns <- n_countries * n_final_categories

industry_labels <- c(
  "Agriculture", "Fishing", "Mining and Quarrying", "Food & Beverages",
  "Textiles and Wearing Apparel", "Wood and Paper",
  "Petroleum, Chemical and Non-Metallic Mineral Products", "Metal Products",
  "Electrical and Machinery", "Transport Equipment", "Other Manufacturing",
  "Recycling", "Electricity, Gas and Water", "Construction",
  "Maintenance and Repair", "Wholesale Trade", "Retail Trade",
  "Hotels and Restaurants", "Transport", "Post and Telecommunications",
  "Financial Intermediation and Business Activities", "Public Administration",
  "Education, Health and Other Services", "Private Households", "Others",
  "Re-export & Re-import"
)

goods_industries <- 1:14
service_industries <- 15:25
mining_industry <- 3L

non_high_income_countries <- c(
  "BRA", "CHN", "IDN", "IND", "MEX", "RUS", "TUR", "ZAF"
)

panel_files <- c(
  product = "panel_corrected_product.csv",
  direct = "panel_corrected_direct.csv",
  sourceL = "panel_corrected_sourceL.csv",
  legacy = "panel_corrected_legacy.csv"
)

panel_labels <- c(
  product = "Leontief final-product",
  direct = "Direct gross-sales",
  sourceL = "Leontief source (L)",
  legacy = "Legacy source (L-I)"
)

extract_term <- function(model, term, ...) {
  if (is.null(model) || !term %in% rownames(fixest::coeftable(model))) return(NULL)
  z <- fixest::coeftable(model)[term, ]
  ci <- stats::confint(model, parm = term, level = 0.95)
  data.table::data.table(
    estimate = unname(z[[1]]),
    std_error = unname(z[[2]]),
    t_value = unname(z[[3]]),
    p_value = unname(z[[4]]),
    conf_low = unname(ci[[1]]),
    conf_high = unname(ci[[2]]),
    n = stats::nobs(model),
    ...
  )
}

fit_clustered <- function(d, y_var, rhs_vars, fe_vars, coef_name,
                          weight_variable = NULL, ...) {
  formula <- stats::as.formula(sprintf(
    "%s ~ %s | %s", y_var, rhs_vars, fe_vars
  ))
  model <- tryCatch(
    {
      if (is.null(weight_variable)) {
        fixest::feols(
          formula, data = d, cluster = ~country,
          warn = FALSE, notes = FALSE
        )
      } else {
        fixest::feols(
          formula, data = d,
          weights = stats::as.formula(paste0("~", weight_variable)),
          cluster = ~country, warn = FALSE, notes = FALSE
        )
      }
    },
    error = function(e) NULL
  )
  extract_term(model, coef_name, ...)
}

prepare_panel <- function(file = panel_files[["product"]], controls = TRUE) {
  require_packages(c("data.table", "fixest"))
  panel <- data.table::fread(file.path(data_dir, file))[
    industry_id <= 25L & year >= 2010L & year <= 2018L
  ]
  covariates <- data.table::fread(file.path(data_dir, "policy_covariates.csv"))
  keep <- c(
    "country", "year", "eps_same", "eps_lag1", "eps_lag2",
    "log_gdp_pc_lag1", "manufacturing_lag1", "trade_lag1"
  )
  covariates <- covariates[, intersect(keep, names(covariates)), with = FALSE]
  panel <- merge(panel, covariates, by = c("country", "year"))
  panel[, `:=`(
    rel_grey = balance_total_grey - balance_carbon,
    rel_industrial_grey = balance_industrial_grey - balance_carbon,
    rel_blue = balance_total_blue - balance_carbon,
    grey_minus_blue = balance_total_grey - balance_total_blue,
    industrial_grey_minus_blue = balance_industrial_grey - balance_total_blue,
    q_vintage = data.table::fifelse(year %in% c(2014L, 2015L), "Q2014_2015", "Q_other"),
    account_era = data.table::fifelse(
      year <= 2013L, "early_2010_2013",
      data.table::fifelse(year <= 2015L, "vintage_2014_2015", "late_2016_2018")
    ),
    cohort = data.table::fifelse(
      country %in% non_high_income_countries,
      "Non-high-income sample", "High-income sample"
    )
  )]
  panel[, `:=`(
    ci = interaction(country, industry_id, drop = TRUE),
    ci_qv = interaction(country, industry_id, q_vintage, drop = TRUE),
    ci_era = interaction(country, industry_id, account_era, drop = TRUE),
    cy = interaction(country, year, drop = TRUE),
    iy = interaction(industry_id, year, drop = TRUE),
    cohort_iy = interaction(cohort, industry_id, year, drop = TRUE)
  )]
  panel[]
}
