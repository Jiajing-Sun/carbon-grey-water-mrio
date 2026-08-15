source("00_config.R")
require_packages(c("data.table", "fixest"))

library(data.table)
library(fixest)

B <- as.integer(Sys.getenv("BOOTSTRAP_REPS", unset = "999"))
if (is.na(B) || B < 1L) stop("BOOTSTRAP_REPS must be a positive integer")
set.seed(20260809)

panel <- prepare_panel(panel_files[["product"]])
clusters <- sort(unique(panel$country))
stopifnot(length(clusters) == 40L)

run_family <- function(fe_scheme) {
  fixed_effect <- if (fe_scheme == "q_vintage") "ci_period" else "ci_period"
  samples <- lapply(goods_industries, function(industry) {
    data <- panel[industry_id == industry | industry_id %in% service_industries]
    data[, `:=`(
      eps_treated = eps_lag1 * as.integer(industry_id == industry),
      ci_period = if (fe_scheme == "q_vintage") {
        interaction(country, industry_id, q_vintage, drop = TRUE)
      } else {
        interaction(country, industry_id, account_era, drop = TRUE)
      },
      cy_boot = interaction(country, year, drop = TRUE),
      iy_boot = interaction(industry_id, year, drop = TRUE)
    )]
    data[]
  })

  observed <- rbindlist(lapply(seq_along(goods_industries), function(j) {
    data <- samples[[j]]
    model <- feols(
      rel_grey ~ eps_treated | ci_period + cy_boot + iy_boot,
      data = data, cluster = ~country, warn = FALSE, notes = FALSE
    )
    z <- coeftable(model)["eps_treated", ]
    ci <- confint(model, parm = "eps_treated", level = 0.95)
    data.table(
      industry_id = goods_industries[[j]],
      industry = industry_labels[[goods_industries[[j]]]],
      estimate = unname(z[[1]]),
      std_error = unname(z[[2]]),
      t_value = unname(z[[3]]),
      p_raw = unname(z[[4]]),
      conf_low = unname(ci[[1]]),
      conf_high = unname(ci[[2]]),
      n = nobs(model)
    )
  }))

  restricted <- lapply(samples, function(data) {
    model <- feols(
      rel_grey ~ 1 | ci_period + cy_boot + iy_boot,
      data = data, warn = FALSE, notes = FALSE
    )
    used <- obs(model)
    out <- copy(data[used])
    out[, `:=`(
      fitted_null = fitted(model),
      residual_null = resid(model),
      cluster_id = match(country, clusters)
    )]
    out
  })

  bootstrap_t <- matrix(
    NA_real_, nrow = B, ncol = length(goods_industries)
  )
  for (replication in seq_len(B)) {
    signs <- sample(c(-1, 1), length(clusters), replace = TRUE)
    for (j in seq_along(goods_industries)) {
      data <- restricted[[j]]
      data[, outcome_star := fitted_null + signs[cluster_id] * residual_null]
      model <- feols(
        outcome_star ~ eps_treated | ci_period + cy_boot + iy_boot,
        data = data, cluster = ~country, warn = FALSE, notes = FALSE
      )
      bootstrap_t[replication, j] <- coeftable(model)["eps_treated", "t value"]
    }
    if (replication %% 100L == 0L) {
      cat(fe_scheme, ":", replication, "of", B, "replications\n")
    }
  }

  absolute_t <- abs(observed$t_value)
  absolute_bootstrap_t <- abs(bootstrap_t)
  observed[, p_wild_single := vapply(seq_along(goods_industries), function(j) {
    (1 + sum(absolute_bootstrap_t[, j] >= absolute_t[[j]])) / (B + 1)
  }, numeric(1))]

  order_t <- order(absolute_t, decreasing = TRUE)
  stepdown <- numeric(length(goods_industries))
  for (rank in seq_along(order_t)) {
    remaining <- order_t[rank:length(order_t)]
    maximum <- if (length(remaining) == 1L) {
      absolute_bootstrap_t[, remaining]
    } else {
      apply(absolute_bootstrap_t[, remaining, drop = FALSE], 1L, max)
    }
    stepdown[[rank]] <- (1 + sum(maximum >= absolute_t[order_t[[rank]]])) / (B + 1)
  }
  stepdown <- cummax(stepdown)
  observed[, p_romano_wolf := NA_real_]
  observed[order_t, p_romano_wolf := stepdown]

  maximum_all <- apply(absolute_bootstrap_t, 1L, max)
  observed[, p_wild_max_t := vapply(seq_along(goods_industries), function(j) {
    (1 + sum(maximum_all >= absolute_t[[j]])) / (B + 1)
  }, numeric(1))]
  observed[, `:=`(
    p_holm = p.adjust(p_raw, method = "holm"),
    q_bh = p.adjust(p_raw, method = "BH"),
    bootstrap_replications = B,
    clusters = length(clusters),
    fe_scheme = fe_scheme
  )]
  observed
}

results <- rbindlist(lapply(c("q_vintage", "account_era"), run_family))
setorder(results, fe_scheme, p_raw)
fwrite(results, file.path(results_dir, "romano_wolf_industry_family.csv"))

cat("Mining inference:\n")
print(results[industry_id == mining_industry, .(
  fe_scheme, estimate, p_raw, p_wild_single, p_romano_wolf, p_holm, q_bh
)])
