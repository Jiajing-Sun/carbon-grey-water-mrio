source("00_config.R")
require_packages(c(
  "data.table", "ggplot2", "ggrepel", "jsonlite",
  "patchwork", "scales", "ragg", "svglite"
))

library(data.table)
library(ggplot2)
library(ggrepel)
library(jsonlite)
library(patchwork)
library(scales)

colours <- list(
  blue = "#0072B2", sky = "#56B4E9", orange = "#E69F00",
  vermillion = "#D55E00", green = "#009E73", ink = "#263238",
  mid = "#6B747C", light = "#D8DEE3", pale = "#F1F4F6"
)

paper_theme <- function(base_size = 10.5) {
  theme_minimal(base_size = base_size, base_family = "Helvetica") +
    theme(
      plot.title = element_text(face = "bold", colour = colours$ink, size = rel(1.18)),
      plot.subtitle = element_text(colour = colours$mid, margin = margin(b = 8)),
      plot.caption = element_text(colour = colours$mid, hjust = 0, size = rel(0.78)),
      axis.title = element_text(colour = colours$ink),
      axis.text = element_text(colour = colours$ink),
      strip.text = element_text(face = "bold", colour = colours$ink),
      strip.background = element_rect(fill = colours$pale, colour = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      plot.background = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA),
      plot.margin = margin(10, 12, 10, 12)
    )
}

save_figure <- function(plot, name, width, height) {
  pdf_device <- function(filename, width, height, ...) {
    grDevices::pdf(
      filename, width = width, height = height,
      family = "Helvetica", useDingbats = FALSE
    )
  }
  ggsave(
    file.path(figures_dir, paste0(name, ".pdf")), plot,
    width = width, height = height, units = "in", device = pdf_device, bg = "white"
  )
  ggsave(
    file.path(figures_dir, paste0(name, ".svg")), plot,
    width = width, height = height, units = "in", device = svglite::svglite, bg = "white"
  )
  ggsave(
    file.path(figures_dir, paste0(name, ".png")), plot,
    width = width, height = height, units = "in", dpi = 450,
    device = ragg::agg_png, bg = "white"
  )
}

nodes <- data.table(
  x = c(1.2, 1.2, 3.6, 5.6, 8.4, 8.4),
  y = c(4.8, 2.8, 3.8, 3.8, 5.0, 2.6),
  label = c(
    "Observed national EPS\n(climate and air policies)",
    "Water-quality policy\nand local enforcement",
    "Effective pollutant\nprices",
    "Technique; scale; product mix;\nsourcing; relocation",
    "PRODUCTION\nCarbon and pollutant-load\nintensity responses",
    "TRADE\nGrey-water minus carbon\nnet-export balance"
  ),
  fill = c(colours$sky, colours$light, colours$orange, colours$green, "#CCE5F2", "#F8D9C5")
)
edges <- data.table(
  x = c(2.15, 2.15, 4.55, 6.65, 6.65),
  y = c(4.75, 2.85, 3.8, 4.0, 3.55),
  xend = c(2.75, 2.75, 4.7, 7.25, 7.25),
  yend = c(4.15, 3.45, 3.8, 4.75, 2.85),
  dashed = c(FALSE, TRUE, FALSE, FALSE, FALSE)
)

conceptual <- ggplot() +
  geom_segment(
    data = edges,
    aes(x, y, xend = xend, yend = yend, linetype = dashed),
    colour = colours$mid, linewidth = 0.65,
    arrow = grid::arrow(length = grid::unit(0.13, "inches"), type = "closed")
  ) +
  scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "dashed"), guide = "none") +
  geom_label(
    data = nodes, aes(x, y, label = label, fill = fill),
    family = "Helvetica", size = 3.15, lineheight = 1.08,
    linewidth = 0.25, colour = colours$ink
  ) +
  scale_fill_identity() +
  annotate(
    "segment", x = 8.05, xend = 8.05, y = 4.35, yend = 3.25,
    colour = colours$mid, linetype = "dashed", linewidth = 0.55,
    arrow = grid::arrow(length = grid::unit(0.11, "inches"), type = "closed")
  ) +
  coord_cartesian(xlim = c(0, 10), ylim = c(1.6, 5.8), clip = "off") +
  labs(title = "From environmental policy stringency to pollution-footprint composition") +
  theme_void(base_family = "Helvetica") +
  theme(
    plot.title = element_text(face = "bold", colour = colours$ink, size = 12),
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(12, 16, 12, 16)
  )
save_figure(conceptual, "Figure_1_conceptual_framework", 9.0, 4.6)

industry <- fread(file.path(results_dir, "industry_family.csv"))
industry[, focus := fifelse(
  industry_id == mining_industry, "Mining and Quarrying", "Other industries"
)]
industry[, panel := factor(
  fe_scheme,
  levels = c("q_vintage", "account_era"),
  labels = c("Q-vintage adjustment", "Three account-era adjustment")
)]
ordering <- industry[fe_scheme == "q_vintage"][order(estimate), industry]
industry[, industry := factor(industry, levels = ordering)]

industry_plot <- ggplot(industry[fe_scheme == "q_vintage"], aes(estimate, industry, colour = focus)) +
  geom_vline(xintercept = 0, colour = colours$mid, linewidth = 0.45) +
  geom_errorbar(aes(xmin = conf_low, xmax = conf_high), orientation = "y", width = 0, linewidth = 0.68) +
  geom_point(size = 2.45) +
  scale_colour_manual(values = c(
    "Mining and Quarrying" = colours$vermillion,
    "Other industries" = colours$blue
  ), name = NULL) +
  scale_x_continuous(labels = label_number(accuracy = 0.01)) +
  labs(
    title = "Industry estimates of carbon-grey-water footprint rebalancing",
    subtitle = "Goods industries relative to services under the Q-vintage specification",
    x = "Coefficient on lagged EPS x industry", y = NULL
  ) +
  paper_theme(10.1) +
  theme(legend.position = "top")
save_figure(industry_plot, "Figure_3_industry_estimates", 8.2, 6.6)

industry_sensitivity <- ggplot(industry, aes(estimate, industry, colour = focus)) +
  geom_vline(xintercept = 0, colour = colours$mid, linewidth = 0.45) +
  geom_errorbar(aes(xmin = conf_low, xmax = conf_high), orientation = "y", width = 0, linewidth = 0.62) +
  geom_point(size = 2.25) +
  facet_wrap(~panel, ncol = 2, scales = "free_x") +
  scale_colour_manual(values = c(
    "Mining and Quarrying" = colours$vermillion,
    "Other industries" = colours$blue
  ), name = NULL) +
  labs(x = "Coefficient on lagged EPS x industry", y = NULL) +
  paper_theme(9.8) +
  theme(legend.position = "top")
save_figure(industry_sensitivity, "Figure_S3_account_sensitivity", 9.2, 6.5)

natural_earth_url <- paste0(
  "https://raw.githubusercontent.com/nvkelso/natural-earth-vector/master/",
  "geojson/ne_110m_admin_0_countries.geojson"
)
geo_file <- tempfile(fileext = ".geojson")
download.file(natural_earth_url, geo_file, mode = "wb", quiet = TRUE)
geo <- fromJSON(geo_file, simplifyVector = FALSE)
unlink(geo_file)

ring_table <- function(coordinates, iso, feature_index) {
  rbindlist(lapply(seq_along(coordinates), function(ring) {
    xy <- do.call(rbind, coordinates[[ring]])
    data.table(
      longitude = as.numeric(xy[, 1]), latitude = as.numeric(xy[, 2]),
      iso3 = iso, group = paste(feature_index, ring, sep = "_")
    )
  }), fill = TRUE)
}

polygons <- rbindlist(lapply(seq_along(geo$features), function(index) {
  feature <- geo$features[[index]]
  iso <- feature$properties$ADM0_A3
  coordinates <- feature$geometry$coordinates
  if (feature$geometry$type == "Polygon") {
    ring_table(list(coordinates[[1]]), iso, index)
  } else if (feature$geometry$type == "MultiPolygon") {
    rbindlist(lapply(seq_along(coordinates), function(part) {
      xy <- do.call(rbind, coordinates[[part]][[1]])
      data.table(
        longitude = as.numeric(xy[, 1]), latitude = as.numeric(xy[, 2]),
        iso3 = iso, group = paste(index, part, sep = "_")
      )
    }), fill = TRUE)
  }
}), fill = TRUE)
polygons <- polygons[latitude > -60]

countries <- fread(file.path(results_dir, "country_descriptive_changes.csv"))
map <- merge(polygons, countries, by.x = "iso3", by.y = "country", all.x = TRUE, sort = FALSE)
map[is.na(cohort), cohort := "Not in sample"]
map[, cohort := factor(
  cohort,
  levels = c("High-income sample", "Non-high-income sample", "Not in sample")
)]

map_theme <- theme_void(base_family = "Helvetica") +
  theme(
    legend.position = "bottom",
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(2, 4, 2, 4)
  )

coverage <- ggplot(map, aes(longitude, latitude, group = group)) +
  geom_polygon(aes(fill = cohort), colour = "white", linewidth = 0.12) +
  coord_equal(xlim = c(-180, 180), ylim = c(-58, 88), expand = FALSE) +
  scale_fill_manual(values = c(
    "High-income sample" = colours$blue,
    "Non-high-income sample" = colours$orange,
    "Not in sample" = colours$light
  ), drop = FALSE, name = NULL) +
  map_theme +
  guides(fill = guide_legend(nrow = 1, byrow = TRUE))
save_figure(coverage, "Figure_2_sample_coverage", 9.0, 3.65)

account <- fread(file.path(results_dir, "account_and_period_checks.csv"))[outcome == "rel_grey"]
differences <- fread(file.path(results_dir, "first_difference_checks.csv"))[outcome == "d_rel_grey"]
timing <- fread(file.path(results_dir, "lead_lag_checks.csv"))[outcome == "rel_grey"]

stability <- rbindlist(list(
  timing[, .(
    label = c(
      future_eps = "Future EPS (t+1)",
      contemporaneous_eps = "Contemporaneous EPS",
      lag_one_year = "Lagged EPS (t-1)",
      lag_two_years = "Lagged EPS (t-2)"
    )[timing],
    estimate, conf_low, conf_high, group = "Timing"
  )],
  account[specification %in% c(
    "account_era", "mining_country_trends", "early_2010_2013", "late_2016_2018"
  ), .(
    label = c(
      account_era = "Three account-era intercepts",
      mining_country_trends = "Country-specific mining trends",
      early_2010_2013 = "Early period: 2010-2013",
      late_2016_2018 = "Late period: 2016-2018"
    )[specification],
    estimate, conf_low, conf_high, group = "Within-era and trend checks"
  )],
  differences[, .(
    label = fifelse(
      specification == "all_adjacent_years",
      "First differences: all adjacent years",
      "First differences: regular-account transitions"
    ),
    estimate, conf_low, conf_high, group = "Within-era and trend checks"
  )]
), fill = TRUE)

stability_plot <- ggplot(stability, aes(estimate, reorder(label, estimate))) +
  geom_vline(xintercept = 0, colour = colours$mid, linewidth = 0.45) +
  geom_errorbar(
    aes(xmin = conf_low, xmax = conf_high), orientation = "y", width = 0,
    colour = colours$blue, linewidth = 0.7
  ) +
  geom_point(colour = colours$vermillion, size = 2.35) +
  facet_wrap(~group, ncol = 1, scales = "free_y") +
  labs(x = "Relative trade-balance coefficient", y = NULL) +
  paper_theme(10.2) +
  theme(legend.position = "none")
save_figure(stability_plot, "Figure_S2_temporal_checks", 8.4, 6.0)

cat("Figures written to", figures_dir, "\n")
