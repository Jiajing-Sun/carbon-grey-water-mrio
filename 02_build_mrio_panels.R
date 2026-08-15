source("00_config.R")
require_packages("data.table")

library(data.table)

pollutants <- c("carbon", "total_grey", "industrial_grey", "total_blue", "total_green")
methods <- c("direct", "product", "sourceL", "legacy")

archive_for_year <- function(year) {
  candidates <- c(
    file.path(eora_dir, sprintf("Eora%d.zip", year)),
    file.path(eora_dir, sprintf("Eora26_%d_bp.zip", year))
  )
  hit <- candidates[file.exists(candidates)]
  if (!length(hit)) stop("No Eora archive found for ", year)
  hit[[1]]
}

zip_member <- function(archive, suffix) {
  listing <- utils::unzip(archive, list = TRUE)$Name
  hits <- listing[
    endsWith(listing, suffix) &
      !startsWith(listing, "__MACOSX") &
      !grepl("/import/", listing, fixed = TRUE)
  ]
  if (length(hits) != 1L) {
    stop("Expected one archive member ending in ", suffix, "; found ", length(hits))
  }
  hits[[1]]
}

read_labels <- function(archive, suffix) {
  member <- zip_member(archive, suffix)
  connection <- unz(archive, member, open = "rt", encoding = "UTF-8")
  on.exit(close(connection))
  lines <- readLines(connection, warn = FALSE)
  strsplit(lines, "\t", fixed = TRUE)
}

find_q_rows <- function(labels) {
  first <- vapply(labels, function(x) trimws(x[[1]]), character(1))
  lower <- tolower(first)
  co2 <- which(first == "I-GHG-CO2 emissions (Gg)")

  locate <- function(prefix, colour) {
    hits <- which(
      startsWith(lower, prefix) &
        grepl(sprintf("[-–]\\s*%s$", colour), lower, perl = TRUE)
    )
    if (length(hits) != 1L) {
      stop("Could not uniquely locate Q account: ", prefix, " - ", colour)
    }
    hits
  }

  list(
    carbon = co2,
    total_grey = locate("wfn: total water footprint", "grey"),
    industrial_grey = locate("wfn: water footprint of industrial production", "grey"),
    total_blue = locate("wfn: total water footprint", "blue"),
    total_green = locate("wfn: total water footprint", "green"),
    q_label_count = length(labels)
  )
}

read_selected_q <- function(archive, year, rows) {
  member <- zip_member(archive, sprintf("Eora26_%d_bp_Q.txt", year))
  wanted <- sort(unique(unlist(rows[pollutants], use.names = FALSE)))
  connection <- unz(archive, member, open = "rt")
  on.exit(close(connection))
  lines <- readLines(connection, n = max(wanted), warn = FALSE)

  values <- lapply(wanted, function(row) {
    x <- as.numeric(strsplit(lines[[row]], "\t", fixed = TRUE)[[1]])
    if (length(x) != n_sectors + 1L) {
      stop("Q row ", row, " in ", year, " contains ", length(x), " values")
    }
    x
  })
  names(values) <- as.character(wanted)

  out <- lapply(pollutants, function(name) {
    Reduce(`+`, values[as.character(rows[[name]])])
  })
  names(out) <- pollutants
  out
}

read_numeric_matrix <- function(archive, suffix, nrow_expected, ncol_expected) {
  member <- zip_member(archive, suffix)
  connection <- unz(archive, member, open = "rt")
  on.exit(close(connection))
  values <- scan(connection, what = double(), sep = "\t", quiet = TRUE)
  expected <- nrow_expected * ncol_expected
  if (length(values) != expected) {
    stop(suffix, " contains ", length(values), " values; expected ", expected)
  }
  matrix(values, nrow = nrow_expected, ncol = ncol_expected, byrow = TRUE)
}

aggregate_columns <- function(matrix_in, block_size, blocks) {
  vapply(seq_len(blocks), function(block) {
    first <- (block - 1L) * block_size + 1L
    rowSums(matrix_in[, first:(first + block_size - 1L), drop = FALSE])
  }, numeric(nrow(matrix_in)))
}

export_import <- function(flows) {
  origin <- rep(seq_len(n_countries), each = n_industries)
  row_id <- seq_len(n_sectors)
  exports <- rowSums(flows) - flows[cbind(row_id, origin)]
  exports <- matrix(exports, nrow = n_countries, ncol = n_industries, byrow = TRUE)

  imports <- matrix(NA_real_, nrow = n_countries, ncol = n_industries)
  for (destination in seq_len(n_countries)) {
    by_origin <- matrix(
      flows[, destination],
      nrow = n_countries, ncol = n_industries, byrow = TRUE
    )
    imports[destination, ] <- colSums(by_origin) - by_origin[destination, ]
  }
  list(exports = exports, imports = imports)
}

normalised_balance <- function(exports, imports) {
  gross <- exports + imports
  out <- matrix(NA_real_, nrow = nrow(exports), ncol = ncol(exports))
  positive <- gross > 0
  out[positive] <- (exports[positive] - imports[positive]) / gross[positive]
  out
}

read_year_inputs <- function(year) {
  archive <- archive_for_year(year)
  labels_t <- read_labels(archive, "labels_T.txt")
  labels_q <- read_labels(archive, "labels_Q.txt")
  q_rows <- find_q_rows(labels_q)
  q <- read_selected_q(archive, year, q_rows)

  transactions <- read_numeric_matrix(
    archive, sprintf("Eora26_%d_bp_T.txt", year),
    n_sectors + 1L, n_sectors + 1L
  )
  final_demand <- read_numeric_matrix(
    archive, sprintf("Eora26_%d_bp_FD.txt", year),
    n_sectors + 1L, (n_countries + 1L) * n_final_categories
  )

  country_codes <- vapply(
    labels_t[seq(1L, n_sectors, by = n_industries)],
    function(x) trimws(x[[2]]), character(1)
  )

  list(
    archive = archive,
    country_codes = country_codes,
    q_rows = q_rows,
    q = q,
    transactions = transactions,
    final_demand = final_demand
  )
}

construct_year <- function(year) {
  input <- read_year_inputs(year)
  transactions <- input$transactions
  final_demand <- input$final_demand

  Z <- transactions[seq_len(n_sectors), seq_len(n_sectors), drop = FALSE]
  Y <- aggregate_columns(
    final_demand[seq_len(n_sectors), seq_len(n_final_columns), drop = FALSE],
    n_final_categories, n_countries
  )
  intermediate_by_destination <- aggregate_columns(Z, n_industries, n_countries)

  output <- rowSums(transactions[seq_len(n_sectors), , drop = FALSE]) +
    rowSums(final_demand[seq_len(n_sectors), , drop = FALSE])
  rm(transactions, final_demand)
  gc(FALSE)

  q_matrix <- do.call(cbind, lapply(pollutants, function(name) input$q[[name]][seq_len(n_sectors)]))
  colnames(q_matrix) <- pollutants
  positive_output <- output > 0
  safe_output <- ifelse(positive_output, output, 1)
  intensity <- sweep(q_matrix, 1L, safe_output, "/")
  intensity[!positive_output, ] <- 0

  A <- sweep(Z, 2L, safe_output, "/")
  A[, !positive_output] <- 0
  leontief_system <- -A
  diag(leontief_system) <- diag(leontief_system) + 1
  rm(A, Z)
  gc(FALSE)

  multiplier <- solve(t(leontief_system), intensity)
  requirements <- solve(leontief_system, Y)
  residual <- max(abs(leontief_system %*% requirements - Y))
  rm(leontief_system)
  gc(FALSE)

  trade <- intermediate_by_destination + Y
  allocations <- list(
    direct = function(k) intensity[, k] * trade,
    product = function(k) multiplier[, k] * Y,
    sourceL = function(k) intensity[, k] * requirements,
    legacy = function(k) intensity[, k] * (requirements - Y)
  )

  summaries <- list()
  for (method in methods) {
    for (k in seq_along(pollutants)) {
      flow <- allocations[[method]](k)
      pair <- export_import(flow)
      summaries[[paste(method, pollutants[[k]], sep = "_")]] <- list(
        export = pair$exports,
        import = pair$imports,
        balance = normalised_balance(pair$exports, pair$imports)
      )
    }
  }

  trade_pair <- export_import(trade)
  final_pair <- export_import(Y)
  base <- data.table(
    country = rep(input$country_codes, each = n_industries),
    industry_id = rep(seq_len(n_industries), times = n_countries),
    year = year,
    output = output,
    trade_export_value = as.vector(t(trade_pair$exports)),
    trade_import_value = as.vector(t(trade_pair$imports)),
    fd_export_value = as.vector(t(final_pair$exports)),
    fd_import_value = as.vector(t(final_pair$imports)),
    mult_carbon = multiplier[, "carbon"],
    mult_total_grey = multiplier[, "total_grey"],
    intensity_carbon = intensity[, "carbon"],
    intensity_total_grey = intensity[, "total_grey"]
  )

  panels <- lapply(methods, function(method) {
    out <- copy(base)
    for (pollutant in pollutants) {
      item <- summaries[[paste(method, pollutant, sep = "_")]]
      out[[paste0("export_", pollutant)]] <- as.vector(t(item$export))
      out[[paste0("import_", pollutant)]] <- as.vector(t(item$import))
      out[[paste0("balance_", pollutant)]] <- as.vector(t(item$balance))
    }
    out
  })
  names(panels) <- methods

  diagnostics <- data.table(
    year = year,
    archive = basename(input$archive),
    q_label_count = input$q_rows$q_label_count,
    carbon_row_count = length(input$q_rows$carbon),
    total_grey_row = input$q_rows$total_grey,
    industrial_grey_row = input$q_rows$industrial_grey,
    nonpositive_output_sectors = sum(!positive_output),
    min_output = min(output),
    max_solve_residual = residual,
    min_carbon_multiplier = min(multiplier[, "carbon"]),
    min_grey_multiplier = min(multiplier[, "total_grey"]),
    negative_carbon_multipliers = sum(multiplier[, "carbon"] < 0),
    negative_requirements = sum(requirements < 0)
  )

  list(panels = panels, diagnostics = diagnostics, q = input$q, q_rows = input$q_rows)
}

main <- function() {
  years <- parse_years(2010:2018)
  output_files <- setNames(file.path(data_dir, unname(panel_files)), names(panel_files))
  for (file in output_files) if (file.exists(file)) file.remove(file)

  diagnostic_rows <- list()
  q_vectors <- list()
  q_row_records <- list()

  for (year in years) {
    started <- proc.time()[[3]]
    result <- construct_year(year)

    for (method in methods) {
      file <- output_files[[method]]
      append <- file.exists(file)
      fwrite(result$panels[[method]], file, append = append, col.names = !append)
    }

    diagnostic_rows[[as.character(year)]] <- result$diagnostics[
      , elapsed_minutes := (proc.time()[[3]] - started) / 60
    ]
    q_vectors[[as.character(year)]] <- result$q
    q_row_records[[as.character(year)]] <- data.table(
      year = year,
      q_label_count = result$q_rows$q_label_count,
      carbon_first_row = min(result$q_rows$carbon),
      carbon_last_row = max(result$q_rows$carbon),
      carbon_row_count = length(result$q_rows$carbon),
      total_grey_row = result$q_rows$total_grey,
      industrial_grey_row = result$q_rows$industrial_grey,
      total_blue_row = result$q_rows$total_blue,
      total_green_row = result$q_rows$total_green
    )
    cat("Completed", year, "in", round(proc.time()[[3]] - started, 1), "seconds\n")
    rm(result)
    gc(FALSE)
  }

  diagnostics <- rbindlist(diagnostic_rows)
  fwrite(diagnostics, file.path(data_dir, "panel_construction_diagnostics.csv"))

  q_rows <- rbindlist(q_row_records)
  reference_2010 <- q_vectors[[as.character(years[[1]])]]
  reference_2014 <- if ("2014" %in% names(q_vectors)) q_vectors[["2014"]] else NULL
  for (pollutant in pollutants) {
    q_rows[[paste0(pollutant, "_matches_first_year")]] <- vapply(
      q_vectors,
      function(x) identical(x[[pollutant]], reference_2010[[pollutant]]),
      logical(1)
    )
    if (!is.null(reference_2014)) {
      q_rows[[paste0(pollutant, "_matches_2014")]] <- vapply(
        q_vectors,
        function(x) identical(x[[pollutant]], reference_2014[[pollutant]]),
        logical(1)
      )
    }
  }
  fwrite(q_rows, file.path(data_dir, "q_account_vintages.csv"))
}

if (sys.nframe() == 0L) main()
