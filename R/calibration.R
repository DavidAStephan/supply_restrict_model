#' Resolve calibration output path
#'
#' @param data_path Base scenario data path.
#' @param calibrated_path Optional explicit calibration path.
#'
#' @return Directory path for calibrated artifacts.
#' @keywords internal
resolve_calibrated_path <- function(data_path, calibrated_path = NULL) {
  if (!is.null(calibrated_path)) {
    return(calibrated_path)
  }
  file.path(data_path, "calibrated")
}

#' @keywords internal
write_calibration_table <- function(path, df, key_cols) {
  if (file.exists(path)) {
    existing <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
    combined <- rbind(existing, df)
  } else {
    combined <- df
  }
  key <- do.call(paste, c(combined[key_cols], sep = "||"))
  combined <- combined[!duplicated(key, fromLast = TRUE), , drop = FALSE]
  utils::write.csv(combined, path, row.names = FALSE)
}

#' Load calibrated parameter artifacts if available
#'
#' @param data_path Data directory passed to [run_scenario()].
#' @param year Scenario year.
#' @param quarter Optional quarter label.
#' @param options Scenario options list.
#'
#' @return A list with loaded calibration tables and a `used` flag.
#' @keywords internal
load_calibrated_parameters <- function(data_path, year, quarter = NULL, options) {
  if (!isTRUE(options$use_calibrated)) {
    return(list(used = FALSE))
  }
  path <- resolve_calibrated_path(data_path, options$calibrated_path)
  if (!dir.exists(path)) {
    return(list(used = FALSE))
  }

  files <- list(
    import_shares = file.path(path, "calibrated_import_shares.csv"),
    refinery_yields = file.path(path, "calibrated_refinery_yields.csv"),
    fuel_coefficients = file.path(path, "calibrated_fuel_coefficients.csv")
  )
  if (!all(file.exists(unlist(files, use.names = FALSE)))) {
    return(list(used = FALSE))
  }

  import_shares <- utils::read.csv(files$import_shares, stringsAsFactors = FALSE, check.names = FALSE)
  refinery_yields <- utils::read.csv(files$refinery_yields, stringsAsFactors = FALSE, check.names = FALSE)
  fuel_coefficients <- utils::read.csv(files$fuel_coefficients, stringsAsFactors = FALSE, check.names = FALSE)

  period_filter <- function(df) {
    df <- df[df$year == year, , drop = FALSE]
    if (!is.null(quarter) && "quarter" %in% names(df)) {
      df <- df[df$quarter == quarter, , drop = FALSE]
    }
    df
  }

  import_shares <- period_filter(import_shares)
  refinery_yields <- period_filter(refinery_yields)
  fuel_coefficients <- period_filter(fuel_coefficients)

  if (nrow(import_shares) == 0 && nrow(refinery_yields) == 0 && nrow(fuel_coefficients) == 0) {
    return(list(used = FALSE))
  }

  list(
    used = TRUE,
    path = path,
    import_shares = import_shares,
    refinery_yields = refinery_yields,
    fuel_coefficients = fuel_coefficients
  )
}

#' Calibrate model parameters from ABS/APS-style local data
#'
#' Builds calibrated baseline import shares, refinery yields, and fuel-use
#' coefficients for a specific period and writes them to CSV artifacts.
#'
#' @param data_path Path to local ABS/APS-style files.
#' @param year Benchmark year.
#' @param quarter Optional quarter label when quarterly tables are available.
#' @param calibrated_path Optional output path for calibrated artifacts.
#' @param options Optional list overriding [default_options()].
#'
#' @return A list containing calibrated tables and output paths.
#' @export
run_calibration <- function(
    data_path,
    year,
    quarter = NULL,
    calibrated_path = NULL,
    options = list()) {
  options <- merge_options(default_options(), options)
  options$quarter <- quarter

  data <- load_scenario_data(data_path = data_path, year = year, options = options)
  crosswalks <- build_crosswalks(data, options)
  benchmark <- build_benchmark(data, crosswalks, year, options)
  refinery <- calibrate_refinery_block(benchmark, data$petroleum_calibration, options)

  period_value <- if (is.null(quarter)) "annual" else as.character(quarter)

  fuel_supply <- benchmark$fuel_supply
  fuel_imports <- stats::aggregate(imports ~ fuel_group, fuel_supply, sum)
  fuel_totals <- stats::aggregate(total_supply ~ fuel_group, fuel_supply, sum)
  import_shares <- merge(fuel_imports, fuel_totals, by = "fuel_group", all = TRUE)
  import_shares$imports[is.na(import_shares$imports)] <- 0
  import_shares$total_supply[is.na(import_shares$total_supply)] <- 0
  import_shares$baseline_import_share <- safe_divide(import_shares$imports, import_shares$total_supply)
  names(import_shares)[names(import_shares) == "imports"] <- "baseline_import_volume"

  crude_row <- data.frame(
    fuel_group = "crude",
    baseline_import_volume = benchmark$crude_imports,
    total_supply = benchmark$crude_input,
    baseline_import_share = safe_divide(benchmark$crude_imports, benchmark$crude_input),
    stringsAsFactors = FALSE
  )
  import_shares <- rbind(import_shares, crude_row)
  import_shares$year <- year
  import_shares$quarter <- period_value
  import_shares <- import_shares[, c(
    "year", "quarter", "fuel_group", "baseline_import_volume", "total_supply", "baseline_import_share"
  )]

  refinery_yields <- refinery$yields
  refinery_yields$year <- year
  refinery_yields$quarter <- period_value
  refinery_yields <- refinery_yields[, c("year", "quarter", "fuel_group", "yield")]

  fuel_coefficients <- benchmark$fuel_coefficients[, c("industry_code", "fuel_group", "fuel_coefficient")]
  fuel_coefficients$year <- year
  fuel_coefficients$quarter <- period_value
  fuel_coefficients <- fuel_coefficients[, c("year", "quarter", "industry_code", "fuel_group", "fuel_coefficient")]

  out_dir <- resolve_calibrated_path(data_path, calibrated_path)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  write_calibration_table(
    path = file.path(out_dir, "calibrated_import_shares.csv"),
    df = import_shares,
    key_cols = c("year", "quarter", "fuel_group")
  )
  write_calibration_table(
    path = file.path(out_dir, "calibrated_refinery_yields.csv"),
    df = refinery_yields,
    key_cols = c("year", "quarter", "fuel_group")
  )
  write_calibration_table(
    path = file.path(out_dir, "calibrated_fuel_coefficients.csv"),
    df = fuel_coefficients,
    key_cols = c("year", "quarter", "industry_code", "fuel_group")
  )

  meta <- data.frame(
    year = year,
    quarter = period_value,
    generated_at = as.character(Sys.time()),
    stringsAsFactors = FALSE
  )
  utils::write.csv(meta, file.path(out_dir, "calibration_metadata.csv"), row.names = FALSE)

  list(
    output_path = out_dir,
    import_shares = import_shares,
    refinery_yields = refinery_yields,
    fuel_coefficients = fuel_coefficients,
    metadata = meta
  )
}

#' Batch calibration for multiple quarters
#'
#' Runs [run_calibration()] over a set of quarter labels and writes a combined
#' calibrated panel into the calibration output folder.
#'
#' @param data_path Path to local ABS/APS-style files.
#' @param year Benchmark year.
#' @param quarters Optional character vector of quarter labels. If `NULL`,
#'   quarters are inferred from the `supply` table.
#' @param calibrated_path Optional output path for calibrated artifacts.
#' @param options Optional list overriding [default_options()].
#'
#' @return A list containing quarter-level calibration results and output path.
#' @export
run_calibration_quarterly <- function(
    data_path,
    year,
    quarters = NULL,
    calibrated_path = NULL,
    options = list()) {
  options <- merge_options(default_options(), options)
  out_dir <- resolve_calibrated_path(data_path, calibrated_path)

  if (is.null(quarters)) {
    supply_path <- find_data_file(data_path, "supply", file_map = options$file_map)
    supply_raw <- read_tabular_file(supply_path, sheet = options$sheet_map[["supply"]])
    assert_that("quarter" %in% names(supply_raw),
                "Unable to infer quarters: supply table has no 'quarter' column. Provide `quarters` explicitly.")
    quarters <- unique(as.character(supply_raw$quarter[supply_raw$year == year]))
    quarters <- quarters[!is.na(quarters) & quarters != ""]
  }
  assert_that(length(quarters) > 0, "No quarters provided or inferred for run_calibration_quarterly().")

  results <- lapply(as.character(quarters), function(q) {
    run_calibration(
      data_path = data_path,
      year = year,
      quarter = q,
      calibrated_path = out_dir,
      options = options
    )
  })
  names(results) <- as.character(quarters)

  list(
    output_path = out_dir,
    year = year,
    quarters = as.character(quarters),
    quarter_results = results
  )
}
