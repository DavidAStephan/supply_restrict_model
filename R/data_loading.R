#' @keywords internal
read_tabular_file <- function(path, sheet = NULL) {
  extension <- tolower(tools::file_ext(path))
  if (extension %in% c("csv", "txt")) {
    return(utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE))
  }
  if (extension %in% c("xlsx", "xls")) {
    if (is.null(sheet)) {
      return(as.data.frame(readxl::read_excel(path)))
    }
    return(as.data.frame(readxl::read_excel(path, sheet = sheet)))
  }
  stop("Unsupported file type for: ", path, call. = FALSE)
}

#' @keywords internal
find_data_file <- function(data_path, stem, file_map = list()) {
  if (!is.null(file_map[[stem]])) {
    candidate <- file.path(data_path, file_map[[stem]])
    if (file.exists(candidate)) {
      return(candidate)
    }
  }
  patterns <- paste0("^", stem, "\\.(csv|CSV|xlsx|XLSX|xls|XLS)$")
  matches <- list.files(data_path, pattern = patterns, full.names = TRUE)
  if (length(matches) == 0) {
    stop("Required data file not found for stem '", stem, "' in ", data_path, ".", call. = FALSE)
  }
  matches[1]
}

#' @keywords internal
filter_period <- function(df, year, quarter, table_name) {
  assert_that("year" %in% names(df), paste0(table_name, " must contain a 'year' column."))
  out <- df[df$year == year, , drop = FALSE]
  if (!is.null(quarter) && "quarter" %in% names(df)) {
    out <- out[out$quarter == quarter, , drop = FALSE]
  }
  period_label <- if (is.null(quarter)) {
    paste0("year ", year)
  } else {
    paste0("year ", year, ", quarter ", quarter)
  }
  assert_that(nrow(out) > 0, paste0("No rows found for ", period_label, " in ", table_name, "."))
  out
}

#' @keywords internal
standardise_numeric <- function(df, numeric_cols) {
  for (col in intersect(numeric_cols, names(df))) {
    df[[col]] <- as.numeric(df[[col]])
  }
  df
}

#' @keywords internal
assert_no_duplicates <- function(df, key_cols, table_name) {
  key <- do.call(paste, c(df[key_cols], sep = "||"))
  if (anyDuplicated(key) > 0) {
    stop(
      table_name,
      " contains duplicate rows for key: ",
      paste(key_cols, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
}

#' @keywords internal
validate_loaded_data <- function(loaded) {
  period_key <- function(df) if ("quarter" %in% names(df)) c("year", "quarter") else "year"
  assert_no_duplicates(loaded$products, c(period_key(loaded$products), "product_code"), "products")
  assert_no_duplicates(loaded$industries, c(period_key(loaded$industries), "industry_code"), "industries")
  assert_no_duplicates(loaded$supply, c(period_key(loaded$supply), "product_code"), "supply")
  assert_no_duplicates(loaded$use_intermediate, c(period_key(loaded$use_intermediate), "product_code", "industry_code"), "use_intermediate")
  assert_no_duplicates(loaded$use_final, c(period_key(loaded$use_final), "product_code", "use_category"), "use_final")
  assert_no_duplicates(loaded$industry_output, c(period_key(loaded$industry_output), "industry_code"), "industry_output")
  assert_no_duplicates(loaded$product_mapping, "product_code", "product_mapping")
  assert_no_duplicates(loaded$industry_mapping, "industry_code", "industry_mapping")

  missing_product_map <- setdiff(loaded$products$product_code, loaded$product_mapping$product_code)
  assert_that(length(missing_product_map) == 0,
              paste0("Missing product mapping for: ", paste(missing_product_map, collapse = ", "), "."))

  missing_industry_map <- setdiff(loaded$industries$industry_code, loaded$industry_mapping$industry_code)
  assert_that(length(missing_industry_map) == 0,
              paste0("Missing industry mapping for: ", paste(missing_industry_map, collapse = ", "), "."))
}

#' @keywords internal
load_scenario_data <- function(data_path, year, options) {
  assert_that(dir.exists(data_path), paste0("data_path does not exist: ", data_path))

  stems <- c(
    "products",
    "industries",
    "supply",
    "use_intermediate",
    "use_final",
    "industry_output",
    "petroleum_calibration",
    "product_mapping",
    "industry_mapping"
  )

  files <- stats::setNames(
    lapply(stems, find_data_file, data_path = data_path, file_map = options$file_map),
    stems
  )

  loaded <- lapply(names(files), function(name) {
    read_tabular_file(files[[name]], sheet = options$sheet_map[[name]])
  })
  names(loaded) <- names(files)

  loaded$products <- filter_period(loaded$products, year, options$quarter, "products")
  loaded$industries <- filter_period(loaded$industries, year, options$quarter, "industries")
  loaded$supply <- filter_period(loaded$supply, year, options$quarter, "supply")
  loaded$use_intermediate <- filter_period(loaded$use_intermediate, year, options$quarter, "use_intermediate")
  loaded$use_final <- filter_period(loaded$use_final, year, options$quarter, "use_final")
  loaded$industry_output <- filter_period(loaded$industry_output, year, options$quarter, "industry_output")
  loaded$petroleum_calibration <- filter_period(loaded$petroleum_calibration, year, options$quarter, "petroleum_calibration")

  loaded$products <- standardise_numeric(loaded$products, "year")
  loaded$industries <- standardise_numeric(loaded$industries, "year")
  loaded$supply <- standardise_numeric(loaded$supply, c("year", "domestic_output", "imports"))
  loaded$use_intermediate <- standardise_numeric(loaded$use_intermediate, c("year", "value"))
  loaded$use_final <- standardise_numeric(loaded$use_final, c("year", "value"))
  loaded$industry_output <- standardise_numeric(loaded$industry_output, c("year", "gross_output"))
  loaded$petroleum_calibration <- standardise_numeric(loaded$petroleum_calibration, c("year", "value"))

  loaded$data_sources <- data.frame(
    table_name = names(files),
    path = unlist(files, use.names = FALSE),
    stringsAsFactors = FALSE
  )

  validate_loaded_data(loaded)

  loaded
}
