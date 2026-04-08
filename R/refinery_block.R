#' @keywords internal
calibrate_refinery_block <- function(benchmark, petroleum_calibration, options) {
  fuel_supply <- benchmark$fuel_supply
  yields <- data.frame(
    fuel_group = c("gasoline", "diesel", "jet", "other_refined"),
    yield = c(NA_real_, NA_real_, NA_real_, NA_real_),
    stringsAsFactors = FALSE
  )

  for (i in seq_len(nrow(yields))) {
    item_name <- paste0("yield_", yields$fuel_group[i])
    yields$yield[i] <- extract_calibration_value(petroleum_calibration, item_name)
  }

  if (all(is.na(yields$yield))) {
    warning(
      "Assumption imposed: refinery yields missing in petroleum_calibration; using baseline domestic refined output shares.",
      call. = FALSE
    )
    domestic_by_group <- stats::aggregate(domestic_output ~ fuel_group, fuel_supply, sum)
    yields <- merge(yields["fuel_group"], domestic_by_group, by = "fuel_group", all.x = TRUE)
    yields$yield <- safe_divide(yields$domestic_output, benchmark$crude_input)
    yields$domestic_output <- NULL
  }

  if (!is.null(options$yield_override)) {
    override_names <- names(options$yield_override)
    for (nm in override_names) {
      yields$yield[yields$fuel_group == nm] <- as.numeric(options$yield_override[[nm]])
    }
  }

  yields$yield[is.na(yields$yield)] <- 0
  total_yield <- sum(yields$yield)
  assert_that(total_yield > 0, "Refinery yields must sum to a positive value.")
  yields$yield <- yields$yield / total_yield

  imported_refined <- stats::aggregate(imports ~ fuel_group, fuel_supply, sum)
  domestic_refined <- stats::aggregate(domestic_output ~ fuel_group, fuel_supply, sum)

  list(
    method = options$refinery_calibration_method,
    crude_input_baseline = benchmark$crude_input,
    domestic_crude_baseline = benchmark$domestic_crude,
    imported_crude_baseline = benchmark$crude_imports,
    yields = yields,
    imported_refined_baseline = imported_refined,
    domestic_refined_baseline = domestic_refined
  )
}
