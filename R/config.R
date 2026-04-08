#' Default package options
#'
#' Returns the default configuration used by [run_scenario()].
#'
#' @return A named list of package options.
#' @export
default_options <- function() {
  list(
    diagnostics = TRUE,
    produce_plots = FALSE,
    output_path = NULL,
    export_outputs = FALSE,
    quarter = NULL,
    use_calibrated = TRUE,
    calibrated_path = NULL,
    tolerance = 1e-8,
    household_treatment = paste(
      "Households are treated as final demand supplied through the domestic",
      "distribution chain at purchasers' prices; they are not modelled as",
      "direct crude importers."
    ),
    price_basis = "purchasers_prices",
    refinery_calibration_method = "petroleum_statistics_yield_scaling",
    selected_other_uses = c("exports", "inventory", "government"),
    close_fuel_balance = TRUE,
    closure_sink = "inventory",
    macro_settings = list(
      employment_intensity = NULL,
      cpi_fuel_weights = c(gasoline = 0.5, diesel = 0.3, other_refined = 0.2, jet = 0),
      freight_sector_weights = c(ROAD_TRANSPORT = 0.7, AIR_TRANSPORT = 0.3),
      pressure_scale = 100,
      gdp_decline_target_pct = NULL
    ),
    substitution_settings = list(
      enabled = FALSE,
      max_sub_share = 0,
      sub_penalty = 0,
      by_industry_fuel = NULL,
      overrides_file = "substitution_overrides.csv"
    ),
    periods = NULL,
    period_scale = 1,
    period_constraints = NULL,
    refinery_ramp_rate = 1,
    file_map = list(),
    sheet_map = list(),
    yield_override = NULL,
    fuel_sector_restraint = NULL
  )
}

#' Example data path
#'
#' Returns a local example data directory for standalone use.
#'
#' @return A character string giving the package example data path.
#' @export
example_data_path <- function() {
  candidates <- c(
    file.path(getwd(), "data", "extdata"),
    file.path(getwd(), "inst", "extdata")
  )
  for (p in candidates) {
    if (dir.exists(p)) {
      return(normalizePath(p, winslash = "/", mustWork = TRUE))
    }
  }
  stop("Could not locate example data. Expected data/extdata or inst/extdata in the working directory.", call. = FALSE)
}
