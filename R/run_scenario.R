#' Run a petroleum import restriction scenario
#'
#' Builds a supply-constrained hybrid input-output scenario for Australia using
#' locally stored ABS-style tables and petroleum calibration data. The model
#' distinguishes crude petroleum, gasoline, diesel, and jet fuel; separates
#' household use from industry intermediate use; and applies fuel rationing
#' under import restrictions.
#'
#' @param data_path Path to a directory containing local CSV or Excel files.
#' @param year Benchmark year to load.
#' @param crude_import_restriction Share reduction in imported crude supply.
#' @param gasoline_import_restriction Share reduction in imported gasoline supply.
#' @param diesel_import_restriction Share reduction in imported diesel supply.
#' @param jet_import_restriction Share reduction in imported jet fuel supply.
#' @param sector_restraint Named list of multiplicative caps for sectors or use
#'   groups. For example `list(aviation = 0.75, households = 0.95)`.
#' @param rationing_rule Either `"proportional"` or `"priority_weighted"`.
#' @param priority_weights Optional named numeric vector used when
#'   `rationing_rule = "priority_weighted"`.
#' @param options Optional named list overriding [default_options()].
#'   Advanced option: `fuel_sector_restraint` can be supplied as a data frame
#'   with columns `fuel_group`, `target`, and `factor` (0 to 1) to apply
#'   fuel-specific demand restraints by allocation/use target.
#'
#' @return A structured list containing baseline data, scenario inputs, fuel
#'   supply changes, sectoral allocations, industry output impacts, household
#'   impacts, macro impact indicators, and reporting objects.
load_substitution_overrides_if_available <- function(data_path, options) {
  settings <- options$substitution_settings
  if (is.null(settings) || !isTRUE(settings$enabled)) {
    return(options)
  }
  if (!is.null(settings$by_industry_fuel) && nrow(settings$by_industry_fuel) > 0) {
    return(options)
  }

  file_name <- settings$overrides_file
  if (is.null(file_name) || !nzchar(file_name)) {
    return(options)
  }
  candidate <- file.path(data_path, file_name)
  if (!file.exists(candidate)) {
    return(options)
  }

  overrides <- utils::read.csv(candidate, stringsAsFactors = FALSE, check.names = FALSE)
  required <- c("industry_code", "fuel_group", "max_sub_share", "sub_penalty")
  if (!all(required %in% names(overrides))) {
    warning(
      "Ignoring substitution overrides file because required columns are missing: ",
      paste(required, collapse = ", "),
      call. = FALSE
    )
    return(options)
  }

  settings$by_industry_fuel <- overrides[, required, drop = FALSE]
  options$substitution_settings <- settings
  options
}

run_scenario <- function(
    data_path,
    year,
    crude_import_restriction = 0,
    gasoline_import_restriction = 0,
    diesel_import_restriction = 0,
    jet_import_restriction = 0,
    sector_restraint = list(),
    rationing_rule = "proportional",
    priority_weights = NULL,
    options = list()) {
  options <- merge_options(default_options(), options)
  options <- load_substitution_overrides_if_available(data_path, options)

  validate_scenario_inputs(
    crude_import_restriction = crude_import_restriction,
    gasoline_import_restriction = gasoline_import_restriction,
    diesel_import_restriction = diesel_import_restriction,
    jet_import_restriction = jet_import_restriction,
    rationing_rule = rationing_rule,
    sector_restraint = sector_restraint,
    priority_weights = priority_weights,
    fuel_sector_restraint = options$fuel_sector_restraint,
    periods = options$periods,
    period_constraints = options$period_constraints,
    period_scale = options$period_scale,
    refinery_ramp_rate = options$refinery_ramp_rate,
    quarter = options$quarter,
    substitution_settings = options$substitution_settings
  )

  data <- load_scenario_data(data_path = data_path, year = year, options = options)
  crosswalks <- build_crosswalks(data, options)
  benchmark <- build_benchmark(data, crosswalks, year, options)
  refinery <- calibrate_refinery_block(benchmark, data$petroleum_calibration, options)
  calibrated <- load_calibrated_parameters(
    data_path = data_path,
    year = year,
    quarter = options$quarter,
    options = options
  )

  if (isTRUE(calibrated$used)) {
    if (nrow(calibrated$refinery_yields) > 0) {
      y <- calibrated$refinery_yields[, c("fuel_group", "yield")]
      refinery$yields <- merge(refinery$yields["fuel_group"], y, by = "fuel_group", all.x = TRUE)
      refinery$yields$yield[is.na(refinery$yields$yield)] <- 0
      if (sum(refinery$yields$yield) > 0) {
        refinery$yields$yield <- refinery$yields$yield / sum(refinery$yields$yield)
      }
    }
    if (nrow(calibrated$import_shares) > 0) {
      imp <- calibrated$import_shares[, c("fuel_group", "baseline_import_volume")]
      refined_imp <- imp[imp$fuel_group %in% refinery$imported_refined_baseline$fuel_group, , drop = FALSE]
      if (nrow(refined_imp) > 0) {
        refinery$imported_refined_baseline <- merge(
          refinery$imported_refined_baseline["fuel_group"],
          refined_imp,
          by = "fuel_group",
          all.x = TRUE
        )
        names(refinery$imported_refined_baseline)[2] <- "imports"
        refinery$imported_refined_baseline$imports[is.na(refinery$imported_refined_baseline$imports)] <- 0
      }
      crude_hit <- imp$baseline_import_volume[imp$fuel_group == "crude"]
      if (length(crude_hit) > 0) {
        benchmark$crude_imports <- as.numeric(crude_hit[1])
        refinery$imported_crude_baseline <- benchmark$crude_imports
      }
    }
    if (nrow(calibrated$fuel_coefficients) > 0) {
      benchmark$fuel_coefficients <- calibrated$fuel_coefficients[, c("industry_code", "fuel_group", "fuel_coefficient")]
    }
  }

  scenario <- build_scenario_inputs(
    year = year,
    crude_import_restriction = crude_import_restriction,
    gasoline_import_restriction = gasoline_import_restriction,
    diesel_import_restriction = diesel_import_restriction,
    jet_import_restriction = jet_import_restriction,
    sector_restraint = sector_restraint,
    rationing_rule = rationing_rule,
    priority_weights = priority_weights,
    options = options
  )

  period_schedule <- build_period_schedule(
    periods = options$periods,
    period_constraints = options$period_constraints,
    crude_import_restriction = crude_import_restriction,
    gasoline_import_restriction = gasoline_import_restriction,
    diesel_import_restriction = diesel_import_restriction,
    jet_import_restriction = jet_import_restriction,
    default_period_scale = options$period_scale
  )

  if (!is.null(period_schedule)) {
    scenario$period_schedule <- period_schedule
    result <- run_multi_period_scenario(benchmark, refinery, scenario, options)
    last_period <- tail(result$period_results, 1)[[1]]
    macro_impacts <- last_period$macro_impacts
    summary_tables <- create_summary_tables(last_period, macro_impacts = macro_impacts)
    plots <- create_plots(last_period, options)
  } else {
    result <- solve_scenario(benchmark, refinery, scenario, options)
    macro_impacts <- compute_macro_impacts(result, benchmark, options)
    summary_tables <- create_summary_tables(result, macro_impacts = macro_impacts)
    plots <- create_plots(result, options)
  }
  export_reporting(summary_tables, plots, options)

  if (isTRUE(options$diagnostics)) {
    message("Benchmark year: ", year)
    message("Data sources loaded: ", paste(basename(data$data_sources$path), collapse = ", "))
    message("Fuel mappings: ", paste(unique(benchmark$fuel_supply$fuel_group), collapse = ", "))
    message("Household treatment assumption: ", options$household_treatment)
    message("Refinery calibration method: ", refinery$method)
    message("Rationing rule: ", rationing_rule)
    message("Calibrated parameter artifacts used: ", isTRUE(calibrated$used))
    target_row <- macro_impacts[macro_impacts$metric == "gdp_decline_target_met", , drop = FALSE]
    if (nrow(target_row) == 1) {
      target_val <- macro_impacts$value[macro_impacts$metric == "gdp_decline_target_pct"][1]
      gap_val <- macro_impacts$value[macro_impacts$metric == "gdp_decline_gap_pct"][1]
      if (target_row$value[1] >= 0.5) {
        message("GDP decline target met (target ", round(100 * target_val, 2), "%, gap ", round(100 * gap_val, 2), " pp).")
      } else {
        warning("GDP decline target breached (target ", round(100 * target_val, 2), "%, gap ", round(100 * gap_val, 2), " pp).", call. = FALSE)
      }
    }
    if (!is.null(period_schedule)) {
      message("Periods simulated: ", nrow(period_schedule))
      message("Refinery ramp rate: ", options$refinery_ramp_rate)
    }
  }

  if (!is.null(period_schedule)) {
    return(structure(
      list(
        baseline_data = list(
          raw = data,
          benchmark = benchmark,
        refinery = refinery
      ),
      scenario_inputs = scenario,
      calibrated_parameters = calibrated,
      period_schedule = period_schedule,
        period_results = result$period_results,
        fuel_supply_path = result$fuel_supply_path,
        sectoral_allocation_path = result$sectoral_allocation_path,
        industry_output_path = result$industry_output_path,
        household_path = result$household_path,
        macro_path = result$macro_path,
        final_state = result$final_state,
        macro_impacts = macro_impacts,
        fuel_supply_changes = tail(result$period_results, 1)[[1]]$fuel_supply_changes,
        sectoral_fuel_allocation = tail(result$period_results, 1)[[1]]$sectoral_fuel_allocation,
        industry_output_impacts = tail(result$period_results, 1)[[1]]$industry_output_impacts,
        household_impacts = tail(result$period_results, 1)[[1]]$household_impacts,
        reporting = list(
          summary_tables = summary_tables,
          plots = plots
        )
      ),
      class = "fuel_restriction_scenario"
    ))
  }

  structure(
    list(
      baseline_data = list(
        raw = data,
        benchmark = benchmark,
        refinery = refinery
      ),
      scenario_inputs = scenario,
      calibrated_parameters = calibrated,
      macro_impacts = macro_impacts,
      fuel_supply_changes = result$fuel_supply_changes,
      sectoral_fuel_allocation = result$sectoral_fuel_allocation,
      industry_output_impacts = result$industry_output_impacts,
      household_impacts = result$household_impacts,
      reporting = list(
        summary_tables = summary_tables,
        plots = plots
      )
    ),
    class = "fuel_restriction_scenario"
  )
}
