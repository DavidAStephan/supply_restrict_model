#' @keywords internal
validate_scenario_inputs <- function(
    crude_import_restriction,
    gasoline_import_restriction,
    diesel_import_restriction,
    jet_import_restriction,
    rationing_rule,
    sector_restraint,
    priority_weights,
    fuel_sector_restraint = NULL,
    periods = NULL,
    period_constraints = NULL,
    period_scale = 1,
    refinery_ramp_rate = 1,
    quarter = NULL) {
  assert_in_range(crude_import_restriction, name = "crude_import_restriction")
  assert_in_range(gasoline_import_restriction, name = "gasoline_import_restriction")
  assert_in_range(diesel_import_restriction, name = "diesel_import_restriction")
  assert_in_range(jet_import_restriction, name = "jet_import_restriction")
  assert_that(rationing_rule %in% c("proportional", "priority_weighted"),
              "rationing_rule must be either 'proportional' or 'priority_weighted'.")
  if (length(sector_restraint) > 0) {
    restraint_values <- unlist(sector_restraint, use.names = FALSE)
    assert_that(all(is.finite(restraint_values)), "sector_restraint values must be numeric.")
    assert_that(all(restraint_values >= 0 & restraint_values <= 1), "sector_restraint values must lie between 0 and 1.")
  }
  if (!is.null(priority_weights)) {
    assert_that(is.numeric(priority_weights), "priority_weights must be numeric when supplied.")
    assert_that(all(priority_weights >= 0), "priority_weights must be non-negative.")
  }
  if (!is.null(fuel_sector_restraint)) {
    assert_that(is.data.frame(fuel_sector_restraint), "options$fuel_sector_restraint must be a data.frame when supplied.")
    required_cols <- c("fuel_group", "target", "factor")
    assert_that(all(required_cols %in% names(fuel_sector_restraint)),
                "options$fuel_sector_restraint must include columns: fuel_group, target, factor.")
    assert_that(all(is.finite(as.numeric(fuel_sector_restraint$factor))),
                "options$fuel_sector_restraint$factor must be numeric.")
    assert_that(all(as.numeric(fuel_sector_restraint$factor) >= 0 & as.numeric(fuel_sector_restraint$factor) <= 1),
                "options$fuel_sector_restraint$factor must lie between 0 and 1.")
  }
  assert_that(is.numeric(period_scale) && length(period_scale) == 1L && period_scale > 0,
              "options$period_scale must be a positive numeric scalar.")
  assert_that(is.numeric(refinery_ramp_rate) && length(refinery_ramp_rate) == 1L && refinery_ramp_rate >= 0,
              "options$refinery_ramp_rate must be a non-negative numeric scalar.")
  if (!is.null(periods)) {
    assert_that(length(periods) >= 1, "options$periods must have at least one period when supplied.")
  }
  if (!is.null(period_constraints)) {
    assert_that(is.data.frame(period_constraints), "options$period_constraints must be a data.frame when supplied.")
    assert_that("period" %in% names(period_constraints),
                "options$period_constraints must include a 'period' column.")
  }
  if (!is.null(quarter)) {
    assert_that(length(quarter) == 1, "options$quarter must be length 1 when supplied.")
  }
}

#' @keywords internal
build_scenario_inputs <- function(
    year,
    crude_import_restriction,
    gasoline_import_restriction,
    diesel_import_restriction,
    jet_import_restriction,
    sector_restraint,
    rationing_rule,
    priority_weights,
    options) {
  list(
    year = year,
    crude_import_restriction = crude_import_restriction,
    refined_import_restrictions = c(
      gasoline = gasoline_import_restriction,
      diesel = diesel_import_restriction,
      jet = jet_import_restriction
    ),
    sector_restraint = sector_restraint,
    rationing_rule = rationing_rule,
    priority_weights = priority_weights,
    options = options
  )
}
