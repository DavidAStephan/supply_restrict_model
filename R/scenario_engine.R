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
    quarter = NULL,
    substitution_settings = NULL) {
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
  if (!is.null(substitution_settings)) {
    assert_that(is.list(substitution_settings), "options$substitution_settings must be a list.")
    if (!is.null(substitution_settings$enabled)) {
      assert_that(is.logical(substitution_settings$enabled) && length(substitution_settings$enabled) == 1,
                  "options$substitution_settings$enabled must be TRUE/FALSE.")
    }
    if (!is.null(substitution_settings$max_sub_share)) {
      ms <- as.numeric(substitution_settings$max_sub_share)
      assert_that(length(ms) == 1 && is.finite(ms) && ms >= 0 && ms <= 1,
                  "options$substitution_settings$max_sub_share must be in [0,1].")
    }
    if (!is.null(substitution_settings$sub_penalty)) {
      sp <- as.numeric(substitution_settings$sub_penalty)
      assert_that(length(sp) == 1 && is.finite(sp) && sp >= 0 && sp <= 1,
                  "options$substitution_settings$sub_penalty must be in [0,1].")
    }
    if (!is.null(substitution_settings$by_industry_fuel)) {
      bf <- substitution_settings$by_industry_fuel
      assert_that(is.data.frame(bf), "options$substitution_settings$by_industry_fuel must be a data.frame.")
      req <- c("industry_code", "fuel_group", "max_sub_share", "sub_penalty")
      assert_that(all(req %in% names(bf)),
                  "by_industry_fuel must contain columns: industry_code, fuel_group, max_sub_share, sub_penalty.")
      assert_that(all(is.finite(as.numeric(bf$max_sub_share)) & as.numeric(bf$max_sub_share) >= 0 & as.numeric(bf$max_sub_share) <= 1),
                  "by_industry_fuel$max_sub_share must be in [0,1].")
      assert_that(all(is.finite(as.numeric(bf$sub_penalty)) & as.numeric(bf$sub_penalty) >= 0 & as.numeric(bf$sub_penalty) <= 1),
                  "by_industry_fuel$sub_penalty must be in [0,1].")
    }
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
