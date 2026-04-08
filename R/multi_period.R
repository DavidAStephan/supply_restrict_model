#' @keywords internal
build_period_schedule <- function(
    periods,
    period_constraints,
    crude_import_restriction,
    gasoline_import_restriction,
    diesel_import_restriction,
    jet_import_restriction,
    default_period_scale = 1) {
  if (is.null(periods) || length(periods) == 0) {
    return(NULL)
  }

  if (length(periods) == 1 && is.numeric(periods)) {
    period_labels <- paste0("p", seq_len(as.integer(periods)))
  } else {
    period_labels <- as.character(periods)
  }

  schedule <- data.frame(
    period = period_labels,
    period_scale = rep(default_period_scale, length(period_labels)),
    crude_import_restriction = rep(crude_import_restriction, length(period_labels)),
    gasoline_import_restriction = rep(gasoline_import_restriction, length(period_labels)),
    diesel_import_restriction = rep(diesel_import_restriction, length(period_labels)),
    jet_import_restriction = rep(jet_import_restriction, length(period_labels)),
    stringsAsFactors = FALSE
  )

  if (!is.null(period_constraints) && nrow(period_constraints) > 0) {
    assert_that("period" %in% names(period_constraints),
                "options$period_constraints must contain a 'period' column.")
    pc <- period_constraints
    pc$period <- as.character(pc$period)

    allowed <- c(
      "period_scale",
      "crude_import_restriction",
      "gasoline_import_restriction",
      "diesel_import_restriction",
      "jet_import_restriction"
    )
    for (col in intersect(allowed, names(pc))) {
      for (i in seq_len(nrow(pc))) {
        p <- pc$period[i]
        idx <- which(schedule$period == p)
        if (length(idx) == 0) {
          stop("Unknown period label in options$period_constraints: ", p, ".", call. = FALSE)
        }
        value <- as.numeric(pc[[col]][i])
        if (!is.na(value)) {
          schedule[idx, col] <- value
        }
      }
    }
  }

  for (col in c(
    "crude_import_restriction",
    "gasoline_import_restriction",
    "diesel_import_restriction",
    "jet_import_restriction"
  )) {
    bad <- is.na(schedule[[col]]) | schedule[[col]] < 0 | schedule[[col]] > 1
    assert_that(!any(bad), paste0("Invalid values in period schedule column: ", col, ". Must be in [0,1]."))
  }
  assert_that(all(!is.na(schedule$period_scale) & schedule$period_scale > 0),
              "period_scale must be positive for every period.")

  schedule
}

#' @keywords internal
scale_benchmark_for_period <- function(benchmark, period_scale) {
  b <- benchmark
  b$fuel_claims <- benchmark$fuel_claims
  b$fuel_claims$baseline_demand <- benchmark$fuel_claims$baseline_demand * period_scale
  b$industry_output <- benchmark$industry_output
  b$industry_output$gross_output <- benchmark$industry_output$gross_output * period_scale
  b
}

#' @keywords internal
run_multi_period_scenario <- function(
    benchmark,
    refinery,
    scenario,
    options) {
  schedule <- scenario$period_schedule
  state <- list(
    previous_processed_crude = NA_real_,
    fuel_inventory = stats::setNames(rep(0, nrow(refinery$yields)), refinery$yields$fuel_group)
  )

  period_results <- vector("list", nrow(schedule))
  macro_path_list <- vector("list", nrow(schedule))
  names(period_results) <- schedule$period

  for (i in seq_len(nrow(schedule))) {
    row <- schedule[i, , drop = FALSE]
    b_period <- scale_benchmark_for_period(benchmark, row$period_scale)

    scenario_i <- scenario
    scenario_i$crude_import_restriction <- row$crude_import_restriction
    scenario_i$refined_import_restrictions <- c(
      gasoline = row$gasoline_import_restriction,
      diesel = row$diesel_import_restriction,
      jet = row$jet_import_restriction
    )
    scenario_i$period <- row$period
    scenario_i$period_scale <- row$period_scale

    solved <- solve_scenario(
      benchmark = b_period,
      refinery = refinery,
      scenario = scenario_i,
      options = options,
      state = state
    )

    solved$macro_impacts <- compute_macro_impacts(solved, b_period, options)
    state <- solved$state
    period_results[[i]] <- solved
    macro_i <- solved$macro_impacts
    macro_i$period <- row$period
    macro_path_list[[i]] <- macro_i
  }

  fuel_supply_path <- do.call(rbind, lapply(seq_along(period_results), function(i) {
    res <- period_results[[i]]$fuel_supply_changes
    res$period <- names(period_results)[i]
    res
  }))
  allocation_path <- do.call(rbind, lapply(seq_along(period_results), function(i) {
    res <- period_results[[i]]$sectoral_fuel_allocation
    res$period <- names(period_results)[i]
    res
  }))
  industry_path <- do.call(rbind, lapply(seq_along(period_results), function(i) {
    res <- period_results[[i]]$industry_output_impacts
    res$period <- names(period_results)[i]
    res
  }))
  household_path <- do.call(rbind, lapply(seq_along(period_results), function(i) {
    res <- period_results[[i]]$household_impacts
    if (nrow(res) == 0) {
      return(res)
    }
    res$period <- names(period_results)[i]
    res
  }))
  macro_path <- do.call(rbind, macro_path_list)

  list(
    period_results = period_results,
    fuel_supply_path = fuel_supply_path,
    sectoral_allocation_path = allocation_path,
    industry_output_path = industry_path,
    household_path = household_path,
    macro_path = macro_path,
    final_state = state
  )
}
