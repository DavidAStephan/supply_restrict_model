#' @keywords internal
resolve_restraint_factor <- function(claims, sector_restraint, fuel_sector_restraint = NULL) {
  if (length(sector_restraint) == 0) {
    factors <- rep(1, nrow(claims))
  } else {
    factors <- rep(1, nrow(claims))
    nm <- names(sector_restraint)
    if (!is.null(nm)) {
      for (i in seq_along(nm)) {
        key <- nm[i]
        value <- as.numeric(sector_restraint[[i]])
        hit <- claims$allocation_group == key | claims$claimant_id == key | claims$use_category == key
        factors[hit] <- pmin(factors[hit], value)
      }
    }
  }

  if (!is.null(fuel_sector_restraint) && nrow(fuel_sector_restraint) > 0) {
    active_fuel <- as.character(claims$fuel_group[1])
    fuel_rows <- fuel_sector_restraint[
      fuel_sector_restraint$fuel_group %in% c(active_fuel, "*", "all"),
      ,
      drop = FALSE
    ]
    for (i in seq_len(nrow(fuel_rows))) {
      target <- as.character(fuel_rows$target[i])
      value <- as.numeric(fuel_rows$factor[i])
      if (target %in% c("*", "all")) {
        hit <- rep(TRUE, nrow(claims))
      } else {
        hit <- claims$allocation_group == target | claims$claimant_id == target | claims$use_category == target
      }
      factors[hit] <- pmin(factors[hit], value)
    }
  }

  factors
}

#' @keywords internal
resolve_priority_weight <- function(claims, priority_weights) {
  if (is.null(priority_weights) || length(priority_weights) == 0) {
    return(rep(1, nrow(claims)))
  }
  weights <- rep(1, nrow(claims))
  nm <- names(priority_weights)
  if (is.null(nm)) {
    weights <- rep(as.numeric(priority_weights[1]), nrow(claims))
    return(weights)
  }
  for (i in seq_along(nm)) {
    key <- nm[i]
    value <- as.numeric(priority_weights[[i]])
    hit <- claims$allocation_group == key | claims$claimant_id == key | claims$use_category == key
    weights[hit] <- value
  }
  weights
}

#' @keywords internal
allocate_weighted_iterative <- function(demand, supply, weights) {
  n <- length(demand)
  if (n == 0 || supply <= 0) {
    return(rep(0, n))
  }
  demand <- pmax(demand, 0)
  weights <- pmax(weights, 0)
  allocation <- rep(0, n)
  remaining_demand <- demand
  remaining_supply <- supply
  iter <- 0L

  while (remaining_supply > 1e-10 && any(remaining_demand > 1e-10) && iter < 1000L) {
    iter <- iter + 1L
    basis <- weights * remaining_demand
    if (sum(basis) <= 1e-10) {
      basis <- remaining_demand
    }
    proposed <- remaining_supply * basis / sum(basis)
    give <- pmin(remaining_demand, proposed)
    allocation <- allocation + give
    remaining_demand <- demand - allocation
    remaining_supply <- supply - sum(allocation)
  }

  pmin(allocation, demand)
}

#' @keywords internal
allocate_fuel <- function(claims, fuel_supply_row, rationing_rule, sector_restraint, priority_weights, fuel_sector_restraint = NULL) {
  claims$restraint_factor <- resolve_restraint_factor(claims, sector_restraint, fuel_sector_restraint)
  claims$priority_weight <- resolve_priority_weight(claims, priority_weights)
  claims$constrained_demand <- claims$baseline_demand * claims$restraint_factor
  available <- fuel_supply_row$scenario_total_supply[1]
  total_demand <- sum(claims$constrained_demand)

  if (available >= total_demand) {
    claims$allocation <- claims$constrained_demand
  } else if (rationing_rule == "proportional") {
    ratio <- if (total_demand > 0) available / total_demand else 0
    claims$allocation <- claims$constrained_demand * ratio
  } else {
    claims$allocation <- allocate_weighted_iterative(
      demand = claims$constrained_demand,
      supply = available,
      weights = claims$priority_weight
    )
  }

  claims$policy_reduction <- pmax(claims$baseline_demand - claims$constrained_demand, 0)
  claims$scarcity_shortfall <- pmax(claims$constrained_demand - claims$allocation, 0)
  claims$shortfall <- claims$policy_reduction + claims$scarcity_shortfall
  claims$shortfall_pct <- safe_divide(claims$shortfall, claims$baseline_demand)
  claims$is_closure_sink <- FALSE
  claims
}

#' @keywords internal
close_fuel_balance <- function(claims, available_supply, options) {
  if (!isTRUE(options$close_fuel_balance)) {
    return(claims)
  }
  slack <- available_supply - sum(claims$allocation)
  if (slack <= options$tolerance) {
    return(claims)
  }

  closure_row <- claims[1, , drop = FALSE]
  closure_row$claimant_type <- "closure"
  closure_row$claimant_id <- options$closure_sink
  closure_row$industry_code <- NA_character_
  closure_row$claimant_label <- paste0("closure_", options$closure_sink)
  closure_row$allocation_group <- options$closure_sink
  closure_row$use_category <- options$closure_sink
  closure_row$baseline_demand <- 0
  closure_row$restraint_factor <- 1
  closure_row$priority_weight <- 0
  closure_row$constrained_demand <- 0
  closure_row$allocation <- slack
  closure_row$policy_reduction <- 0
  closure_row$scarcity_shortfall <- 0
  closure_row$shortfall <- 0
  closure_row$shortfall_pct <- 0
  closure_row$is_closure_sink <- TRUE

  rbind(claims, closure_row)
}

#' @keywords internal
calculate_supply_changes <- function(refinery, scenario, options, state = NULL) {
  restriction_lookup <- c(
    gasoline = as.numeric(scenario$refined_import_restrictions["gasoline"]),
    diesel = as.numeric(scenario$refined_import_restrictions["diesel"]),
    jet = as.numeric(scenario$refined_import_restrictions["jet"]),
    other_refined = 0
  )

  period_scale <- if (!is.null(scenario$period_scale)) as.numeric(scenario$period_scale) else 1
  imported_crude_baseline <- refinery$imported_crude_baseline * period_scale
  domestic_crude_baseline <- refinery$domestic_crude_baseline * period_scale
  crude_input_baseline <- refinery$crude_input_baseline * period_scale

  imported_crude_after <- imported_crude_baseline * (1 - scenario$crude_import_restriction)
  available_crude <- domestic_crude_baseline + imported_crude_after
  target_processed_crude <- min(available_crude, crude_input_baseline)

  ramp_rate <- if (!is.null(options$refinery_ramp_rate)) as.numeric(options$refinery_ramp_rate) else 1
  ramp_abs <- ramp_rate * crude_input_baseline
  prev_processed <- NA_real_
  if (!is.null(state) && !is.null(state$previous_processed_crude)) {
    prev_processed <- as.numeric(state$previous_processed_crude)
  }
  processed_crude <- target_processed_crude
  if (!is.na(prev_processed)) {
    upper <- prev_processed + ramp_abs
    processed_crude <- min(target_processed_crude, upper)
  }

  supply_changes <- merge(
    refinery$yields,
    refinery$imported_refined_baseline,
    by = "fuel_group",
    all.x = TRUE
  )
  supply_changes <- merge(
    supply_changes,
    refinery$domestic_refined_baseline,
    by = "fuel_group",
    all.x = TRUE
  )
  supply_changes$imports <- supply_changes$imports * period_scale
  supply_changes$domestic_output <- supply_changes$domestic_output * period_scale
  supply_changes$imports[is.na(supply_changes$imports)] <- 0
  supply_changes$domestic_output[is.na(supply_changes$domestic_output)] <- 0
  opening_inventory <- stats::setNames(rep(0, nrow(supply_changes)), supply_changes$fuel_group)
  if (!is.null(state) && !is.null(state$fuel_inventory)) {
    inv <- state$fuel_inventory
    hit <- names(opening_inventory) %in% names(inv)
    opening_inventory[hit] <- as.numeric(inv[names(opening_inventory)[hit]])
  }
  supply_changes$opening_inventory <- as.numeric(opening_inventory[supply_changes$fuel_group])
  supply_changes$baseline_total_supply <- supply_changes$imports + supply_changes$domestic_output + supply_changes$opening_inventory
  supply_changes$scenario_imports <- mapply(
    function(fuel_group, imports) {
      restriction <- restriction_lookup[as.character(fuel_group)]
      if (is.na(restriction)) {
        restriction <- 0
      }
      imports * (1 - restriction)
    },
    supply_changes$fuel_group,
    supply_changes$imports
  )
  supply_changes$scenario_domestic_output <- processed_crude * supply_changes$yield
  supply_changes$scenario_total_supply <- supply_changes$scenario_imports + supply_changes$scenario_domestic_output + supply_changes$opening_inventory
  supply_changes$supply_change <- supply_changes$scenario_total_supply - supply_changes$baseline_total_supply
  supply_changes$supply_change_pct <- safe_divide(
    supply_changes$supply_change,
    supply_changes$baseline_total_supply
  )
  supply_changes$processed_crude <- processed_crude
  supply_changes$imported_crude_after <- imported_crude_after
  supply_changes
}

#' @keywords internal
compute_industry_impacts <- function(benchmark, allocation) {
  industry_alloc <- allocation[allocation$claimant_type == "industry", , drop = FALSE]
  coeffs <- benchmark$fuel_coefficients[, c("industry_code", "fuel_group", "fuel_coefficient")]
  industry_output <- benchmark$industry_output[, c("industry_code", "industry_name", "allocation_group", "display_group", "gross_output")]
  alloc_summary <- stats::aggregate(allocation ~ industry_code + fuel_group, industry_alloc[, c("industry_code", "fuel_group", "allocation")], sum)
  industry_fuel <- merge(coeffs, alloc_summary, by = c("industry_code", "fuel_group"), all.x = TRUE)
  industry_fuel$allocation[is.na(industry_fuel$allocation)] <- 0
  industry_fuel$max_output_from_fuel <- ifelse(
    industry_fuel$fuel_coefficient > 0,
    industry_fuel$allocation / industry_fuel$fuel_coefficient,
    Inf
  )
  industry_fuel <- merge(industry_fuel, industry_output, by = "industry_code", all.x = TRUE)
  industry_fuel$max_output_from_fuel[!is.finite(industry_fuel$max_output_from_fuel)] <- industry_fuel$gross_output[!is.finite(industry_fuel$max_output_from_fuel)]
  industry_fuel$required_baseline_fuel <- industry_fuel$fuel_coefficient * industry_fuel$gross_output
  industry_fuel$baseline_shortfall <- pmax(industry_fuel$required_baseline_fuel - industry_fuel$allocation, 0)
  industry_fuel$substitution_cap <- 0
  industry_fuel$substitution_used <- 0
  industry_fuel$effective_allocation <- industry_fuel$allocation
  industry_fuel$max_output_from_fuel_sub <- industry_fuel$max_output_from_fuel
  industry_fuel$sub_max_share <- 0
  industry_fuel$sub_penalty <- 0

  split_by_industry <- split(industry_fuel, industry_fuel$industry_code)
  impact_rows <- lapply(split_by_industry, function(df) {
    binding_idx <- which.min(df$max_output_from_fuel_sub)
    constrained_output <- min(df$gross_output[1], df$max_output_from_fuel_sub[binding_idx])
    constrained_output_nosub <- min(df$gross_output[1], min(df$max_output_from_fuel))
    data.frame(
      industry_code = df$industry_code[1],
      industry_name = df$industry_name[1],
      allocation_group = df$allocation_group[1],
      baseline_output = df$gross_output[1],
      constrained_output = constrained_output,
      constrained_output_nosub = constrained_output_nosub,
      output_loss = df$gross_output[1] - constrained_output,
      output_loss_pct = safe_divide(df$gross_output[1] - constrained_output, df$gross_output[1]),
      output_saved_by_substitution = constrained_output - constrained_output_nosub,
      substitution_used_total = sum(df$substitution_used, na.rm = TRUE),
      binding_fuel = df$fuel_group[binding_idx],
      stringsAsFactors = FALSE
    )
  })

  impacts <- do.call(rbind, impact_rows)
  impacts[order(-impacts$output_loss_pct, impacts$industry_name), , drop = FALSE]
}

#' @keywords internal
apply_substitution_to_industry_fuel <- function(industry_fuel, options) {
  settings <- options$substitution_settings
  enabled <- !is.null(settings) && isTRUE(settings$enabled)
  if (!enabled) {
    return(industry_fuel)
  }

  default_share <- if (!is.null(settings$max_sub_share)) as.numeric(settings$max_sub_share) else 0
  default_penalty <- if (!is.null(settings$sub_penalty)) as.numeric(settings$sub_penalty) else 0

  industry_fuel$sub_max_share <- default_share
  industry_fuel$sub_penalty <- default_penalty

  overrides <- settings$by_industry_fuel
  if (!is.null(overrides) && nrow(overrides) > 0) {
    for (i in seq_len(nrow(overrides))) {
      hit <- industry_fuel$industry_code == as.character(overrides$industry_code[i]) &
        industry_fuel$fuel_group == as.character(overrides$fuel_group[i])
      industry_fuel$sub_max_share[hit] <- as.numeric(overrides$max_sub_share[i])
      industry_fuel$sub_penalty[hit] <- as.numeric(overrides$sub_penalty[i])
    }
  }

  industry_fuel$substitution_cap <- industry_fuel$sub_max_share * industry_fuel$required_baseline_fuel
  industry_fuel$substitution_used <- pmin(industry_fuel$baseline_shortfall, industry_fuel$substitution_cap)
  industry_fuel$effective_allocation <- industry_fuel$allocation +
    (1 - industry_fuel$sub_penalty) * industry_fuel$substitution_used
  industry_fuel$max_output_from_fuel_sub <- ifelse(
    industry_fuel$fuel_coefficient > 0,
    industry_fuel$effective_allocation / industry_fuel$fuel_coefficient,
    industry_fuel$gross_output
  )
  industry_fuel$max_output_from_fuel_sub[!is.finite(industry_fuel$max_output_from_fuel_sub)] <- industry_fuel$gross_output[!is.finite(industry_fuel$max_output_from_fuel_sub)]

  industry_fuel
}

#' @keywords internal
compute_household_impacts <- function(allocation) {
  household <- allocation[allocation$allocation_group == "households", , drop = FALSE]
  if (nrow(household) == 0) {
    return(data.frame())
  }
  stats::aggregate(
    cbind(baseline_demand, allocation, shortfall) ~ fuel_group,
    household[, c("fuel_group", "baseline_demand", "allocation", "shortfall")],
    sum
  )
}

#' @keywords internal
solve_scenario <- function(benchmark, refinery, scenario, options, state = NULL) {
  fuel_supply_changes <- calculate_supply_changes(refinery, scenario, options, state)
  fuels <- unique(benchmark$fuel_claims$fuel_group)

  allocation_list <- lapply(fuels, function(fuel) {
    claims <- benchmark$fuel_claims[benchmark$fuel_claims$fuel_group == fuel, , drop = FALSE]
    supply_row <- fuel_supply_changes[fuel_supply_changes$fuel_group == fuel, , drop = FALSE]
    allocate_fuel(
      claims = claims,
      fuel_supply_row = supply_row,
      rationing_rule = scenario$rationing_rule,
      sector_restraint = scenario$sector_restraint,
      priority_weights = scenario$priority_weights,
      fuel_sector_restraint = scenario$options$fuel_sector_restraint
    ) |>
      close_fuel_balance(
        available_supply = supply_row$scenario_total_supply[1],
        options = options
      )
  })

  allocation <- do.call(rbind, allocation_list)
  industry_impacts <- compute_industry_impacts_with_options(benchmark, allocation, options)
  household_impacts <- compute_household_impacts(allocation)

  next_inventory <- stats::setNames(rep(0, nrow(fuel_supply_changes)), fuel_supply_changes$fuel_group)
  if (isTRUE(options$close_fuel_balance) && identical(options$closure_sink, "inventory")) {
    inv_rows <- allocation[allocation$is_closure_sink & allocation$allocation_group == "inventory", , drop = FALSE]
    if (nrow(inv_rows) > 0) {
      inv_sum <- stats::aggregate(allocation ~ fuel_group, inv_rows[, c("fuel_group", "allocation")], sum)
      next_inventory[inv_sum$fuel_group] <- inv_sum$allocation
    }
  }
  next_state <- list(
    previous_processed_crude = fuel_supply_changes$processed_crude[1],
    fuel_inventory = next_inventory
  )

  list(
    fuel_supply_changes = fuel_supply_changes,
    sectoral_fuel_allocation = allocation,
    industry_output_impacts = industry_impacts,
    household_impacts = household_impacts,
    state = next_state
  )
}

#' @keywords internal
compute_industry_impacts_with_options <- function(benchmark, allocation, options) {
  industry_alloc <- allocation[allocation$claimant_type == "industry", , drop = FALSE]
  coeffs <- benchmark$fuel_coefficients[, c("industry_code", "fuel_group", "fuel_coefficient")]
  industry_output <- benchmark$industry_output[, c("industry_code", "industry_name", "allocation_group", "display_group", "gross_output")]
  alloc_summary <- stats::aggregate(allocation ~ industry_code + fuel_group, industry_alloc[, c("industry_code", "fuel_group", "allocation")], sum)
  industry_fuel <- merge(coeffs, alloc_summary, by = c("industry_code", "fuel_group"), all.x = TRUE)
  industry_fuel$allocation[is.na(industry_fuel$allocation)] <- 0
  industry_fuel$max_output_from_fuel <- ifelse(
    industry_fuel$fuel_coefficient > 0,
    industry_fuel$allocation / industry_fuel$fuel_coefficient,
    Inf
  )
  industry_fuel <- merge(industry_fuel, industry_output, by = "industry_code", all.x = TRUE)
  industry_fuel$max_output_from_fuel[!is.finite(industry_fuel$max_output_from_fuel)] <- industry_fuel$gross_output[!is.finite(industry_fuel$max_output_from_fuel)]
  industry_fuel$required_baseline_fuel <- industry_fuel$fuel_coefficient * industry_fuel$gross_output
  industry_fuel$baseline_shortfall <- pmax(industry_fuel$required_baseline_fuel - industry_fuel$allocation, 0)
  industry_fuel$substitution_cap <- 0
  industry_fuel$substitution_used <- 0
  industry_fuel$effective_allocation <- industry_fuel$allocation
  industry_fuel$max_output_from_fuel_sub <- industry_fuel$max_output_from_fuel
  industry_fuel$sub_max_share <- 0
  industry_fuel$sub_penalty <- 0

  industry_fuel <- apply_substitution_to_industry_fuel(industry_fuel, options)

  split_by_industry <- split(industry_fuel, industry_fuel$industry_code)
  impact_rows <- lapply(split_by_industry, function(df) {
    binding_idx <- which.min(df$max_output_from_fuel_sub)
    constrained_output <- min(df$gross_output[1], df$max_output_from_fuel_sub[binding_idx])
    constrained_output_nosub <- min(df$gross_output[1], min(df$max_output_from_fuel))
    data.frame(
      industry_code = df$industry_code[1],
      industry_name = df$industry_name[1],
      allocation_group = df$allocation_group[1],
      baseline_output = df$gross_output[1],
      constrained_output = constrained_output,
      constrained_output_nosub = constrained_output_nosub,
      output_loss = df$gross_output[1] - constrained_output,
      output_loss_pct = safe_divide(df$gross_output[1] - constrained_output, df$gross_output[1]),
      output_saved_by_substitution = constrained_output - constrained_output_nosub,
      substitution_used_total = sum(df$substitution_used, na.rm = TRUE),
      binding_fuel = df$fuel_group[binding_idx],
      stringsAsFactors = FALSE
    )
  })

  impacts <- do.call(rbind, impact_rows)
  impacts[order(-impacts$output_loss_pct, impacts$industry_name), , drop = FALSE]
}
