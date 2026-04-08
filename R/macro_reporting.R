#' @keywords internal
resolve_weight_vector <- function(keys, provided_weights, default = 1) {
  out <- rep(default, length(keys))
  names(out) <- keys
  if (is.null(provided_weights) || length(provided_weights) == 0) {
    return(out)
  }
  nm <- names(provided_weights)
  if (is.null(nm)) {
    out[] <- as.numeric(provided_weights[1])
    return(out)
  }
  hit <- names(out) %in% nm
  out[hit] <- as.numeric(provided_weights[names(out)[hit]])
  out
}

#' @keywords internal
compute_macro_impacts <- function(result, benchmark, options) {
  settings <- options$macro_settings
  pressure_scale <- if (!is.null(settings$pressure_scale)) as.numeric(settings$pressure_scale) else 100

  industry <- result$industry_output_impacts
  gdp_baseline <- sum(industry$baseline_output, na.rm = TRUE)
  gdp_loss <- sum(industry$output_loss, na.rm = TRUE)
  gdp_loss_pct <- safe_divide(gdp_loss, gdp_baseline)

  emp_weights <- resolve_weight_vector(
    keys = industry$industry_code,
    provided_weights = settings$employment_intensity,
    default = 1
  )
  employment_baseline <- sum(industry$baseline_output * emp_weights, na.rm = TRUE)
  employment_loss <- sum(industry$output_loss * emp_weights, na.rm = TRUE)
  employment_loss_pct <- safe_divide(employment_loss, employment_baseline)

  household <- result$household_impacts
  if (nrow(household) == 0) {
    cpi_pressure <- 0
  } else {
    hh_pct <- safe_divide(household$shortfall, household$baseline_demand)
    cpi_weights <- resolve_weight_vector(
      keys = household$fuel_group,
      provided_weights = settings$cpi_fuel_weights,
      default = 0
    )
    if (sum(cpi_weights) <= 0) {
      cpi_weights[] <- 1
    }
    cpi_pressure <- pressure_scale * sum(hh_pct * cpi_weights) / sum(cpi_weights)
  }

  freight_weights <- resolve_weight_vector(
    keys = industry$industry_code,
    provided_weights = settings$freight_sector_weights,
    default = 0
  )
  if (sum(freight_weights) <= 0) {
    freight_pressure <- 0
  } else {
    freight_pressure <- pressure_scale * sum(industry$output_loss_pct * freight_weights) / sum(freight_weights)
  }

  macro <- data.frame(
    metric = c(
      "gdp_proxy_baseline",
      "gdp_proxy_loss",
      "gdp_proxy_loss_pct",
      "employment_proxy_baseline",
      "employment_proxy_loss",
      "employment_proxy_loss_pct",
      "cpi_fuel_pressure_index",
      "freight_pressure_index"
    ),
    value = c(
      gdp_baseline,
      gdp_loss,
      gdp_loss_pct,
      employment_baseline,
      employment_loss,
      employment_loss_pct,
      cpi_pressure,
      freight_pressure
    ),
    stringsAsFactors = FALSE
  )

  target <- settings$gdp_decline_target_pct
  if (!is.null(target) && !is.na(target)) {
    target <- as.numeric(target)
    assert_that(is.finite(target) && target >= 0,
                "options$macro_settings$gdp_decline_target_pct must be a non-negative number.")
    target_frac <- if (target > 1) target / 100 else target
    gap <- gdp_loss_pct - target_frac
    met <- as.numeric(gdp_loss_pct <= target_frac)
    target_rows <- data.frame(
      metric = c(
        "gdp_decline_target_pct",
        "gdp_decline_gap_pct",
        "gdp_decline_target_met"
      ),
      value = c(target_frac, gap, met),
      stringsAsFactors = FALSE
    )
    macro <- rbind(macro, target_rows)
  }

  macro
}
