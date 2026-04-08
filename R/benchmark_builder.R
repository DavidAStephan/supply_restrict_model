#' @keywords internal
extract_calibration_value <- function(petroleum_calibration, item) {
  hit <- petroleum_calibration$value[petroleum_calibration$item == item]
  if (length(hit) == 0) {
    return(NA_real_)
  }
  as.numeric(hit[1])
}

#' @keywords internal
build_benchmark <- function(data, crosswalks, year, options) {
  supply <- merge(data$supply, crosswalks$products, by = "product_code", all.x = TRUE, sort = FALSE)
  use_intermediate <- merge(data$use_intermediate, crosswalks$products, by = "product_code", all.x = TRUE, sort = FALSE)
  use_intermediate <- merge(use_intermediate, crosswalks$industries, by = "industry_code", all.x = TRUE, sort = FALSE)
  use_final <- merge(data$use_final, crosswalks$products, by = "product_code", all.x = TRUE, sort = FALSE)
  industry_output <- merge(data$industry_output, crosswalks$industries, by = "industry_code", all.x = TRUE, sort = FALSE)

  supply$total_supply <- supply$domestic_output + supply$imports
  intermediate_totals <- stats::aggregate(value ~ product_code, use_intermediate, sum)
  final_totals <- stats::aggregate(value ~ product_code, use_final, sum)
  balance <- merge(supply[, c("product_code", "product_name", "total_supply")], intermediate_totals, by = "product_code", all.x = TRUE)
  names(balance)[names(balance) == "value"] <- "intermediate_use"
  balance <- merge(balance, final_totals, by = "product_code", all.x = TRUE)
  names(balance)[names(balance) == "value"] <- "final_use"
  balance$intermediate_use[is.na(balance$intermediate_use)] <- 0
  balance$final_use[is.na(balance$final_use)] <- 0
  balance$total_use <- balance$intermediate_use + balance$final_use
  balance$gap <- balance$total_supply - balance$total_use

  bad_balance <- balance[abs(balance$gap) > options$tolerance, , drop = FALSE]
  assert_that(nrow(bad_balance) == 0, "Supply-use balance check failed for one or more products.")

  fuel_supply <- supply[tolower(supply$role) %in% c("fuel", "refined_other"), , drop = FALSE]
  crude_supply <- supply[tolower(supply$role) == "crude_input", , drop = FALSE]

  crude_imports <- extract_calibration_value(data$petroleum_calibration, "crude_imports")
  if (is.na(crude_imports)) {
    warning("Assumption imposed: crude_imports not found in petroleum_calibration; using supply table imports for crude.", call. = FALSE)
    crude_imports <- sum(crude_supply$imports, na.rm = TRUE)
  }
  crude_input <- extract_calibration_value(data$petroleum_calibration, "refinery_crude_input")
  if (is.na(crude_input)) {
    warning("Assumption imposed: refinery_crude_input not found in petroleum_calibration; using crude intermediate use by refining industry.", call. = FALSE)
    crude_input <- sum(use_intermediate$value[
      use_intermediate$product_code %in% crosswalks$crude_products &
        use_intermediate$industry_code == crosswalks$refining_industry
    ], na.rm = TRUE)
  }
  domestic_crude <- max(crude_input - crude_imports, 0)

  fuel_claims_industry <- use_intermediate[tolower(use_intermediate$role) %in% c("fuel", "refined_other"), , drop = FALSE]
  fuel_claims_industry$claimant_type <- "industry"
  fuel_claims_industry$claimant_id <- fuel_claims_industry$industry_code
  fuel_claims_industry$industry_code <- fuel_claims_industry$industry_code
  fuel_claims_industry$claimant_label <- coalesce_chr(fuel_claims_industry$display_group, fuel_claims_industry$industry_name)
  fuel_claims_industry$use_category <- "intermediate"
  fuel_claims_industry$allocation_group <- ifelse(
    tolower(fuel_claims_industry$allocation_group) == "aviation",
    "aviation",
    "industry"
  )

  fuel_claims_final <- use_final[tolower(use_final$role) %in% c("fuel", "refined_other"), , drop = FALSE]
  fuel_claims_final$claimant_type <- "final"
  fuel_claims_final$claimant_id <- fuel_claims_final$use_category
  fuel_claims_final$industry_code <- NA_character_
  fuel_claims_final$claimant_label <- fuel_claims_final$use_category
  fuel_claims_final$allocation_group <- ifelse(
    fuel_claims_final$use_category == "households",
    "households",
    fuel_claims_final$use_category
  )

  fuel_claims <- rbind(
    fuel_claims_industry[, c(
      "product_code", "product_name", "fuel_group", "claimant_type", "claimant_id",
      "industry_code", "claimant_label", "allocation_group", "use_category", "value"
    )],
    fuel_claims_final[, c(
      "product_code", "product_name", "fuel_group", "claimant_type", "claimant_id",
      "industry_code", "claimant_label", "allocation_group", "use_category", "value"
    )]
  )
  names(fuel_claims)[names(fuel_claims) == "value"] <- "baseline_demand"

  fuel_coefficients <- merge(
    fuel_claims_industry[, c("product_code", "fuel_group", "industry_code", "value")],
    industry_output[, c("industry_code", "gross_output")],
    by = "industry_code",
    all.x = TRUE
  )
  fuel_coefficients$fuel_coefficient <- safe_divide(fuel_coefficients$value, fuel_coefficients$gross_output)

  fuel_supply_group <- stats::aggregate(total_supply ~ fuel_group, fuel_supply, sum)
  fuel_use_group <- stats::aggregate(baseline_demand ~ fuel_group, fuel_claims, sum)
  fuel_reconcile <- merge(fuel_supply_group, fuel_use_group, by = "fuel_group", all = TRUE)
  fuel_reconcile$total_supply[is.na(fuel_reconcile$total_supply)] <- 0
  fuel_reconcile$baseline_demand[is.na(fuel_reconcile$baseline_demand)] <- 0
  fuel_reconcile$gap <- fuel_reconcile$total_supply - fuel_reconcile$baseline_demand
  bad_fuel_reconcile <- fuel_reconcile[abs(fuel_reconcile$gap) > options$tolerance, , drop = FALSE]
  assert_that(
    nrow(bad_fuel_reconcile) == 0,
    "Fuel-group benchmark reconciliation failed: grouped fuel supply and use do not match."
  )

  list(
    year = year,
    supply = supply,
    use_intermediate = use_intermediate,
    use_final = use_final,
    industry_output = industry_output,
    balance = balance,
    fuel_supply = fuel_supply,
    crude_supply = crude_supply,
    crude_imports = crude_imports,
    domestic_crude = domestic_crude,
    crude_input = crude_input,
    fuel_claims = fuel_claims,
    fuel_coefficients = fuel_coefficients,
    fuel_reconciliation = fuel_reconcile,
    crosswalks = crosswalks,
    options = options
  )
}
