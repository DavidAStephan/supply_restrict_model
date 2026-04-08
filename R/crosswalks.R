#' @keywords internal
build_crosswalks <- function(data, options) {
  product_mapping <- data$product_mapping
  industry_mapping <- data$industry_mapping

  assert_that(all(c("product_code", "fuel_group", "role") %in% names(product_mapping)),
              "product_mapping must contain product_code, fuel_group, and role.")
  assert_that(all(c("industry_code", "allocation_group") %in% names(industry_mapping)),
              "industry_mapping must contain industry_code and allocation_group.")

  products <- merge(data$products, product_mapping, by = "product_code", all.x = TRUE, sort = FALSE)
  industries <- merge(data$industries, industry_mapping, by = "industry_code", all.x = TRUE, sort = FALSE)

  refining_codes <- industries$industry_code[tolower(industries$allocation_group) == "refinery"]
  aviation_codes <- industries$industry_code[tolower(industries$allocation_group) == "aviation"]
  crude_codes <- products$product_code[tolower(products$role) == "crude_input"]
  fuel_codes <- products$product_code[tolower(products$role) %in% c("fuel", "refined_other")]

  assert_that(length(refining_codes) >= 1, "At least one refining industry must be identified in industry_mapping.")
  assert_that(length(crude_codes) >= 1, "At least one crude input product must be identified in product_mapping.")

  list(
    products = products,
    industries = industries,
    refining_industry = refining_codes[1],
    aviation_industries = aviation_codes,
    crude_products = crude_codes,
    fuel_products = fuel_codes
  )
}
