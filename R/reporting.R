#' @keywords internal
create_summary_tables <- function(result, macro_impacts = NULL) {
  allocation <- result$sectoral_fuel_allocation
  sector_summary <- stats::aggregate(
    cbind(baseline_demand, allocation, policy_reduction, scarcity_shortfall, shortfall) ~ fuel_group + allocation_group,
    allocation[, c("fuel_group", "allocation_group", "baseline_demand", "allocation", "policy_reduction", "scarcity_shortfall", "shortfall")],
    sum
  )

  decomposition <- stats::aggregate(
    cbind(policy_reduction, scarcity_shortfall, shortfall) ~ fuel_group,
    allocation[, c("fuel_group", "policy_reduction", "scarcity_shortfall", "shortfall")],
    sum
  )

  list(
    fuel_supply = result$fuel_supply_changes,
    sector_allocation = sector_summary,
    shortfall_decomposition = decomposition,
    macro_impacts = macro_impacts,
    industry_impacts = result$industry_output_impacts,
    household_impacts = result$household_impacts
  )
}

#' @keywords internal
create_plots <- function(result, options) {
  if (!isTRUE(options$produce_plots) || !requireNamespace("ggplot2", quietly = TRUE)) {
    return(list())
  }

  fuel_supply <- result$fuel_supply_changes
  industry_impacts <- result$industry_output_impacts

  plot_supply <- ggplot2::ggplot(
    fuel_supply,
    ggplot2::aes(x = fuel_group, y = scenario_total_supply, fill = fuel_group)
  ) +
    ggplot2::geom_col() +
    ggplot2::geom_point(ggplot2::aes(y = baseline_total_supply), color = "black", size = 2) +
    ggplot2::labs(title = "Fuel supply after restrictions", x = NULL, y = "Supply") +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "none")

  plot_output <- ggplot2::ggplot(
    industry_impacts,
    ggplot2::aes(x = reorder(industry_name, -output_loss_pct), y = output_loss_pct, fill = binding_fuel)
  ) +
    ggplot2::geom_col() +
    ggplot2::labs(title = "Industry output loss from fuel bottlenecks", x = NULL, y = "Output loss share") +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))

  list(fuel_supply = plot_supply, industry_output = plot_output)
}

#' @keywords internal
export_reporting <- function(summary_tables, plots, options) {
  if (!isTRUE(options$export_outputs) || is.null(options$output_path)) {
    return(invisible(NULL))
  }

  dir.create(options$output_path, recursive = TRUE, showWarnings = FALSE)

  utils::write.csv(summary_tables$fuel_supply, file.path(options$output_path, "fuel_supply_changes.csv"), row.names = FALSE)
  utils::write.csv(summary_tables$sector_allocation, file.path(options$output_path, "sectoral_fuel_allocation.csv"), row.names = FALSE)
  utils::write.csv(summary_tables$shortfall_decomposition, file.path(options$output_path, "shortfall_decomposition.csv"), row.names = FALSE)
  if (!is.null(summary_tables$macro_impacts)) {
    utils::write.csv(summary_tables$macro_impacts, file.path(options$output_path, "macro_impacts.csv"), row.names = FALSE)
  }
  utils::write.csv(summary_tables$industry_impacts, file.path(options$output_path, "industry_output_impacts.csv"), row.names = FALSE)
  utils::write.csv(summary_tables$household_impacts, file.path(options$output_path, "household_impacts.csv"), row.names = FALSE)

  if (length(plots) > 0 && requireNamespace("ggplot2", quietly = TRUE)) {
    ggplot2::ggsave(file.path(options$output_path, "fuel_supply.png"), plots$fuel_supply, width = 8, height = 5)
    ggplot2::ggsave(file.path(options$output_path, "industry_output.png"), plots$industry_output, width = 8, height = 5)
  }
}
