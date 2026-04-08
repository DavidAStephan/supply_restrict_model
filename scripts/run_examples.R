root_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

source_files <- c(
  "R/utils.R",
  "R/config.R",
  "R/data_loading.R",
  "R/crosswalks.R",
  "R/benchmark_builder.R",
  "R/refinery_block.R",
  "R/scenario_engine.R",
  "R/solver.R",
  "R/reporting.R",
  "R/macro_reporting.R",
  "R/multi_period.R",
  "R/calibration.R",
  "R/policy_schedule.R",
  "R/run_scenario.R"
)

for (f in source_files) {
  source(file.path(root_dir, f))
}

data_path <- file.path(root_dir, "data", "extdata")

cal <- run_calibration(
  data_path = data_path,
  year = 2023,
  calibrated_path = file.path(data_path, "calibrated")
)

print(cal$output_path)

uniform_20 <- run_scenario(
  data_path = data_path,
  year = 2023,
  crude_import_restriction = 0.20,
  gasoline_import_restriction = 0.20,
  diesel_import_restriction = 0.20,
  jet_import_restriction = 0.20,
  options = list(diagnostics = TRUE)
)

print(uniform_20$macro_impacts)

periods <- paste0("q", 1:9)
period_constraints <- make_period_constraints(
  periods = periods,
  default_crude = 0.20,
  windows = data.frame(
    fuel_group = c("jet", "diesel"),
    from_period = c("q1", "q2"),
    to_period = c("q1", "q9"),
    value = c(0.20, 0.20),
    stringsAsFactors = FALSE
  )
)

validate_schedule(period_constraints)

multi <- run_scenario(
  data_path = data_path,
  year = 2023,
  options = list(
    diagnostics = TRUE,
    periods = periods,
    period_scale = 0.25,
    period_constraints = period_constraints
  )
)

print(head(multi$fuel_supply_path))
print(head(multi$macro_path))

sub_example <- run_scenario(
  data_path = data_path,
  year = 2023,
  crude_import_restriction = 0.20,
  gasoline_import_restriction = 0.20,
  diesel_import_restriction = 0.20,
  jet_import_restriction = 0.20,
  options = list(
    diagnostics = TRUE,
    substitution_settings = list(
      enabled = TRUE,
      max_sub_share = 0.15,
      sub_penalty = 0.20,
      overrides_file = "substitution_overrides.csv"
    )
  )
)

print(sub_example$industry_output_impacts[, c(
  "industry_name",
  "output_loss_pct",
  "output_saved_by_substitution",
  "substitution_used_total"
)])
