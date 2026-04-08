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

baseline <- run_scenario(
  data_path = data_path,
  year = 2023,
  options = list(diagnostics = FALSE)
)

stopifnot(all(abs(baseline$fuel_supply_changes$supply_change) < 1e-8))
stopifnot(all(abs(baseline$sectoral_fuel_allocation$shortfall) < 1e-8))

mild <- run_scenario(
  data_path = data_path,
  year = 2023,
  diesel_import_restriction = 0.10,
  options = list(diagnostics = FALSE)
)
severe <- run_scenario(
  data_path = data_path,
  year = 2023,
  diesel_import_restriction = 0.30,
  options = list(diagnostics = FALSE)
)

stopifnot(sum(severe$industry_output_impacts$output_loss) >= sum(mild$industry_output_impacts$output_loss))
stopifnot(all(severe$sectoral_fuel_allocation$allocation >= -1e-10))

cat("Standalone validation checks passed.\n")
