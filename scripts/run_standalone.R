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

res <- run_scenario(
  data_path = file.path(root_dir, "data", "extdata"),
  year = 2023,
  options = list(diagnostics = TRUE)
)

print(res$fuel_supply_changes)
print(res$industry_output_impacts)
print(res$household_impacts)
print(res$macro_impacts)
