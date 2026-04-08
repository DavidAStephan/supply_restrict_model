# Supply Restriction Model (Standalone R)

This repository is a standalone R modelling project (not an installable package).

## Structure

- `R/`: reusable helper/model functions
- `data/extdata/`: example input tables
- `scripts/`: runnable entry scripts

## Run (no package install)

From the repo root:

```r
source("scripts/run_standalone.R")
```

This loads all helper files and runs a baseline scenario.

## Key scripts

- `scripts/run_standalone.R`: load all functions and run a simple scenario
- `scripts/run_examples.R`: run policy examples including multi-period schedules
- `scripts/validate_standalone.R`: run core validation checks in standalone mode

## Notes on dependencies

- Core model logic uses base R.
- `readxl` is only needed when your input files are Excel (`.xlsx`/`.xls`).
- `ggplot2` is optional for plotting helpers.

## Optional Partial Substitution

By default, substitution is disabled and the model uses strict bottlenecks.
You can enable partial substitution with sector/fuel settings:

- edit `data/extdata/substitution_overrides.csv` for analyst-controlled overrides
- when enabled, the model auto-loads that file by default (`overrides_file`)

```r
source("scripts/run_standalone.R") # or source R files manually

res_sub <- run_scenario(
  data_path = file.path(getwd(), "data", "extdata"),
  year = 2023,
  crude_import_restriction = 0.20,
  gasoline_import_restriction = 0.20,
  diesel_import_restriction = 0.20,
  jet_import_restriction = 0.20,
  options = list(
    diagnostics = FALSE,
    substitution_settings = list(
      enabled = TRUE,
      max_sub_share = 0.15,   # fallback default
      sub_penalty = 0.20,     # fallback default
      overrides_file = "substitution_overrides.csv"
    )
  )
)

res_sub$industry_output_impacts[, c(
  "industry_name",
  "output_loss_pct",
  "output_saved_by_substitution",
  "substitution_used_total"
)]
```
