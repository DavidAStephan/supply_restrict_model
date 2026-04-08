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
