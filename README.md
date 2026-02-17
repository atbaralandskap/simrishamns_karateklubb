# simrishamns_karateklubb

Data pipeline and reporting project for evidence-based dojo advocacy in Simrishamn.

## Project Structure
- `data/raw/`: immutable source files
- `data/processed/`: pipeline-generated tables
- `R/`: modular pipeline scripts
- `reports/`: Quarto source files
- `outputs/figures/`: generated charts/maps
- `outputs/report/`: rendered report artifacts
- `config/`: overrides and configuration

## Run Pipeline
```r
source("R/run_pipeline.R")
```

## Render Report
```bash
quarto render reports/dojo_advocacy_report.qmd
```

## Reproducibility
- Use `renv` for package locking:
  1. `install.packages("renv")`
  2. `renv::init()`
  3. `renv::snapshot()`
- Keep inputs in `data/raw/` and do not edit them in place.
