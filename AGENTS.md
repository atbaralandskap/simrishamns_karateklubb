# AGENTS

## Purpose
This repository exists to produce a data-driven report that can convince Simrishamn local government to support Simrishamns Karateklubb with a new dojo.

## Operating Instructions
- Keep all analysis and outputs aligned to the dojo-advocacy goal.
- Prioritize reproducible workflows over one-off scripts.
- Use relative paths only; avoid machine-specific absolute paths.
- Keep source data in `data/raw/` and generated data in `data/processed/`.
- Keep generated figures in `outputs/figures/` and report artifacts in `outputs/report/`.
- Add validation checks before aggregation, joins, and plotting.
- Document assumptions and manual overrides in `config/manual_overrides.csv`.
- Preserve Swedish labels in report text, but keep file names in ASCII `snake_case`.
