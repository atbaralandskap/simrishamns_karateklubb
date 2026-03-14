# ExecPlan: dojo_advocacy_brief_v1

## Goal

Produce a short, evidence-based advocacy brief explaining why Simrishamns Karateklubb matters to Simrishamns kommun and why a new dojo is a reasonable municipal investment.

## Inputs

- `data/raw/google_drive/Dojo/Dojo mm 2024.xlsx`
- `data/raw/google_drive/Dojo/LOK 2023 och 2024 - Ifylld av Simrishamns kommun.xls`
- `data/raw/google_drive/Dojo/driftbidrag 2023 och 2024.xlsx`
- `data/raw/google_drive/Dojo/Kommunens regler för LOK stöd.docx`
- `data/raw/google_drive/Dojo/Simrishamns kommuns budget 2025.pdf`

## Planned outputs

- `data/features/dojo_advocacy_brief_metrics_v1.csv`
- `data/features/dojo_advocacy_brief_benchmark_top_v1.csv`
- `data/features/dojo_advocacy_brief_benchmark_summary_v1.csv`
- `data/features/dojo_advocacy_brief_driftbidrag_context_v1.csv`
- `data/features/dojo_advocacy_brief_sources_v1.csv`
- `docs/run_logs/dojo_advocacy_brief_v1_run_log.csv`
- `outputs/report/reports/dojo_advocacy_brief_v1.html`

## Validation checks

- Confirm the club is found exactly once in the dojo benchmark sheet.
- Confirm the club is found in the municipality-filled LOK summary for both 2023 and 2024.
- Confirm whether the club appears in the driftbidrag workbook for 2023 and 2024.
- Record source paths used for the brief.

## Notes

- Prefer the Google Drive copies of source files when present.
- Keep claims conservative where workbook structure is awkward.
- Treat the recommendation for a new dojo as an inference from the evidence, not as a direct observation.
