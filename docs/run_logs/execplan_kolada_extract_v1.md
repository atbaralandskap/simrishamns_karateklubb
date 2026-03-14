# ExecPlan: kolada_extract_v1

## Goal

Extract a small, report-usable subset of indicators from `data/raw/google_drive/Kolada rapport.xlsx`.

## Inputs

- `data/raw/google_drive/Kolada rapport.xlsx`

## Planned outputs

- `data/features/kolada_context_metrics_v1.csv`
- `docs/run_logs/kolada_extract_v1_run_log.csv`

## Selection logic

- Keep only indicators that can plausibly support dojo-advocacy context.
- Prefer indicators tied to youth population, physical activity, municipal fritidsresurser, and idrottshallar.
- Exclude indicators that are obviously unrelated to the club's case, or that are too indirect.

## Notes

- The Kolada workbook is treated as contextual municipal evidence, not as direct proof of karate-specific local need.
- Indicators about idrottshallar are useful; indicators about hallidrotter are only partly relevant because karate is not one of the grouped sports in those measures.
