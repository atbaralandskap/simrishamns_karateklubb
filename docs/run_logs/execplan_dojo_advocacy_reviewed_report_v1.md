# ExecPlan: dojo_advocacy_reviewed_report_v1

## Goal

Produce a reviewed and more source-traceable advocacy report for Simrishamns Karateklubb, separating:

- claims directly supported by local data,
- inferences drawn from that data,
- and external/contextual material that should not be treated as core proof.

## Inputs

- `data/features/dojo_advocacy_brief_metrics_v1.csv`
- `data/features/dojo_advocacy_brief_benchmark_top_v1.csv`
- `data/features/dojo_advocacy_brief_benchmark_summary_v1.csv`
- `data/features/dojo_advocacy_brief_driftbidrag_context_v1.csv`
- `data/raw/google_drive/Dojo/Kommunens regler för LOK stöd.docx`
- `data/raw/google_drive/Dojo/Simrishamns kommuns budget 2025.pdf`
- user-provided external URLs and article image

## Planned outputs

- `data/features/dojo_advocacy_review_findings_v1.csv`
- `data/features/dojo_advocacy_local_sources_v1.csv`
- `data/features/dojo_advocacy_external_sources_v1.csv`
- `data/features/dojo_advocacy_claim_register_v1.csv`
- `outputs/report/reports/dojo_advocacy_reviewed_report_v1.html`

## Validation checks

- Distinguish direct observations from interpretations.
- Avoid attributing anläggningsägande to driftbidragsmottagare unless directly evidenced.
- Mark inaccessible external links as not yet usable as proof.
- Keep source IDs visible in the report text.

## Notes

- The blank `Anläggningsenkäten.pdf` is not evidence about the club's actual situation.
- The YouTube link is listed but not used unless title/transcript becomes available.
- The Kolada link is potentially useful, but exact indicators were not retrievable from the dynamic page during this pass.
