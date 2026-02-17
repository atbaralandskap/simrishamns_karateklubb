scripts <- c(
  "R/01_ingest_and_validate.R",
  "R/02_transform_metrics.R",
  "R/03_geocode_addresses.R",
  "R/04_plots.R"
)

for (script in scripts) {
  message(sprintf("Running %s", script))
  source(script, local = new.env())
}

message("Pipeline complete.")
