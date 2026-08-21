# ==============================================================================
# run_pipeline.R
# End-to-end reproducible workflow for the CMC environmental health study
# ==============================================================================

pipeline_scripts <- c(
  "scripts/01_setup.R",
  "scripts/02_download_datasus.R",
  "scripts/03_download_inmet.R",
  "scripts/04_data_cleaning.R",
  "scripts/05_exploratory_analysis.R",
  "scripts/06_time_series_analysis.R",
  "scripts/07_modeling.R",
  "scripts/08_visualization.R",
  "scripts/09_reporting.R",
  "scripts/10_supplementary_figures.R"
)

for(script in pipeline_scripts) {
  message("\n>>> Running ", script)
  source(script, local = FALSE)
}

message("\nPipeline completed successfully.")
