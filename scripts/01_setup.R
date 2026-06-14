# ==============================================================================
# 01_setup.R
# Project configuration, package loading, directories, logging and shared helpers
# ==============================================================================

options(stringsAsFactors = FALSE)
set.seed(42)

project_root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

dir_data_raw <- "data_raw"
dir_data_interim <- "data_interim"
dir_data_processed <- "data_processed"
dir_results <- "results"
dir_figures <- file.path(dir_results, "figures")
dir_tables <- file.path(dir_results, "tables")
dir_models <- file.path(dir_results, "models")
dir_reports <- file.path(dir_results, "reports")
dir_audit <- "audit"
dir_audit_logs <- file.path(dir_audit, "logs")
dir_cache_root <- file.path(dir_audit, "cache")
dir_cache_datasus <- file.path(dir_cache_root, "datasus_sih_rd")
dir_cache_weather <- file.path(dir_cache_root, "inmet_a607")
dir_checkpoints <- file.path(dir_audit, "checkpoints")

dir_results_tables <- dir_tables
dir_results_models <- dir_models
dir_results_correlations <- file.path(dir_figures, "correlations")
checkpoint_datasus <- file.path(dir_checkpoints, "checkpoint_datasus_sih_rd.csv")
checkpoint_weather <- file.path(dir_checkpoints, "checkpoint_inmet_a607.csv")

for(diretorio in c(
  dir_data_raw, dir_data_interim, dir_data_processed,
  dir_results, dir_figures, dir_tables, dir_models, dir_reports,
  dir_audit, dir_audit_logs, dir_cache_root, dir_cache_datasus, dir_cache_weather,
  dir_checkpoints, dir_results_correlations
)) {
  if(!dir.exists(diretorio)) dir.create(diretorio, recursive = TRUE)
}

log_execucao <- file.path(dir_audit_logs, "log_execucao.txt")
sink(log_execucao, append = TRUE)
cat("Execution started at:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
cat("R version:", R.version.string, "\n")
cat("System:", sessionInfo()$running, "\n")
sink()

auditar <- function(mensagem, tipo = "INFO") {
  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  linha <- paste0("[", timestamp, "] [", tipo, "] ", mensagem)
  cat(linha, "\n")
  sink(log_execucao, append = TRUE)
  cat(linha, "\n")
  sink()
}

auditar("Loading shared configuration and functions", "INICIO")

start_date <- as.Date("2017-01-01")
end_date <- as.Date("2024-12-31")
meses_esperados <- length(seq(start_date, end_date, by = "month"))
month_labels_en <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
rotulos_meses_pt <- month_labels_en

required_packages <- c(
  "microdatasus", "BrazilMet", "dplyr", "lubridate", "tidyr", "ggplot2",
  "MASS", "mgcv", "readr", "viridis", "zoo", "Kendall", "lmtest", "ggrepel"
)
for(pkg in required_packages) {
  if(!requireNamespace(pkg, quietly = TRUE)) {
    stop("Required package not installed: ", pkg, call. = FALSE)
  }
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}
auditar("Packages loaded successfully")

select <- dplyr::select

max_attempts_download <- 5L
espera_retry_download <- 15
timeout_download_segundos <- 7200

options(
  timeout = max(getOption("timeout"), timeout_download_segundos),
  HTTPUserAgent = "Mozilla/5.0",
  download.file.method = "libcurl"
)


source(file.path("scripts", "_helpers.R"), local = FALSE)
source(file.path("scripts", "_population.R"), local = FALSE)

.cmc_setup_loaded <- TRUE
invisible(TRUE)
