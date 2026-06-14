# ==============================================================================
# 09_reporting.R - Output validation and reporting
# ==============================================================================

if(!exists(".cmc_setup_loaded", inherits = TRUE)) {
  source(file.path("scripts", "01_setup.R"), local = FALSE)
}

base_processada <- file.path(dir_data_processed, "base_integrada_with_lags.rds")
if(!exists("integrated_data") && file.exists(base_processada)) integrated_data <- readRDS(base_processada)
if(!exists("integrated_data")) stop("Execute scripts/04_data_cleaning.R before final validation.")

time_series_outputs_path <- file.path(dir_data_interim, "time_series_outputs.rds")
if(file.exists(time_series_outputs_path)) {
  list2env(readRDS(time_series_outputs_path), envir = .GlobalEnv)
}

modeling_outputs_path <- file.path(dir_models, "models_contagem.rds")
if(file.exists(modeling_outputs_path)) {
  list2env(readRDS(modeling_outputs_path), envir = .GlobalEnv)
}

weatherte_audit_path <- file.path(dir_data_interim, "weatherte_audit_outputs.rds")
if(file.exists(weatherte_audit_path)) {
  list2env(readRDS(weatherte_audit_path), envir = .GlobalEnv)
}

objetos_report <- c(
  "withforceo_models_contagem",
  "lags_selected",
  "tendencia_mankendall_case_fatality",
  "teste_kruskal_case_fatality_periodo_covid",
  "tabela_gaps_imputation_weather",
  "audit_physical_limits_weather",
  "audit_inversions_weather_summary"
)
objetos_missing <- objetos_report[!vapply(objetos_report, exists, logical(1), inherits = TRUE)]
if(length(objetos_missing) > 0) {
  stop(
    "Execute scripts/03_download_inmet.R, scripts/06_time_series_analysis.R e scripts/07_modeling.R before reporting. Objetos missing: ",
    paste(objetos_missing, collapse = ", ")
  )
}

# ------------------------------------------------------------------------------
# 15. VALIDAÇÃO AUTOMÁTICA DOS OUTPUTS
# ------------------------------------------------------------------------------

validar_csv <- function(caminho) {
  df <- read.csv(caminho)

  if(nrow(df) == 0) {
    warning(paste("Empty file:", caminho))
  }

  if(any(is.na(df))) {
    warning(paste("NA detected in:", caminho))
  }

  summary <- summary(df)
  attr(summary, "linhas") <- nrow(df)
  attr(summary, "colunas") <- ncol(df)
  attr(summary, "file_vazio") <- nrow(df) == 0
  attr(summary, "contem_na") <- any(is.na(df))

  return(summary)
}

validar_file <- function(path) {
  if(!file.exists(path)) {
    warning(paste("File not found:", path))
  } else if(file.info(path)$size == 0) {
    warning(paste("Empty file:", path))
  }
}

inspecionar_csv <- function(caminho) {
  summary <- tryCatch(
    validar_csv(caminho),
    error = function(e) e
  )

  if(inherits(summary, "error")) {
    return(
      tibble(
        caminho = caminho,
        linhas = NA_integer_,
        colunas = NA_integer_,
        file_vazio = NA,
        contem_na = NA,
        problema = paste("erro_leitura:", summary$message)
      )
    )
  }

  file_vazio <- isTRUE(attr(summary, "file_vazio"))
  contem_na <- isTRUE(attr(summary, "contem_na"))
  problemas <- c()

  if(file_vazio) {
    problemas <- c(problemas, "file_vazio")
  }

  if(contem_na) {
    problemas <- c(problemas, "na_detectado")
  }

  tibble(
    caminho = caminho,
    linhas = as.integer(attr(summary, "linhas")),
    colunas = as.integer(attr(summary, "colunas")),
    file_vazio = file_vazio,
    contem_na = contem_na,
    problema = ifelse(length(problemas) == 0, "ok", paste(problemas, collapse = "; "))
  )
}

inspecionar_png <- function(caminho) {
  validar_file(caminho)

  existe <- file.exists(caminho)
  tamanho_bytes <- if(existe) file.info(caminho)$size else NA_real_
  problema <- if(!existe) {
    "file_nao_encontrado"
  } else if(is.na(tamanho_bytes) || tamanho_bytes == 0) {
    "file_vazio"
  } else {
    "ok"
  }

  tibble(
    caminho = caminho,
    existe = existe,
    tamanho_bytes = tamanho_bytes,
    problema = problema
  )
}

files_csv <- unique(c(
  list.files(dir_audit, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE),
  list.files(dir_results, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
))

files_png <- unique(c(
  list.files(dir_audit, pattern = "\\.png$", recursive = TRUE, full.names = TRUE),
  list.files(dir_results, pattern = "\\.png$", recursive = TRUE, full.names = TRUE)
))

validation_csv <- bind_rows(lapply(files_csv, inspecionar_csv))
validation_png <- bind_rows(lapply(files_png, inspecionar_png))

salvar_csv_duplo(validation_csv, "validation_csv_outputs.csv")
salvar_csv_duplo(validation_png, "validation_png_outputs.csv")

summarys_csv <- unlist(lapply(files_csv, function(caminho) {
  summary <- tryCatch(validar_csv(caminho), error = function(e) NULL)

  if(is.null(summary)) {
    return(c(paste("File:", caminho), "Falha na leitura do file.", ""))
  }

  c(
    paste("File:", caminho),
    capture.output(print(summary)),
    ""
  )
}))

salvar_txt_audit(summarys_csv, "summarys_validation_csv.txt")

files_saida_gerados <- unique(c(
  list.files(dir_audit, recursive = TRUE, full.names = TRUE),
  list.files(dir_results, recursive = TRUE, full.names = TRUE)
))
files_saida_gerados <- files_saida_gerados[file.info(files_saida_gerados)$isdir %in% FALSE]

files_with_problema <- unique(c(
  validation_csv %>% filter(problema != "ok") %>% pull(caminho),
  validation_png %>% filter(problema != "ok") %>% pull(caminho)
))

overdispersion_summary <- withforceo_models_contagem %>%
  group_by(outcome) %>%
  summarise(
    overdispersion_ratio = first(overdispersion_ratio),
    houve_overdispersion = first(houve_overdispersion),
    modelo_selected = modelo[selected][1],
    .groups = "drop"
  )

fitted_models_report <- c(
  "modelo_lm_admissions",
  "modelo_lm_deaths",
  "modelo_gam_admissions",
  "modelo_gam_deaths",
  withforceo_models_contagem$modelo
)

linhas_lags_otimos <- paste0(
  "- ",
  lags_selected$outcome_modelo,
  " / ",
  lags_selected$variable,
  ": lag ",
  lags_selected$lag,
  " (tau = ",
  ifelse(is.na(lags_selected$tau), "NA", round(lags_selected$tau, 3)),
  ", p FDR = ",
  ifelse(is.na(lags_selected$p_ajust_fdr), "NA", formatar_p(lags_selected$p_ajust_fdr)),
  ")"
)

linhas_mankendall <- paste0(
  "- tau = ",
  round(tendencia_mankendall_case_fatality$tau, 3),
  " | p = ",
  formatar_p(tendencia_mankendall_case_fatality$p_value),
  " | decisão = ",
  tendencia_mankendall_case_fatality$decisao
)

linhas_imputation <- if(nrow(tabela_gaps_imputation_weather) > 0) {
  linhas_imputadas <- tabela_gaps_imputation_weather %>%
    filter(days_imputed > 0) %>%
    transmute(
      linha = paste0(
        "- ",
        variable,
        ": ",
        format(data_inicio, "%Y-%m-%d"),
        " a ",
        format(data_fim, "%Y-%m-%d"),
        " | days do gap = ",
        days_gap,
        " | days imputed = ",
        days_imputed
      )
    ) %>%
    pull(linha)

  if(length(linhas_imputadas) == 0) "- No period imputado" else linhas_imputadas
} else {
  "- No period imputado"
}

linhas_descartes_weathers <- c(
  paste0(
    "- Limites físicos: ",
    paste0(
      audit_physical_limits_weather$variable,
      "=",
      audit_physical_limits_weather$values_descartados,
      collapse = "; "
    )
  ),
  paste0(
    "- Inversões físicas: ",
    audit_inversions_weather_summary$days_with_inversao_fisica,
    " days (temperature = ",
    audit_inversions_weather_summary$days_with_inversao_temperature,
    "; humidity = ",
    audit_inversions_weather_summary$days_with_inversao_humidity,
    ")"
  )
)

linhas_kruskal <- paste0(
  "- estatística = ",
  round(teste_kruskal_case_fatality_periodo_covid$estatistica, 3),
  " | gl = ",
  teste_kruskal_case_fatality_periodo_covid$gl,
  " | p = ",
  formatar_p(teste_kruskal_case_fatality_periodo_covid$p_value),
  " | decisão = ",
  teste_kruskal_case_fatality_periodo_covid$decisao
)

linhas_report_validation <- c(
  "REPORT AUTOMATIZADO DE VALIDACAO",
  paste("Date/hora:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
  paste("Total de files gerados:", length(files_saida_gerados)),
  paste("Total de CSVs validata:", nrow(validation_csv)),
  paste("Total de PNGs validata:", nrow(validation_png)),
  paste("Total fitted models:", length(fitted_models_report)),
  paste("Files with problema:", length(files_with_problema)),
  "",
  "Fitted models:",
  paste0("- ", fitted_models_report),
  "",
  "Lags ótimos selected:",
  linhas_lags_otimos,
  "",
  "Trend de case_fatality (Mann-Kendall):",
  linhas_mankendall,
  "",
  "Períodos with imputation weather:",
  linhas_imputation,
  "",
  "Values weather descartados:",
  linhas_descartes_weathers,
  "",
  "Kruskal-Wallis da case_fatality por period COVID:",
  linhas_kruskal,
  "",
  "Overdispersion detectada:",
  paste0(
    "- ",
    overdispersion_summary$outcome,
    ": ratio = ",
    round(overdispersion_summary$overdispersion_ratio, 3),
    " | detectada = ",
    ifelse(overdispersion_summary$houve_overdispersion, "Yes", "No"),
    " | modelo selected = ",
    overdispersion_summary$modelo_selected
  )
)

if(length(files_with_problema) > 0) {
  linhas_report_validation <- c(
    linhas_report_validation,
    "",
    "Files with problema:",
    paste0("- ", files_with_problema)
  )
} else {
  linhas_report_validation <- c(
    linhas_report_validation,
    "",
    "Files with problema:",
    "- No file problemático identificado"
  )
}

salvar_txt_audit(linhas_report_validation, "report_validation.txt")
salvar_txt_audit(capture.output(sessionInfo()), "sessioninfo.txt")

auditar("Automatic CSV and figure validation completed", "INFO")

# ------------------------------------------------------------------------------
# FIM DA ANÁLISE
# ------------------------------------------------------------------------------
auditar("Analysis completed successfully", "FIM")
sink(log_execucao, append = TRUE)
cat("Execution finished at:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
sink()

auditar("Validation reports completed", "FIM")
