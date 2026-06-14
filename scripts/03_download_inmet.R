# ==============================================================================
# 03_download_inmet.R - INMET extraction and daily weatherte quality control
# ==============================================================================

if(!exists(".cmc_setup_loaded", inherits = TRUE)) {
  source(file.path("scripts", "01_setup.R"), local = FALSE)
}

# ------------------------------------------------------------------------------
# 4. DOWNLOAD DOS DADOS CLIMÁTICOS (INMET via BrazilMet)
# ------------------------------------------------------------------------------

auditar(paste("Downloading data weather do INMET for estação A607 (Campos dos Goytacazes)"))

falhas_download_weather <- list()
lista_weather_monthly <- list()

for(data_lote in lotes_monthly_analise) {
  data_lote <- normalizar_inicio_mes(data_lote)
  periodo_lote <- format(data_lote, "%Y-%m")
  cat("Processing weather period", periodo_lote, "\n")

  weather_data_lote <- tryCatch(
    carregar_ou_baixar_weather_mes(data_lote),
    error = function(e) {
      data_inicio_lote <- normalizar_inicio_mes(data_lote)
      data_fim_lote <- normalizar_fim_mes(data_lote)
      cache_file <- file.path(dir_cache_weather, paste0("inmet_a607_", format(data_inicio_lote, "%Y_%m"), ".rds"))

      atualizar_checkpoint_download(
        checkpoint_weather,
        periodo = periodo_lote,
        data_inicio = data_inicio_lote,
        data_fim = data_fim_lote,
        status = "erro",
        attempts = max_attempts_download,
        origem = "download",
        registros = NA_integer_,
        cache_file = cache_file,
        mensagem = e$message
      )

      falhas_download_weather[[length(falhas_download_weather) + 1]] <<- tibble(
        periodo = periodo_lote,
        ano = year(data_inicio_lote),
        mes = month(data_inicio_lote),
        erro = e$message
      )

      auditar(paste("Falha persistente no lote INMET", periodo_lote, ":", e$message), "ERRO")
      NULL
    }
  )

  if(!is.null(weather_data_lote)) {
    lista_weather_monthly[[periodo_lote]] <- weather_data_lote
  }
}

if(length(falhas_download_weather) > 0) {
  tabela_falhas_weather <- bind_rows(falhas_download_weather)
  write.csv(tabela_falhas_weather, file.path(dir_audit, "falhas_download_inmet.csv"), row.names = FALSE)

  stop(
    paste0(
      "Downloads INMET incomplete after retries. Rerun the script to resume from the checkpoint. ",
      "Lotes pendentes: ",
      paste(tabela_falhas_weather$periodo, collapse = ", ")
    )
  )
}

if(length(lista_weather_monthly) == 0) {
  stop("No lote INMET foi obtido with successfully.")
}

variaveis_weather_dayrias <- c("tair_max_c", "tair_min_c", "rh_max_porc", "rh_min_porc")
datas_esperadas <- seq(start_date, end_date, by = "day")

weather_data_raw <- bind_rows(lista_weather_monthly) %>%
  distinct(date, .keep_all = TRUE) %>%
  mutate(date = as.Date(date)) %>%
  arrange(date)

salvar_rds_atomico(weather_data_raw, file.path(dir_cache_weather, "inmet_a607_2017_2024_raw.rds"))

audit_lotes_weather_download <- ler_checkpoint_download(checkpoint_weather) %>%
  mutate(
    data_inicio = as.Date(data_inicio),
    data_fim = as.Date(data_fim),
    days_esperados = as.integer(data_fim - data_inicio + 1),
    registros = coalesce(registros, 0L),
    perc_registros = round(100 * registros / days_esperados, 2),
    lote_inwithpleto_origem = registros < days_esperados
  ) %>%
  filter(status %in% c("ok", "cache"))

audit_lotes_weather_incomplete <- audit_lotes_weather_download %>%
  filter(lote_inwithpleto_origem)

salvar_csv_duplo(audit_lotes_weather_download, "audit_lotes_weather_download.csv")
salvar_csv_duplo(audit_lotes_weather_incomplete, "audit_lotes_weather_incomplete.csv")

if(nrow(audit_lotes_weather_incomplete) > 0) {
  auditar(
    paste0(
      "There are ",
      nrow(audit_lotes_weather_incomplete),
      " lotes monthly do INMET with menos registros do que days esperados. Exemplos: ",
      paste(head(audit_lotes_weather_incomplete$periodo, 6), collapse = ", "),
      "."
    ),
    "AVISO"
  )
}

aplicar_physical_limits_weather <- function(df, limites_df) {
  audit_limites <- list()

  for(i in seq_len(nrow(limites_df))) {
    variable_atual <- limites_df$variable[i]
    minimo_atual <- limites_df$minimo[i]
    maximo_atual <- limites_df$maximo[i]
    values_originais <- df[[variable_atual]]
    flag_invalido <- !is.na(values_originais) & (values_originais < minimo_atual | values_originais > maximo_atual)

    df[[variable_atual]][flag_invalido] <- NA_real_

    audit_limites[[length(audit_limites) + 1]] <- tibble(
      variable = variable_atual,
      minimo_fisico = minimo_atual,
      maximo_fisico = maximo_atual,
      values_descartados = sum(flag_invalido, na.rm = TRUE)
    )
  }

  list(
    data = df,
    audit = bind_rows(audit_limites)
  )
}

detectar_intervalos_na <- function(datas, values) {
  flag_na <- is.na(values)

  if(!any(flag_na)) {
    return(tibble(
      indice_inicio = integer(),
      indice_fim = integer(),
      data_inicio = as.Date(character()),
      data_fim = as.Date(character()),
      days_gap = integer()
    ))
  }

  rle_na <- rle(flag_na)
  indice_fim <- cumsum(rle_na$lengths)
  indice_inicio <- indice_fim - rle_na$lengths + 1
  posicoes_na <- which(rle_na$values)

  tibble(
    indice_inicio = indice_inicio[posicoes_na],
    indice_fim = indice_fim[posicoes_na],
    data_inicio = datas[indice_inicio[posicoes_na]],
    data_fim = datas[indice_fim[posicoes_na]],
    days_gap = rle_na$lengths[posicoes_na]
  )
}

imputar_weather_linear <- function(df, variaveis, max_gap = 3) {
  tables_gaps <- list()
  summarys_imputation <- list()

  for(variable_atual in variaveis) {
    values_originais <- df[[variable_atual]]
    intervalos_na <- detectar_intervalos_na(df$date, values_originais)
    values_imputed <- zoo::na.approx(
      values_originais,
      x = as.numeric(df$date),
      na.rm = FALSE,
      maxgap = max_gap
    )
    flag_imputado <- is.na(values_originais) & !is.na(values_imputed)
    nome_flag <- paste0(variable_atual, "_imputado")

    df[[variable_atual]] <- values_imputed
    df[[nome_flag]] <- flag_imputado

    if(nrow(intervalos_na) > 0) {
      intervalos_na <- intervalos_na %>%
        rowwise() %>%
        mutate(
          variable = variable_atual,
          days_imputed = sum(flag_imputado[indice_inicio:indice_fim], na.rm = TRUE),
          status = case_when(
            days_imputed == days_gap ~ "imputado_linear",
            days_imputed > 0 ~ "imputation_parcial",
            days_gap <= max_gap ~ "mantido_na_sem_ancora",
            TRUE ~ "mantido_na"
          )
        ) %>%
        ungroup() %>%
        select(variable, data_inicio, data_fim, days_gap, days_imputed, status)
    } else {
      intervalos_na <- tibble(
        variable = character(),
        data_inicio = as.Date(character()),
        data_fim = as.Date(character()),
        days_gap = integer(),
        days_imputed = integer(),
        status = character()
      )
    }

    tables_gaps[[variable_atual]] <- intervalos_na
    summarys_imputation[[variable_atual]] <- tibble(
      variable = variable_atual,
      days_missing_originais = sum(is.na(values_originais), na.rm = TRUE),
      days_imputed = sum(flag_imputado, na.rm = TRUE),
      days_na_remanescentes = sum(is.na(values_imputed), na.rm = TRUE),
      intervalos_imputed = sum(intervalos_na$status == "imputado_linear", na.rm = TRUE),
      intervalos_nao_imputed = sum(intervalos_na$status %in% c("mantido_na", "mantido_na_sem_ancora", "imputation_parcial"), na.rm = TRUE)
    )
  }

  list(
    data = df,
    gaps = bind_rows(tables_gaps),
    summary = bind_rows(summarys_imputation)
  )
}

calcular_completeness_weather_dayria <- function(df, variaveis) {
  bind_rows(lapply(variaveis, function(variable_atual) {
    coluna_imputada <- paste0(variable_atual, "_imputado")

    df %>%
      transmute(
        data = floor_date(date, "month"),
        variable = variable_atual,
        valido = !is.na(.data[[variable_atual]]),
        imputado = if(coluna_imputada %in% names(df)) .data[[coluna_imputada]] else FALSE
      ) %>%
      group_by(data, variable) %>%
      summarise(
        days_esperados = n(),
        days_validos = sum(valido, na.rm = TRUE),
        days_imputed = sum(imputado, na.rm = TRUE),
        perc_validos = round(100 * days_validos / days_esperados, 2),
        .groups = "drop"
      )
  }))
}

physical_limits_weather <- tibble(
  variable = variaveis_weather_dayrias,
  minimo = c(5, 0, 0, 0),
  maximo = c(45, 40, 100, 100)
)

weather_data_base <- tibble(date = datas_esperadas) %>%
  left_join(
    weather_data_raw %>%
      select(any_of(c("date", variaveis_weather_dayrias))),
    by = "date"
  ) %>%
  mutate(across(all_of(variaveis_weather_dayrias), as.numeric))

resultado_limites_weather <- aplicar_physical_limits_weather(weather_data_base, physical_limits_weather)
weather_data_base <- resultado_limites_weather$data
audit_physical_limits_weather <- resultado_limites_weather$audit

salvar_csv_duplo(audit_physical_limits_weather, "audit_physical_limits_weather.csv")
auditar(
  paste0(
    "Weather values discarded by physical limits: ",
    paste0(
      audit_physical_limits_weather$variable,
      "=",
      audit_physical_limits_weather$values_descartados,
      collapse = "; "
    )
  ),
  "INFO"
)

weather_data_base <- weather_data_base %>%
  mutate(
    inversao_temp = !is.na(tair_min_c) & !is.na(tair_max_c) & tair_min_c > tair_max_c,
    inversao_humidity = !is.na(rh_min_porc) & !is.na(rh_max_porc) & rh_min_porc > rh_max_porc,
    inversao_fisica = inversao_temp | inversao_humidity
  )

audit_inversions_weather <- weather_data_base %>%
  filter(inversao_fisica) %>%
  select(date, all_of(variaveis_weather_dayrias), inversao_temp, inversao_humidity, inversao_fisica)

audit_inversions_weather_summary <- tibble(
  days_with_inversao_fisica = nrow(audit_inversions_weather),
  days_with_inversao_temperature = sum(weather_data_base$inversao_temp, na.rm = TRUE),
  days_with_inversao_humidity = sum(weather_data_base$inversao_humidity, na.rm = TRUE)
)

salvar_csv_duplo(audit_inversions_weather, "audit_inversions_fisicas_weather.csv")
salvar_csv_duplo(audit_inversions_weather_summary, "audit_inversions_fisicas_weather_summary.csv")
auditar(
  paste0(
    "Physical inversions identified in ",
    audit_inversions_weather_summary$days_with_inversao_fisica,
    " days; records excluded from aggregations."
  ),
  ifelse(audit_inversions_weather_summary$days_with_inversao_fisica > 0, "AVISO", "INFO")
)

weather_data_base <- weather_data_base %>%
  mutate(
    across(
      all_of(variaveis_weather_dayrias),
      ~ ifelse(inversao_fisica, NA_real_, .x)
    )
  )

resultado_imputation_weather <- imputar_weather_linear(weather_data_base, variaveis_weather_dayrias, max_gap = 3)
weather_data <- resultado_imputation_weather$data
tabela_gaps_imputation_weather <- resultado_imputation_weather$gaps
summary_imputation_weather <- resultado_imputation_weather$summary

salvar_csv_duplo(tabela_gaps_imputation_weather, "audit_gaps_imputation_weather.csv")
salvar_csv_duplo(summary_imputation_weather, "summary_imputation_weather.csv")

for(i in seq_len(nrow(summary_imputation_weather))) {
  auditar(
    paste0(
      "Weather interpolation ",
      summary_imputation_weather$variable[i],
      ": ",
      summary_imputation_weather$days_imputed[i],
      " days imputed; ",
      summary_imputation_weather$days_na_remanescentes[i],
      " days remained NA."
    ),
    ifelse(summary_imputation_weather$days_na_remanescentes[i] > 0, "AVISO", "INFO")
  )
}

completeness_weather_dayria_monthly <- calcular_completeness_weather_dayria(weather_data, variaveis_weather_dayrias)
salvar_csv_duplo(completeness_weather_dayria_monthly, "completeness_weather visualization_dayria_monthly.csv")

auditar("Daily weather data cleaned, imputed, and audited successfully")

if(interactive()) View(weather_data)


salvar_rds_atomico(weather_data_raw, file.path(dir_data_raw, "inmet_a607_2017_2024_raw.rds"))
salvar_rds_atomico(weather_data, file.path(dir_data_interim, "weather_data_daily_limpo.rds"))
salvar_rds_atomico(
  list(
    tabela_gaps_imputation_weather = tabela_gaps_imputation_weather,
    summary_imputation_weather = summary_imputation_weather,
    audit_physical_limits_weather = audit_physical_limits_weather,
    audit_inversions_weather = audit_inversions_weather,
    audit_inversions_weather_summary = audit_inversions_weather_summary,
    completeness_weather_dayria_monthly = completeness_weather_dayria_monthly
  ),
  file.path(dir_data_interim, "weatherte_audit_outputs.rds")
)
auditar("Artifacts INMET saved in data_raw e data_interim", "INFO")
