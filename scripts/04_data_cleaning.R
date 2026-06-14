# ==============================================================================
# 04_data_cleaning.R - Monthly aggregation, MP2.5 integration and processed dataset
# ==============================================================================

if(!exists(".cmc_setup_loaded", inherits = TRUE)) {
  source(file.path("scripts", "01_setup.R"), local = FALSE)
}

for(obj in c("admissions_monthly", "weather_data")) {
  if(!exists(obj)) {
    caminho <- switch(obj,
      admissions_monthly = file.path(dir_data_interim, "admissions_monthly.rds"),
      weather_data = file.path(dir_data_interim, "weather_data_daily_limpo.rds")
    )
    if(file.exists(caminho)) assign(obj, readRDS(caminho), envir = .GlobalEnv)
  }
}
if(!exists("admissions_monthly")) stop("Execute scripts/02_download_datasus.R antes da limpeza integrada.")
if(!exists("weather_data")) stop("Execute scripts/03_download_inmet.R antes da limpeza integrada.")

# ------------------------------------------------------------------------------
# 5. CÁLCULO DAS MÉDIAS MENSAIS DAS VARIÁVEIS CLIMÁTICAS
# ------------------------------------------------------------------------------

calcular_means_monthly <- function(df, min_days_validos = 15) {
  prepared_data <- df %>%
    filter(!inversao_fisica | is.na(inversao_fisica)) %>%
    mutate(
      data = floor_date(date, "month"),
      thermal_range_day = if_else(
        !is.na(tair_max_c) & !is.na(tair_min_c),
        tair_max_c - tair_min_c,
        NA_real_
      ),
      humidity_mean_day = rowMeans(cbind(rh_max_porc, rh_min_porc), na.rm = TRUE),
      humidity_mean_day = ifelse(is.nan(humidity_mean_day), NA_real_, humidity_mean_day)
    )

  coverage_monthly <- prepared_data %>%
    group_by(data) %>%
    group_modify(~ {
      days_esperados <- nrow(.x)
      limiar_coverage <- max(min_days_validos, ceiling(0.5 * days_esperados))

      tibble(
        days_esperados = days_esperados,
        limiar_coverage = limiar_coverage,
        days_validos_tair_max = sum(!is.na(.x$tair_max_c)),
        days_validos_tair_min = sum(!is.na(.x$tair_min_c)),
        days_validos_rh_max = sum(!is.na(.x$rh_max_porc)),
        days_validos_rh_min = sum(!is.na(.x$rh_min_porc)),
        days_validos_humidity_mean = sum(!is.na(.x$humidity_mean_day)),
        days_validos_thermal_range = sum(!is.na(.x$thermal_range_day))
      )
    }) %>%
    ungroup()

  weather_monthly <- prepared_data %>%
    group_by(data) %>%
    group_modify(~ {
      days_esperados <- nrow(.x)
      limiar_coverage <- max(min_days_validos, ceiling(0.5 * days_esperados))
      days_validos_tair_max <- sum(!is.na(.x$tair_max_c))
      days_validos_tair_min <- sum(!is.na(.x$tair_min_c))
      days_validos_rh_max <- sum(!is.na(.x$rh_max_porc))
      days_validos_rh_min <- sum(!is.na(.x$rh_min_porc))
      days_validos_humidity_mean <- sum(!is.na(.x$humidity_mean_day))
      days_validos_thermal_range <- sum(!is.na(.x$thermal_range_day))

      tibble(
        temp_max_mean = if(days_validos_tair_max >= limiar_coverage) mean(.x$tair_max_c, na.rm = TRUE) else NA_real_,
        temp_min_mean = if(days_validos_tair_min >= limiar_coverage) mean(.x$tair_min_c, na.rm = TRUE) else NA_real_,
        umid_max_mean = if(days_validos_rh_max >= limiar_coverage) mean(.x$rh_max_porc, na.rm = TRUE) else NA_real_,
        umid_min_mean = if(days_validos_rh_min >= limiar_coverage) mean(.x$rh_min_porc, na.rm = TRUE) else NA_real_,
        humidity_mean = if(days_validos_humidity_mean >= limiar_coverage) mean(.x$humidity_mean_day, na.rm = TRUE) else NA_real_,
        temp_amplitude_mean = if(days_validos_thermal_range >= limiar_coverage) mean(.x$thermal_range_day, na.rm = TRUE) else NA_real_
      )
    }) %>%
    ungroup() %>%
    mutate(
      temp_max_mean = round(temp_max_mean, 2),
      temp_min_mean = round(temp_min_mean, 2),
      umid_max_mean = round(umid_max_mean, 2),
      umid_min_mean = round(umid_min_mean, 2),
      humidity_mean = round(humidity_mean, 2),
      temp_amplitude_mean = round(temp_amplitude_mean, 2)
    )

  coverage_insufficient <- coverage_monthly %>%
    transmute(
      data,
      days_esperados,
      limiar_coverage,
      tair_max_c = days_validos_tair_max,
      tair_min_c = days_validos_tair_min,
      rh_min_porc = days_validos_rh_min
    ) %>%
    pivot_longer(
      cols = c(tair_max_c, tair_min_c, rh_min_porc),
      names_to = "variable",
      values_to = "days_validos"
    ) %>%
    mutate(perc_coverage = round(100 * days_validos / days_esperados, 2)) %>%
    filter(days_validos < limiar_coverage)

  list(
    weather_monthly = weather_monthly,
    coverage_monthly = coverage_monthly,
    coverage_insufficient = coverage_insufficient
  )
}

resultado_means_monthly <- calcular_means_monthly(weather_data, min_days_validos = 15)
weather_monthly <- resultado_means_monthly$weather_monthly
coverage_weather_monthly <- resultado_means_monthly$coverage_monthly
coverage_weather_monthly_insufficient <- resultado_means_monthly$coverage_insufficient

salvar_csv_duplo(weather_monthly, "weather_monthly.csv")
salvar_csv_duplo(coverage_weather_monthly, "coverage_weather_monthly.csv")
salvar_csv_duplo(coverage_weather_monthly_insufficient, "coverage_weather_monthly_insufficient.csv")

if(nrow(coverage_weather_monthly_insufficient) > 0) {
  auditar(
    paste0(
      "Insufficient weather coverage detected in ",
      nrow(coverage_weather_monthly_insufficient),
      " month-variable combinations; means below the threshold were set to NA."
    ),
    "AVISO"
  )
}

auditar(paste("Monthly means calculated:", nrow(weather_monthly), "meses"))

# ------------------------------------------------------------------------------
# 6. CÁLCULO DE MÉTRICAS EXTREMAS MENSAIS (HEATWAVES, PERCENTIS, ETC.)
# ------------------------------------------------------------------------------

calcular_metricas_extremas_monthly <- function(df, inicio_base = as.Date("2017-01-01"), fim_base = as.Date("2019-12-31")) {
  data_extremos <- df %>%
    filter(!inversao_fisica | is.na(inversao_fisica)) %>%
    arrange(date)

  data_base <- data_extremos %>%
    filter(date >= inicio_base, date <= fim_base)

  limiar_heatwave <- as.numeric(quantile(data_base$tair_max_c, probs = 0.90, na.rm = TRUE, names = FALSE))
  limiar_umid_baixa <- as.numeric(quantile(data_base$rh_min_porc, probs = 0.10, na.rm = TRUE, names = FALSE))

  data_extremos <- data_extremos %>%
    mutate(
      data = floor_date(date, "month"),
      thermal_range = if_else(!is.na(tair_max_c) & !is.na(tair_min_c), tair_max_c - tair_min_c, NA_real_),
      day_quente_extremo = !is.na(tair_max_c) & tair_max_c >= limiar_heatwave,
      day_humidity_baixa = !is.na(rh_min_porc) & rh_min_porc <= limiar_umid_baixa,
      noite_tropical = !is.na(tair_min_c) & tair_min_c >= 25,
      estresse_withbinado = day_quente_extremo & day_humidity_baixa
    )

  sequencias_quentes <- rle(data_extremos$day_quente_extremo)
  indice_final <- cumsum(sequencias_quentes$lengths)
  indice_inicial <- indice_final - sequencias_quentes$lengths + 1
  heatwave_day <- rep(FALSE, nrow(data_extremos))
  heatwave_inicio <- rep(FALSE, nrow(data_extremos))
  eventos_validos <- which(sequencias_quentes$values & sequencias_quentes$lengths >= 3)

  for(i in eventos_validos) {
    heatwave_day[indice_inicial[i]:indice_final[i]] <- TRUE
    heatwave_inicio[indice_inicial[i]] <- TRUE
  }

  data_extremos <- data_extremos %>%
    mutate(
      heatwave_day = heatwave_day,
      heatwave_inicio = heatwave_inicio
    )

  metricas <- data_extremos %>%
    group_by(data) %>%
    summarise(
      temp_max_p90 = as.numeric(quantile(tair_max_c, probs = 0.90, na.rm = TRUE, names = FALSE)),
      temp_max_p95 = as.numeric(quantile(tair_max_c, probs = 0.95, na.rm = TRUE, names = FALSE)),
      temp_min_p90 = as.numeric(quantile(tair_min_c, probs = 0.90, na.rm = TRUE, names = FALSE)),
      temp_min_p95 = as.numeric(quantile(tair_min_c, probs = 0.95, na.rm = TRUE, names = FALSE)),
      umid_max_p90 = as.numeric(quantile(rh_max_porc, probs = 0.90, na.rm = TRUE, names = FALSE)),
      umid_max_p95 = as.numeric(quantile(rh_max_porc, probs = 0.95, na.rm = TRUE, names = FALSE)),
      umid_min_p10 = as.numeric(quantile(rh_min_porc, probs = 0.10, na.rm = TRUE, names = FALSE)),
      thermal_range_mean = mean(thermal_range, na.rm = TRUE),
      thermal_range_p95 = as.numeric(quantile(thermal_range, probs = 0.95, na.rm = TRUE, names = FALSE)),
      heatwave_days = sum(heatwave_day, na.rm = TRUE),
      heatwave_eventos = sum(heatwave_inicio, na.rm = TRUE),
      days_humidity_baixa = sum(day_humidity_baixa, na.rm = TRUE),
      tropical_nights = sum(noite_tropical, na.rm = TRUE),
      days_estresse_withbinado = sum(estresse_withbinado, na.rm = TRUE),
      .groups = "drop"
    )

  limiares <- tibble(
    limiar_heatwave_base_2017_2019 = limiar_heatwave,
    limiar_humidity_baixa_base_2017_2019 = limiar_umid_baixa,
    periodo_base = "2017-2019"
  )

  list(metricas = metricas, limiares = limiares)
}

resultado_metricas_extremas <- calcular_metricas_extremas_monthly(weather_data)
metricas_extremas_monthly <- resultado_metricas_extremas$metricas
limiares_metricas_extremas <- resultado_metricas_extremas$limiares

salvar_csv_duplo(metricas_extremas_monthly, "metricas_extremas_monthly.csv")
salvar_csv_duplo(limiares_metricas_extremas, "limiares_metricas_extremas.csv")

auditar("Monthly extreme metrics calculated")

# ------------------------------------------------------------------------------
# 7. DADOS DE MP2.5 (VIGIAR)
# ------------------------------------------------------------------------------

mp25 <- c(
  # 2017
  5.91, 5.88, 6.75, 6.12, 7.49, 7.21, 6.48, 7.19, 7.52, 10.21, 8.09, 6.66,
  # 2018
  7.62, 8.06, 6.52, 6.76, 7.71, 9.40, 8.40, 6.89, 9.11, 8.25, 7.66, 7.54,
  # 2019
  5.41, 7.75, 6.94, 6.55, 8.24, 6.76, 8.30, 8.94, 11.33, 7.04, 7.55, 7.65,
  # 2020
  10.70, 7.88, 5.86, 7.11, 8.16, 8.05, 6.71, 7.46, 10.37, 11.16, 8.37, 7.65,
  # 2021
  5.76, 8.25, 5.80, 7.75, 9.41, 8.19, 8.04, 8.24, 11.51, 8.80, 6.96, 7.65,
  # 2022
  9.25, 9.29, 5.72, 7.78, 9.21, 10.27, 8.17, 9.74, 11.46, 9.25, 9.30, 9.11,
  # 2023
  8.70, 7.16, 5.62, 7.10, 7.21, 7.98, 8.04, 8.80, 7.67, 8.87, 9.33, 7.17,
  # 2024
  7.88, 7.89, 7.88, 6.36, 8.57, 8.66, 10.70, 10.18, 16.74, 11.14, 7.34, 8.30
)

datas_mp25 <- seq(as.Date("2017-01-01"), as.Date("2024-12-01"), by = "month")
stopifnot(length(mp25) == length(datas_mp25))
data_mp25 <- tibble(data = datas_mp25, mp25 = mp25) %>%
  mutate(
    mp25_original = mp25,
    mp25_invalido = !is.na(mp25) & (mp25 <= 0 | mp25 > 500),
    mp25 = if_else(mp25_invalido, NA_real_, mp25),
    quality_ar = case_when(
      is.na(mp25) ~ NA_character_,
      mp25 <= 15 ~ "Boa",
      mp25 <= 25 ~ "Moderada",
      mp25 <= 50 ~ "Ruim",
      TRUE ~ "Muito Ruim"
    )
  )

estatisticas_mp25 <- data_mp25 %>%
  summarise(
    n_validos = sum(!is.na(mp25)),
    minimo = min(mp25, na.rm = TRUE),
    p25 = quantile(mp25, probs = 0.25, na.rm = TRUE, names = FALSE),
    median = median(mp25, na.rm = TRUE),
    mean = mean(mp25, na.rm = TRUE),
    p75 = quantile(mp25, probs = 0.75, na.rm = TRUE, names = FALSE),
    p90 = quantile(mp25, probs = 0.90, na.rm = TRUE, names = FALSE),
    p95 = quantile(mp25, probs = 0.95, na.rm = TRUE, names = FALSE),
    maximo = max(mp25, na.rm = TRUE),
    desvio_padrao = sd(mp25, na.rm = TRUE)
  )

salvar_csv_duplo(data_mp25, "data_mp25_classificados.csv")
salvar_csv_duplo(estatisticas_mp25, "estatisticas_mp25.csv")

auditar(
  paste0(
    "PM2.5 data integrated; ",
    sum(data_mp25$mp25_invalido, na.rm = TRUE),
    " values outside the physical range foram definidos as NA."
  )
)

# ------------------------------------------------------------------------------
# 8. INTEGRAÇÃO FINAL DOS DADOS
# ------------------------------------------------------------------------------

criar_lags <- function(df, var, max_lag = 3) {
  for(l in 0:max_lag) {
    df[[paste0(var, "_lag", l)]] <- dplyr::lag(df[[var]], l)
  }
  return(df)
}

calendario_monthly <- data.frame(
  data = seq(as.Date("2017-01-01"), as.Date("2024-12-01"), by = "month")
)

rotulos_meses_pt <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")

integrated_data <- calendario_monthly %>%
  left_join(admissions_monthly, by = "data") %>%
  left_join(weather_monthly, by = "data") %>%
  left_join(data_mp25, by = "data") %>%
  left_join(metricas_extremas_monthly, by = "data") %>%
  arrange(data) %>%
  mutate(
    admissions = coalesce(as.integer(admissions), 0L),
    deaths = coalesce(as.integer(round(deaths)), 0L),
    ano = year(data),
    mes_num = month(data),
    mes = factor(rotulos_meses_pt[mes_num], levels = rotulos_meses_pt),
    tendencia = as.numeric(data - min(data)) / 30,
    periodo_covid = ifelse(data >= as.Date("2020-03-01") & data <= as.Date("2021-12-31"), 1L, 0L),
    rate_admission_10000 = calcular_rate_segura(admissions, population_total),
    rate_mortality_hosp_10000 = calcular_rate_segura(deaths, population_total),
    case_fatality_hospitalar_percentual = calcular_rate_segura(deaths, admissions, fator = 100)
  )

max_lag_por_variable <- c(
  temp_max_mean = 6,
  temp_min_mean = 6,
  temp_amplitude_mean = 6,
  humidity_mean = 3,
  umid_min_mean = 3,
  mp25 = 6,
  periodo_covid = 0
)

for(variable_lag in names(max_lag_por_variable)) {
  integrated_data <- criar_lags(integrated_data, variable_lag, max_lag = unname(max_lag_por_variable[variable_lag]))
}

colunas_relevantes_integraceo <- c(
  "admissions",
  "deaths",
  "rate_admission_10000",
  "rate_mortality_hosp_10000",
  "temp_max_mean",
  "temp_min_mean",
  "temp_amplitude_mean",
  "humidity_mean",
  "umid_min_mean",
  "mp25",
  "heatwave_days",
  "tropical_nights",
  "days_estresse_withbinado",
  "periodo_covid"
)

completeness_base_integrada <- tibble(coluna = colunas_relevantes_integraceo) %>%
  mutate(
    n_validos = vapply(coluna, function(coluna_atual) sum(!is.na(integrated_data[[coluna_atual]])), integer(1)),
    n_NA = vapply(coluna, function(coluna_atual) sum(is.na(integrated_data[[coluna_atual]])), integer(1)),
    perc_NA = round(100 * n_NA / nrow(integrated_data), 2)
  )

salvar_csv_duplo(completeness_base_integrada, "completeness_base_integrada.csv")

predictors_principais <- c("temp_max_mean", "temp_min_mean", "temp_amplitude_mean", "humidity_mean", "umid_min_mean", "mp25")
predictors_with_muito_na <- completeness_base_integrada %>%
  filter(coluna %in% predictors_principais, perc_NA > 20)

if(nrow(predictors_with_muito_na) > 0) {
  for(i in seq_len(nrow(predictors_with_muito_na))) {
    mensagem_aviso <- paste0(
      "A variável predictora ",
      predictors_with_muito_na$coluna[i],
      " apresentou ",
      predictors_with_muito_na$perc_NA[i],
      "% de values missing na base integrada."
    )
    auditar(mensagem_aviso, "AVISO")
    warning(mensagem_aviso)
  }
}

# Filtrar meses with data válidos for cada outcome
integrated_data_admissions <- integrated_data %>% filter(!is.na(rate_admission_10000))
integrated_data_deaths <- integrated_data %>% filter(!is.na(rate_mortality_hosp_10000))

auditar(paste("Final integrated dataset:", nrow(integrated_data), "meses"))
auditar(paste("Months with admissions:", nrow(integrated_data_admissions)))
auditar(paste("Months with deaths:", nrow(integrated_data_deaths)))

# Salvar base integrada for audit
salvar_csv_duplo(integrated_data, "base_integrada_with_lags.csv")


salvar_rds_atomico(weather_monthly, file.path(dir_data_interim, "weather_monthly.rds"))
salvar_rds_atomico(data_mp25, file.path(dir_data_interim, "data_mp25.rds"))
salvar_rds_atomico(metricas_extremas_monthly, file.path(dir_data_interim, "metricas_extremas_monthly.rds"))
salvar_rds_atomico(integrated_data, file.path(dir_data_processed, "base_integrada_with_lags.rds"))
write.csv(integrated_data, file.path(dir_data_processed, "base_integrada_with_lags.csv"), row.names = FALSE)
auditar("Processed dataset saved em data_processed", "INFO")
