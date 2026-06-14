# ==============================================================================
# 06_time_series_analysis.R - Kendall correlations and descriptive time-series analyses
# ==============================================================================

if(!exists(".cmc_setup_loaded", inherits = TRUE)) {
  source(file.path("scripts", "01_setup.R"), local = FALSE)
}

base_processada <- file.path(dir_data_processed, "base_integrada_with_lags.rds")
if(!exists("integrated_data") && file.exists(base_processada)) integrated_data <- readRDS(base_processada)
if(!exists("integrated_data")) stop("Execute scripts/04_data_cleaning.R before time-series analysis.")
integrated_data_admissions <- integrated_data %>% filter(!is.na(rate_admission_10000))
integrated_data_deaths <- integrated_data %>% filter(!is.na(rate_mortality_hosp_10000))

# ------------------------------------------------------------------------------
# 9. CORRELAÇÃO DE KENDALL PARA DESFECHOS COM VARIÁVEIS CLIMÁTICAS E MP2.5
# ------------------------------------------------------------------------------

formatar_p <- function(p) {
  if(is.factor(p)) {
    p <- as.character(p)
  }

  p_num <- suppressWarnings(as.numeric(p))

  vapply(p_num, function(value) {
    if(length(value) != 1 || is.na(value) || !is.finite(value)) {
      return("NA")
    }

    if(value <= 0) {
      return("0")
    }

    if(value < 0.0001) {
      return(paste0("10^(", round(log10(value), 1), ")"))
    }

    as.character(round(value, 4))
  }, character(1))
}

ajustar_p_correlations <- function(df) {
  if(nrow(df) == 0) {
    return(df %>% mutate(p_ajust_bonf = numeric(0), p_ajust_fdr = numeric(0)))
  }

  df %>%
    mutate(
      p_ajust_bonf = p.adjust(p_value, method = "bonferroni"),
      p_ajust_fdr = p.adjust(p_value, method = "fdr")
    )
}

calcular_correlations_outcome <- function(df, outcome, variaveis) {
  variaveis_disponiveis <- intersect(variaveis, names(df))
  if(length(variaveis_disponiveis) == 0) return(tibble())

  bind_rows(lapply(variaveis_disponiveis, function(var) {
    base <- df %>%
      select(all_of(c(var, outcome))) %>%
      filter(is.finite(.data[[var]]) & is.finite(.data[[outcome]]))

    if(nrow(base) < 3) return(NULL)

    if(dplyr::n_distinct(base[[var]]) < 2 || dplyr::n_distinct(base[[outcome]]) < 2) {
      auditar(paste("Kendall correlation unavailable for", outcome, "x", var, "because of insufficient variability."), "AVISO")
      return(NULL)
    }

    teste <- tryCatch(
      cor.test(base[[var]], base[[outcome]], method = "kendall", exact = FALSE),
      error = function(e) {
        auditar(paste("cor.test failed for", outcome, "x", var, ":", e$message), "AVISO")
        NULL
      }
    )

    if(is.null(teste) || !is.finite(as.numeric(teste$estimate))) return(NULL)

    tibble(
      outcome = outcome,
      variable = var,
      lag = NA_integer_,
      tau = as.numeric(teste$estimate),
      tau_kendall = as.numeric(teste$estimate),
      p_value = teste$p.value,
      n_pares = nrow(base)
    )
  })) %>%
    ajustar_p_correlations()
}

calcular_correlations_kendall_lags <- function(df, outcome, variaveis_base, max_lags) {
  results <- list()

  for(var in variaveis_base) {
    max_lag_var <- if(var %in% names(max_lags)) as.integer(max_lags[[var]]) else 0L

    for(lag_atual in 0:max_lag_var) {
      nome_coluna_lag <- if(lag_atual == 0 && paste0(var, "_lag0") %in% names(df)) {
        paste0(var, "_lag0")
      } else if(lag_atual == 0 && var %in% names(df)) {
        var
      } else {
        paste0(var, "_lag", lag_atual)
      }

      if(!nome_coluna_lag %in% names(df)) {
        next
      }

      base <- df %>%
        select(all_of(c(nome_coluna_lag, outcome))) %>%
        filter(is.finite(.data[[nome_coluna_lag]]) & is.finite(.data[[outcome]]))

      if(nrow(base) < 3) {
        next
      }

      if(dplyr::n_distinct(base[[nome_coluna_lag]]) < 2 || dplyr::n_distinct(base[[outcome]]) < 2) {
        auditar(paste("Kendall correlation unavailable for", outcome, "x", nome_coluna_lag, "because of insufficient variability."), "AVISO")
        next
      }

      teste <- tryCatch(
        cor.test(base[[nome_coluna_lag]], base[[outcome]], method = "kendall", exact = FALSE),
        error = function(e) {
          auditar(paste("cor.test failed for", outcome, "x", nome_coluna_lag, ":", e$message), "AVISO")
          NULL
        }
      )

      if(is.null(teste) || !is.finite(as.numeric(teste$estimate))) {
        next
      }

      results[[length(results) + 1]] <- tibble(
        outcome = outcome,
        variable = var,
        lag = lag_atual,
        tau = as.numeric(teste$estimate),
        p_value = teste$p.value,
        n_pares = nrow(base)
      )
    }
  }

  if(length(results) == 0) {
    return(tibble())
  }

  bind_rows(results) %>%
    ajustar_p_correlations()
}

plotar_correlations_lag <- function(df, titulo, file_saida) {
  plot_data <- df %>%
    filter(is.finite(lag), is.finite(tau))

  if(nrow(plot_data) == 0) {
    auditar(paste("Correlation plot not generated for", titulo, "because no finite tau values were available."), "AVISO")
    return(invisible(NULL))
  }

  max_lag_plot <- max(plot_data$lag, na.rm = TRUE)

  p <- ggplot(plot_data, aes(x = lag, y = tau, color = variable, group = variable)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
    geom_line(linewidth = 1) +
    geom_point(size = 2.5) +
    scale_x_continuous(breaks = 0:max_lag_plot) +
    labs(
      title = titulo,
      x = "Monthly lag (lag)",
      y = "Kendall tau",
      color = "Variable"
    ) +
    theme_minimal()

  ggsave(file.path(dir_results_correlations, file_saida), p, width = 10, height = 6, bg = "white")
  print(p)
}

variaveis_weather <- c(
  "temp_max_mean",
  "temp_min_mean",
  "temp_amplitude_mean",
  "humidity_mean",
  "umid_min_mean",
  "mp25",
  "tropical_nights",
  "days_estresse_withbinado",
  "periodo_covid"
)
rotulos_variaveis <- c(
  temp_max_mean = "Temperature maximum mean (°C)",
  temp_min_mean = "Temperature minimum mean (°C)",
  temp_amplitude_mean = "Amplitude thermal mean (°C)",
  humidity_mean = "Humidity mean (%)",
  umid_min_mean = "Humidity minimum mean (%)",
  mp25 = "MP2.5 (ug/m3)",
  tropical_nights = "Noites tropicais (days)",
  days_estresse_withbinado = "Days of estresse withbinado",
  periodo_covid = "Indicador de period COVID-19"
)

max_lags_correlacao <- c(
  temp_max_mean = 6,
  temp_min_mean = 6,
  temp_amplitude_mean = 6,
  humidity_mean = 3,
  umid_min_mean = 3,
  mp25 = 6,
  tropical_nights = 0,
  days_estresse_withbinado = 0,
  periodo_covid = 0
)

# Correlations por lag for admission rate
correl_intern_lags <- calcular_correlations_kendall_lags(
  integrated_data_admissions,
  "rate_admission_10000",
  variaveis_weather,
  max_lags = max_lags_correlacao
)
correl_intern <- correl_intern_lags %>% filter(lag == 0)

# Correlations por lag for in-hospital mortality rate
correl_deaths_lags <- calcular_correlations_kendall_lags(
  integrated_data_deaths,
  "rate_mortality_hosp_10000",
  variaveis_weather,
  max_lags = max_lags_correlacao
)
correl_deaths <- correl_deaths_lags %>% filter(lag == 0)

salvar_csv_duplo(correl_intern_lags, "correlations_kendall_lags_admissions.csv")
salvar_csv_duplo(correl_deaths_lags, "correlations_kendall_lags_deaths.csv")

plotar_correlations_lag(
  correl_intern_lags,
  "Correlation de Kendall por lag: admission rate",
  "correlations_lag_admissions.png"
)
plotar_correlations_lag(
  correl_deaths_lags,
  "Correlation de Kendall por lag: in-hospital mortality rate",
  "correlations_lag_deaths.png"
)

data_heatmap_kendall <- bind_rows(
  correl_intern %>% mutate(outcome = "Admission rate"),
  correl_deaths %>% mutate(outcome = "In-hospital mortality rate")
) %>%
  mutate(
    variable_rotulo = unname(rotulos_variaveis[variable]),
    variable_rotulo = factor(variable_rotulo, levels = rev(unique(unname(rotulos_variaveis[variaveis_weather]))))
  )

p_heatmap_kendall <- ggplot(data_heatmap_kendall, aes(x = outcome, y = variable_rotulo, fill = tau)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.2f", tau)), size = 3.5) +
  scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 0, na.value = "grey90") +
  labs(
    title = "Kendall correlation heatmap (lag 0)",
    x = "Outcome",
    y = "Predictor",
    fill = "Tau"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(face = "bold")
  )

ggsave(file.path(dir_results_correlations, "heatmap_kendall_geral.png"), p_heatmap_kendall, width = 11, height = 8, bg = "white")
print(p_heatmap_kendall)

auditar("Kendall lag correlations calculated for admissions and deaths")

# ------------------------------------------------------------------------------
# 10. CORRELAÇÃO COM MÉTRICAS EXTREMAS
# ------------------------------------------------------------------------------

variaveis_extremas <- c(
  "temp_max_p90", "temp_max_p95", "temp_min_p90", "temp_min_p95",
  "umid_max_p90", "umid_max_p95", "umid_min_p10",
  "thermal_range_mean", "thermal_range_p95",
  "heatwave_days", "heatwave_eventos", "days_humidity_baixa",
  "tropical_nights", "days_estresse_withbinado"
)

correl_extremas_intern <- calcular_correlations_outcome(
  integrated_data_admissions,
  "rate_admission_10000",
  variaveis_extremas
)
correl_extremas_deaths <- calcular_correlations_outcome(
  integrated_data_deaths,
  "rate_mortality_hosp_10000",
  variaveis_extremas
)

salvar_csv_duplo(correl_extremas_intern, "correlations_extremas_admissions.csv")
salvar_csv_duplo(correl_extremas_deaths, "correlations_extremas_deaths.csv")

correl_todas <- bind_rows(
  correl_intern_lags %>% mutate(origem = "weather visualization_lag"),
  correl_deaths_lags %>% mutate(origem = "weather visualization_lag"),
  correl_extremas_intern %>% mutate(origem = "extrema"),
  correl_extremas_deaths %>% mutate(origem = "extrema")
) %>%
  select(outcome, variable, lag, tau, p_value, p_ajust_bonf, p_ajust_fdr, n_pares, origem)

salvar_csv_duplo(correl_todas, "correlations_consolidadas_todas.csv")

auditar("Extreme-metric correlations calculated")

# ------------------------------------------------------------------------------
# 11. PROXY DE LETALIDADE HOSPITALAR (ÓBITOS / INTERNAÇÕES)
# ------------------------------------------------------------------------------

data_case_fatality_bruta <- integrated_data %>%
  filter(!is.na(admissions), !is.na(deaths), admissions > 0) %>%
  mutate(
    razao_deaths_admissions = deaths / admissions,
    case_fatality_percentual = 100 * razao_deaths_admissions,
    case_fatality_suavizada = zoo::rollmean(case_fatality_percentual, k = 3, fill = NA, align = "center"),
    periodo_case_fatality = case_when(
      ano <= 2019 ~ "Pre-COVID (2017-2019)",
      ano <= 2021 ~ "COVID (2020-2021)",
      TRUE ~ "Pos-COVID (2022-2024)"
    ),
    mes_fator = mes
  )

# Correlations da case_fatality with temperature e heatwave
correl_case_fatality <- bind_rows(
  calcular_correlations_outcome(data_case_fatality_bruta, "razao_deaths_admissions", c("temp_max_mean", "heatwave_days")) %>%
    mutate(rotulo = ifelse(variable == "temp_max_mean", "Temperature maximum", "Days of heatwave"))
)

salvar_csv_duplo(correl_case_fatality, "correlations_case_fatality.csv")

tendencia_mankendall_case_fatality_obj <- Kendall::MannKendall(na.omit(data_case_fatality_bruta$razao_deaths_admissions))
tendencia_mankendall_case_fatality <- tibble(
  series = "razao_deaths_admissions",
  tau = as.numeric(tendencia_mankendall_case_fatality_obj$tau),
  p_value = as.numeric(tendencia_mankendall_case_fatality_obj$sl),
  decisao = ifelse(
    as.numeric(tendencia_mankendall_case_fatality_obj$sl) < 0.05,
    "Trend monotônica detectada",
    "Sem evidence de trend monotônica"
  )
)

case_fatality_periodo_covid <- data_case_fatality_bruta %>%
  group_by(periodo_case_fatality) %>%
  summarise(
    n_meses = n(),
    case_fatality_mean = mean(case_fatality_percentual, na.rm = TRUE),
    case_fatality_median = median(case_fatality_percentual, na.rm = TRUE),
    p25 = quantile(case_fatality_percentual, probs = 0.25, na.rm = TRUE, names = FALSE),
    p75 = quantile(case_fatality_percentual, probs = 0.75, na.rm = TRUE, names = FALSE),
    .groups = "drop"
  )

teste_kruskal_case_fatality_periodo_covid_obj <- kruskal.test(
  case_fatality_percentual ~ periodo_case_fatality,
  data = data_case_fatality_bruta %>% filter(!is.na(case_fatality_percentual), !is.na(periodo_case_fatality))
)

teste_kruskal_case_fatality_periodo_covid <- tibble(
  teste = "Kruskal-Wallis",
  estatistica = as.numeric(teste_kruskal_case_fatality_periodo_covid_obj$statistic),
  gl = as.numeric(teste_kruskal_case_fatality_periodo_covid_obj$formeter),
  p_value = teste_kruskal_case_fatality_periodo_covid_obj$p.value,
  decisao = ifelse(
    teste_kruskal_case_fatality_periodo_covid_obj$p.value < 0.05,
    "Differences de case_fatality entre periods COVID detectadas",
    "Sem difference estatisticamente detectável entre periods COVID"
  )
)

salvar_csv_duplo(tendencia_mankendall_case_fatality, "tendencia_mankendall_case_fatality.csv")
salvar_csv_duplo(case_fatality_periodo_covid, "case_fatality_periodo_covid.csv")
salvar_csv_duplo(teste_kruskal_case_fatality_periodo_covid, "teste_kruskal_case_fatality_periodo_covid.csv")

auditar(
  paste0(
    "Mann-Kendall test for case fatality: tau = ",
    round(tendencia_mankendall_case_fatality$tau, 3),
    "; p = ",
    formatar_p(tendencia_mankendall_case_fatality$p_value),
    "."
  ),
  ifelse(tendencia_mankendall_case_fatality$p_value < 0.05, "AVISO", "INFO")
)

auditar("Case fatality proxy calculated and correlations completed")


correlations_kendall_lags <- bind_rows(correl_intern_lags, correl_deaths_lags)
correlations_extremos <- bind_rows(correl_extremas_intern, correl_extremas_deaths)

time_series_outputs <- list(
  correl_intern = correl_intern,
  correl_deaths = correl_deaths,
  correl_intern_lags = correl_intern_lags,
  correl_deaths_lags = correl_deaths_lags,
  correlations_kendall_lags = correlations_kendall_lags,
  correlations_extremos = correlations_extremos,
  correl_case_fatality = correl_case_fatality,
  data_case_fatality_bruta = data_case_fatality_bruta,
  tendencia_mankendall_case_fatality = tendencia_mankendall_case_fatality,
  teste_kruskal_case_fatality_periodo_covid = teste_kruskal_case_fatality_periodo_covid
)

salvar_rds_atomico(correlations_kendall_lags, file.path(dir_data_interim, "correlations_kendall_lags.rds"))
salvar_rds_atomico(correlations_extremos, file.path(dir_data_interim, "correlations_extremos.rds"))
salvar_rds_atomico(time_series_outputs, file.path(dir_data_interim, "time_series_outputs.rds"))
auditar("Correlation and time-series analyses saved", "INFO")
