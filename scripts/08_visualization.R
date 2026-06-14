# ==============================================================================
# 08_visualization.R - Publication-quality figures
# ==============================================================================

if(!exists(".cmc_setup_loaded", inherits = TRUE)) {
  source(file.path("scripts", "01_setup.R"), local = FALSE)
}

base_processada <- file.path(dir_data_processed, "base_integrada_with_lags.rds")
if(!exists("integrated_data") && file.exists(base_processada)) integrated_data <- readRDS(base_processada)
if(!exists("integrated_data")) stop("Execute scripts/04_data_cleaning.R before visualization.")
corr_lags_path <- file.path(dir_data_interim, "correlations_kendall_lags.rds")
if(!exists("correlations_kendall_lags") && file.exists(corr_lags_path)) correlations_kendall_lags <- readRDS(corr_lags_path)
if(!exists("correlations_kendall_lags")) stop("Execute scripts/06_time_series_analysis.R before visualization.")
time_series_outputs_path <- file.path(dir_data_interim, "time_series_outputs.rds")
if(file.exists(time_series_outputs_path)) {
  time_series_outputs <- readRDS(time_series_outputs_path)
  list2env(time_series_outputs, envir = .GlobalEnv)
}
if(!exists("correl_intern") || !exists("correl_deaths") || !exists("data_case_fatality_bruta")) {
  stop("Execute scripts/06_time_series_analysis.R before visualization to generate correlations and case fatality outputs.")
}
weather_data_path <- file.path(dir_data_interim, "weather_data_daily_limpo.rds")
if(!exists("weather_data") && file.exists(weather_data_path)) weather_data <- readRDS(weather_data_path)
if(!exists("weather_data")) stop("Execute scripts/03_download_inmet.R before visualization weather visualization.")

# ------------------------------------------------------------------------------
# 13. GRÁFICOS EXPLORATÓRIOS
# ------------------------------------------------------------------------------

selecionar_rotulos_extremos <- function(df, var_y) {
  if(!"data" %in% names(df) || nrow(df) == 0) {
    return(tibble())
  }

  maiores <- df %>%
    arrange(desc(.data[[var_y]])) %>%
    slice_head(n = 3)

  menores <- df %>%
    arrange(.data[[var_y]]) %>%
    slice_head(n = 3)

  bind_rows(maiores, menores) %>%
    distinct(data, .keep_all = TRUE) %>%
    mutate(rotulo_mes = format(data, "%b/%Y"))
}

# Função auxiliar for gráfico de dispersão with models interpretáveis
criar_grafico_dispersao <- function(df, var_x, var_y, correlacao, titulo, x_lab, y_lab, x_offset = 0.5) {
  plot_data <- df %>%
    filter(is.finite(.data[[var_x]]), is.finite(.data[[var_y]]))

  if(nrow(plot_data) < 3) {
    return(invisible(NULL))
  }

  label_data <- selecionar_rotulos_extremos(plot_data, var_y)

  amplitude_x <- diff(range(plot_data[[var_x]], na.rm = TRUE))
  x_pos <- min(plot_data[[var_x]], na.rm = TRUE) + ifelse(amplitude_x > 0, x_offset * amplitude_x, 0)
  y_pos <- max(plot_data[[var_y]], na.rm = TRUE) * 0.95
  rotulo_correlacao <- if(nrow(correlacao) > 0) {
    paste0("tau = ", round(correlacao$tau[1], 3), "\np = ", formatar_p(correlacao$p_value[1]))
  } else {
    "Correlation unavailable"
  }

  p <- ggplot(plot_data, aes(x = .data[[var_x]], y = .data[[var_y]])) +
    geom_point(alpha = 0.7, color = "steelblue") +
    geom_smooth(method = "lm", se = TRUE, color = "grey30", fill = "grey80", alpha = 0.25) +
    geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), se = TRUE, color = "firebrick", fill = "mistyrose", alpha = 0.20) +
    ggrepel::geom_label_repel(
      data = label_data,
      aes(label = rotulo_mes),
      size = 3,
      fill = "white",
      label.size = 0.2,
      min.segment.length = 0,
      alpha = 0.95,
      show.legend = FALSE
    ) +
    annotate(
      "text",
      x = x_pos,
      y = y_pos,
      label = rotulo_correlacao,
      hjust = 0,
      vjust = 1,
      size = 4,
      fontface = "bold"
    ) +
    labs(
      title = titulo,
      x = x_lab,
      y = y_lab,
      caption = "Gray line = LM; red line = GAM"
    ) +
    theme_minimal()

  ggsave(file.path(dir_figures, paste0("scatter_", var_x, "_", var_y, ".png")), p, width = 8, height = 6, bg = "white")
  print(p)
}

variaveis_weather_plot <- setdiff(variaveis_weather, "periodo_covid")

# Gráficos de dispersão for rates de admission
for(var in variaveis_weather_plot) {
  corr <- correl_intern %>% filter(variable == var, lag == 0)
  if(nrow(corr) > 0) {
    criar_grafico_dispersao(
      integrated_data_admissions,
      var,
      "rate_admission_10000",
      corr,
      paste("Admission rate vs", unname(rotulos_variaveis[var])),
      unname(rotulos_variaveis[var]),
      "Admission rate per 10,000 inhabitants",
      x_offset = 0.5
    )
  }
}

# Gráficos de dispersão for rates de mortality hospitalar
for(var in variaveis_weather_plot) {
  corr <- correl_deaths %>% filter(variable == var, lag == 0)
  if(nrow(corr) > 0) {
    criar_grafico_dispersao(
      integrated_data_deaths,
      var,
      "rate_mortality_hosp_10000",
      corr,
      paste("In-hospital mortality rate vs", unname(rotulos_variaveis[var])),
      unname(rotulos_variaveis[var]),
      "In-hospital mortality rate per 10,000 inhabitants",
      x_offset = 0.5
    )
  }
}

calcular_fator_escala <- function(referencia, auxiliar) {
  max_ref <- max(referencia, na.rm = TRUE)
  max_aux <- max(auxiliar, na.rm = TRUE)

  if(!is.finite(max_ref) || !is.finite(max_aux) || max_aux == 0) {
    return(1)
  }

  max_ref / max_aux
}

fator_temp_max_intern <- calcular_fator_escala(integrated_data_admissions$rate_admission_10000, integrated_data_admissions$temp_max_mean)
fator_temp_min_intern <- calcular_fator_escala(integrated_data_admissions$rate_admission_10000, integrated_data_admissions$temp_min_mean)
fator_humidity_intern <- calcular_fator_escala(integrated_data_admissions$rate_admission_10000, integrated_data_admissions$humidity_mean)
fator_mp25_intern <- calcular_fator_escala(integrated_data_admissions$rate_admission_10000, integrated_data_admissions$mp25)

fator_temp_max_deaths <- calcular_fator_escala(integrated_data_deaths$rate_mortality_hosp_10000, integrated_data_deaths$temp_max_mean)
fator_temp_min_deaths <- calcular_fator_escala(integrated_data_deaths$rate_mortality_hosp_10000, integrated_data_deaths$temp_min_mean)
fator_humidity_deaths <- calcular_fator_escala(integrated_data_deaths$rate_mortality_hosp_10000, integrated_data_deaths$humidity_mean)
fator_mp25_deaths <- calcular_fator_escala(integrated_data_deaths$rate_mortality_hosp_10000, integrated_data_deaths$mp25)

# Time series withbinada (admission rate)
p_series_intern <- ggplot(integrated_data_admissions, aes(x = data)) +
  geom_line(aes(y = rate_admission_10000, color = "Admission rate"), linewidth = 1) +
  geom_line(aes(y = temp_max_mean * fator_temp_max_intern, color = "Temp. max. rescaled"), linewidth = 0.8) +
  geom_line(aes(y = temp_min_mean * fator_temp_min_intern, color = "Temp. min. rescaled"), linewidth = 0.8, linetype = "dashed") +
  geom_line(aes(y = humidity_mean * fator_humidity_intern, color = "Humidity mean rescaled"), linewidth = 0.8, linetype = "dotted") +
  geom_line(aes(y = mp25 * fator_mp25_intern, color = "MP2.5 rescaled"), linewidth = 0.9, linetype = "longdash") +
  scale_color_manual(values = c(
    "Admission rate" = "darkred",
    "Temp. max. rescaled" = "steelblue",
    "Temp. min. rescaled" = "deepskyblue4",
    "Humidity mean rescaled" = "darkgreen",
    "MP2.5 rescaled" = "darkorange3"
  )) +
  labs(
    title = "Time series: admission rate, weather variables, and PM2.5 (2017-2024)",
    x = "Date",
    y = "Rate per 10,000 inhabitants / rescaled variables",
    color = "Variable"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")
ggsave(file.path(dir_figures, "time_series_admissions.png"), p_series_intern, width = 14, height = 7, bg = "white")
print(p_series_intern)

# Time series withbinada (in-hospital mortality rate)
p_series_deaths <- ggplot(integrated_data_deaths, aes(x = data)) +
  geom_line(aes(y = rate_mortality_hosp_10000, color = "In-hospital mortality rate"), linewidth = 1) +
  geom_line(aes(y = temp_max_mean * fator_temp_max_deaths, color = "Temp. max. rescaled"), linewidth = 0.8) +
  geom_line(aes(y = temp_min_mean * fator_temp_min_deaths, color = "Temp. min. rescaled"), linewidth = 0.8, linetype = "dashed") +
  geom_line(aes(y = humidity_mean * fator_humidity_deaths, color = "Humidity mean rescaled"), linewidth = 0.8, linetype = "dotted") +
  geom_line(aes(y = mp25 * fator_mp25_deaths, color = "MP2.5 rescaled"), linewidth = 0.9, linetype = "longdash") +
  scale_color_manual(values = c(
    "In-hospital mortality rate" = "black",
    "Temp. max. rescaled" = "steelblue",
    "Temp. min. rescaled" = "deepskyblue4",
    "Humidity mean rescaled" = "darkgreen",
    "MP2.5 rescaled" = "darkorange3"
  )) +
  labs(
    title = "Time series: in-hospital mortality rate, weather variables, and PM2.5 (2017-2024)",
    x = "Date",
    y = "Rate per 10,000 inhabitants / rescaled variables",
    color = "Variable"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")
ggsave(file.path(dir_figures, "time_series_deaths.png"), p_series_deaths, width = 14, height = 7, bg = "white")
print(p_series_deaths)

# Boxplot monthly das rates
p_box_intern <- ggplot(integrated_data_admissions, aes(x = mes, y = rate_admission_10000)) +
  geom_boxplot(fill = "lightblue", alpha = 0.7) +
  labs(title = "Monthly distribution of admission rate", x = "Month", y = "Rate per 10,000 inhabitants") +
  theme_minimal()
ggsave(file.path(dir_figures, "boxplot_monthly_admissions.png"), p_box_intern, width = 10, height = 6, bg = "white")
print(p_box_intern)

p_box_deaths <- ggplot(integrated_data_deaths, aes(x = mes, y = rate_mortality_hosp_10000)) +
  geom_boxplot(fill = "lightblue", alpha = 0.7) +
  labs(title = "Monthly distribution of in-hospital mortality rate", x = "Month", y = "Rate per 10,000 inhabitants") +
  theme_minimal()
ggsave(file.path(dir_figures, "boxplot_monthly_deaths.png"), p_box_deaths, width = 10, height = 6, bg = "white")
print(p_box_deaths)

# Boxplot das variables weather e MP2.5 (data daily)
weather_data_box <- weather_data %>%
  select(tair_max_c, tair_min_c, rh_max_porc, rh_min_porc) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "value")
data_mp25_box <- integrated_data %>% select(mp25) %>% filter(!is.na(mp25)) %>% mutate(variable = "mp25", value = mp25)
data_box <- bind_rows(weather_data_box, data_mp25_box) %>%
  mutate(variable = case_when(
    variable == "tair_max_c" ~ "Temperature maximum (deg C)",
    variable == "tair_min_c" ~ "Temperature minimum (deg C)",
    variable == "rh_max_porc" ~ "Humidity maximum (%)",
    variable == "rh_min_porc" ~ "Humidity minimum (%)",
    variable == "mp25" ~ "MP2.5 (ug/m3)",
    TRUE ~ variable
  )) %>%
  filter(is.finite(value))
p_box_weather <- ggplot(data_box, aes(x = variable, y = value, fill = variable)) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.5) +
  labs(title = "Distribution of weather variables and PM2.5 (2017-2024)", x = "Variable", y = "Value") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave(file.path(dir_figures, "boxplot_weather_mp25.png"), p_box_weather, width = 10, height = 6, bg = "white")
print(p_box_weather)

# Gráficos with metrics extremas
p_amplitude_intern <- ggplot(
  integrated_data_admissions %>%
    filter(is.finite(thermal_range_mean), is.finite(rate_admission_10000),
           is.finite(heatwave_days), is.finite(temp_max_p95)),
  aes(x = thermal_range_mean, y = rate_admission_10000)
) +
  geom_point(aes(size = heatwave_days, color = temp_max_p95), alpha = 0.85) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), se = TRUE, color = "black", fill = "grey80", alpha = 0.2) +
  scale_color_viridis_c(option = "rocket") +
  labs(
    title = "Admission rate vs mean daily thermal range",
    x = "Mean monthly thermal range (deg C)",
    y = "Admission rate per 10,000 inhabitants",
    color = "Temp. max. P95",
    size = "Days of heatwave"
  ) +
  theme_minimal()
ggsave(file.path(dir_figures, "thermal_range_admissions.png"), p_amplitude_intern, width = 10, height = 6, bg = "white")
print(p_amplitude_intern)

p_amplitude_deaths <- ggplot(
  integrated_data_deaths %>%
    filter(is.finite(thermal_range_mean), is.finite(rate_mortality_hosp_10000),
           is.finite(heatwave_days), is.finite(temp_max_p95)),
  aes(x = thermal_range_mean, y = rate_mortality_hosp_10000)
) +
  geom_point(aes(size = heatwave_days, color = temp_max_p95), alpha = 0.85) +
  geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), se = TRUE, color = "black", fill = "grey80", alpha = 0.2) +
  scale_color_viridis_c(option = "rocket") +
  labs(
    title = "In-hospital mortality rate vs mean daily thermal range",
    x = "Mean monthly thermal range (deg C)",
    y = "In-hospital mortality rate per 10,000 inhabitants",
    color = "Temp. max. P95",
    size = "Days of heatwave"
  ) +
  theme_minimal()
ggsave(file.path(dir_figures, "thermal_range_deaths.png"), p_amplitude_deaths, width = 10, height = 6, bg = "white")
print(p_amplitude_deaths)

p_heatwave_intern <- ggplot(
  integrated_data_admissions %>%
    filter(is.finite(heatwave_days), is.finite(rate_admission_10000), is.finite(umid_min_p10)),
  aes(x = heatwave_days, y = rate_admission_10000)
) +
  geom_jitter(aes(color = umid_min_p10), width = 0.2, height = 0, size = 3, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, color = "black", alpha = 0.2) +
  scale_color_viridis_c(option = "cividis") +
  labs(
    title = "Admission rate vs heatwave days",
    x = "Days of heatwave in the month",
    y = "Admission rate per 10,000 inhabitants",
    color = "Humidity min. P10"
  ) +
  theme_minimal()
ggsave(file.path(dir_figures, "heatwave_admissions.png"), p_heatwave_intern, width = 10, height = 6, bg = "white")
print(p_heatwave_intern)

p_heatwave_deaths <- ggplot(
  integrated_data_deaths %>%
    filter(is.finite(heatwave_days), is.finite(rate_mortality_hosp_10000), is.finite(umid_min_p10)),
  aes(x = heatwave_days, y = rate_mortality_hosp_10000)
) +
  geom_jitter(aes(color = umid_min_p10), width = 0.2, height = 0, size = 3, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, color = "black", alpha = 0.2) +
  scale_color_viridis_c(option = "cividis") +
  labs(
    title = "In-hospital mortality rate vs heatwave days",
    x = "Days of heatwave in the month",
    y = "In-hospital mortality rate per 10,000 inhabitants",
    color = "Humidity min. P10"
  ) +
  theme_minimal()
ggsave(file.path(dir_figures, "heatwave_deaths.png"), p_heatwave_deaths, width = 10, height = 6, bg = "white")
print(p_heatwave_deaths)

# Case fatality proxy: série temporal
p_case_fatality_series <- ggplot(
  data_case_fatality_bruta %>%
    filter(is.finite(case_fatality_percentual), is.finite(heatwave_days), is.finite(temp_max_mean)),
  aes(x = data, y = case_fatality_percentual)
) +
  geom_line(color = "firebrick4", linewidth = 0.9) +
  geom_line(aes(y = case_fatality_suavizada), color = "black", linewidth = 1, na.rm = TRUE) +
  geom_point(aes(size = heatwave_days, color = temp_max_mean), alpha = 0.85) +
  scale_color_viridis_c(option = "magma") +
  labs(
    title = "Crude in-hospital case fatality proxy over time",
    subtitle = "Monthly deaths/admissions ratio (%) with centered 3-month moving average",
    x = "Date",
    y = "Deaths / admissions (%)",
    color = "Temp. max. mean",
    size = "Days of heatwave"
  ) +
  theme_minimal()
ggsave(file.path(dir_figures, "case_fatality_series.png"), p_case_fatality_series, width = 12, height = 6, bg = "white")
print(p_case_fatality_series)

# Case fatality vs temperature maximum
p_case_fatality_temp <- ggplot(
  data_case_fatality_bruta %>%
    filter(is.finite(temp_max_mean), is.finite(case_fatality_percentual), is.finite(heatwave_days), is.finite(mes_num)),
  aes(x = temp_max_mean, y = case_fatality_percentual)
) +
  geom_point(aes(size = heatwave_days, color = mes_num), alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, color = "black", alpha = 0.2) +
  scale_color_viridis_c(option = "turbo") +
  labs(
    title = "Case fatality vs temperature maximum mean",
    x = "Temperature maximum mean (deg C)",
    y = "Deaths / admissions (%)",
    color = "Month",
    size = "Days of heatwave"
  ) +
  theme_minimal()
ggsave(file.path(dir_figures, "case_fatality_temp_max.png"), p_case_fatality_temp, width = 10, height = 6, bg = "white")
print(p_case_fatality_temp)

# Case fatality vs heatwave
p_case_fatality_heatwave <- ggplot(
  data_case_fatality_bruta %>%
    filter(is.finite(heatwave_days), is.finite(case_fatality_percentual), is.finite(temp_max_mean), is.finite(mp25)),
  aes(x = heatwave_days, y = case_fatality_percentual)
) +
  geom_jitter(aes(color = temp_max_mean, size = mp25), width = 0.2, height = 0, alpha = 0.85) +
  geom_smooth(method = "lm", se = TRUE, color = "black", alpha = 0.2) +
  scale_color_viridis_c(option = "plasma") +
  labs(
    title = "Case fatality vs heatwave days",
    x = "Days of heatwave in the month",
    y = "Deaths / admissions (%)",
    color = "Temp. max. mean",
    size = "MP2.5"
  ) +
  theme_minimal()
ggsave(file.path(dir_figures, "case_fatality_heatwave.png"), p_case_fatality_heatwave, width = 10, height = 6, bg = "white")
print(p_case_fatality_heatwave)

case_fatality_mes <- data_case_fatality_bruta %>%
  group_by(mes_num, mes) %>%
  summarise(
    mean_case_fatality = mean(case_fatality_percentual, na.rm = TRUE),
    mean_heatwave = mean(heatwave_days, na.rm = TRUE),
    mean_temp_max = mean(temp_max_mean, na.rm = TRUE),
    .groups = "drop"
  )
p_case_fatality_mes <- ggplot(case_fatality_mes, aes(x = reorder(as.character(mes), mes_num), y = mean_case_fatality)) +
  geom_col(fill = "indianred3", alpha = 0.9) +
  geom_point(aes(size = mean_heatwave, color = mean_temp_max), alpha = 0.9) +
  scale_color_viridis_c(option = "inferno") +
  labs(
    title = "Mean case fatality proxy by calendar month",
    x = "Month",
    y = "Mean deaths / admissions (%)",
    color = "Temp. max. mean",
    size = "Mean heatwave days"
  ) +
  theme_minimal()
ggsave(file.path(dir_figures, "case_fatality_por_mes.png"), p_case_fatality_mes, width = 11, height = 6, bg = "white")
print(p_case_fatality_mes)

seasonality_outcomes <- integrated_data %>%
  group_by(mes_num, mes) %>%
  summarise(
    rate_admission_mean = mean(rate_admission_10000, na.rm = TRUE),
    rate_mortality_mean = mean(rate_mortality_hosp_10000, na.rm = TRUE),
    temp_max_mean = mean(temp_max_mean, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(rate_admission_mean, rate_mortality_mean),
    names_to = "outcome",
    values_to = "rate_mean"
  ) %>%
  mutate(
    outcome = recode(
      outcome,
      rate_admission_mean = "Rate mean de admission",
      rate_mortality_mean = "Rate mean de mortality hospitalar"
    )
  )

p_seasonality_polar <- ggplot(seasonality_outcomes, aes(x = mes, y = rate_mean, fill = temp_max_mean)) +
  geom_col(color = "white", alpha = 0.95) +
  coord_polar() +
  facet_wrap(~ outcome) +
  scale_fill_viridis_c(option = "magma") +
  labs(
    title = "Polar seasonality of outcomes by calendar month",
    x = "Month",
    y = "Mean rate per 10,000 inhabitants",
    fill = "Temp. max. mean"
  ) +
  theme_minimal()

ggsave(file.path(dir_figures, "seasonality_polar_outcomes.png"), p_seasonality_polar, width = 12, height = 7, bg = "white")
print(p_seasonality_polar)

plotar_heatmap_anomes <- function(df, variable, titulo, caminho_saida) {
  p <- ggplot(df, aes(x = factor(mes_num, levels = 1:12, labels = rotulos_meses_pt), y = factor(ano), fill = .data[[variable]])) +
    geom_tile(color = "white") +
    scale_fill_viridis_c(option = "cividis", na.value = "grey90") +
    labs(
      title = titulo,
      x = "Month",
      y = "Ano",
      fill = "Rate"
    ) +
    theme_minimal()

  ggsave(caminho_saida, p, width = 11, height = 6, bg = "white")
  print(p)
}

plotar_heatmap_anomes(
  integrated_data,
  "rate_admission_10000",
  "Heatmap ano × month da admission rate",
  file.path(dir_figures, "heatmap_anomes_admissions.png")
)

plotar_heatmap_anomes(
  integrated_data,
  "rate_mortality_hosp_10000",
  "Heatmap ano × month da in-hospital mortality rate",
  file.path(dir_figures, "heatmap_anomes_deaths.png")
)

# Painel withbinado: MP2.5 e humidity mean vs outcomes em rate
montar_grafico_dispersao_painel <- function(df, var_x, var_y, correlacao, titulo, x_lab, y_lab, x_offset = 0.5) {
  plot_data <- df %>%
    filter(is.finite(.data[[var_x]]), is.finite(.data[[var_y]]))

  if(nrow(plot_data) < 3) {
    return(
      ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = paste("Date insufficients for", titulo), size = 5) +
        labs(title = titulo, x = x_lab, y = y_lab) +
        theme_void()
    )
  }

  amplitude_x <- diff(range(plot_data[[var_x]], na.rm = TRUE))
  x_pos <- min(plot_data[[var_x]], na.rm = TRUE) + ifelse(amplitude_x > 0, x_offset * amplitude_x, 0)
  y_pos <- max(plot_data[[var_y]], na.rm = TRUE) * 0.95
  rotulo_correlacao <- if(nrow(correlacao) > 0) {
    paste0("tau = ", round(correlacao$tau[1], 3), "\np = ", formatar_p(correlacao$p_value[1]))
  } else {
    "Correlation unavailable"
  }

  ggplot(plot_data, aes(x = .data[[var_x]], y = .data[[var_y]])) +
    geom_point(alpha = 0.7, color = "steelblue") +
    geom_smooth(method = "lm", se = TRUE, color = "grey30", fill = "grey80", alpha = 0.25) +
    geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), se = TRUE, color = "firebrick", fill = "mistyrose", alpha = 0.20) +
    annotate(
      "text",
      x = x_pos,
      y = y_pos,
      label = rotulo_correlacao,
      hjust = 0,
      vjust = 1,
      size = 4,
      fontface = "bold"
    ) +
    labs(
      title = titulo,
      x = x_lab,
      y = y_lab,
      caption = "Gray line = LM; red line = GAM"
    ) +
    theme_minimal()
}

desenhar_grade_graficos_2x2 <- function(lista_graficos, titulo_principal = NULL) {
  grid::grid.newpage()

  if(is.null(titulo_principal)) {
    grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 2)))
    for(i in seq_along(lista_graficos)) {
      linha <- ceiling(i / 2)
      coluna <- ifelse(i %% 2 == 1, 1, 2)
      print(lista_graficos[[i]], vp = grid::viewport(layout.pos.row = linha, layout.pos.col = coluna))
    }
    grid::popViewport()
    return(invisible(NULL))
  }

  grid::pushViewport(
    grid::viewport(
      layout = grid::grid.layout(
        nrow = 3,
        ncol = 2,
        heights = grid::unit(c(0.08, 0.46, 0.46), c("npc", "npc", "npc"))
      )
    )
  )

  grid::grid.text(
    titulo_principal,
    vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1:2),
    gp = grid::gpar(fontsize = 16, fontface = "bold")
  )

  for(i in seq_along(lista_graficos)) {
    linha <- ifelse(i <= 2, 2, 3)
    coluna <- ifelse(i %% 2 == 1, 1, 2)
    print(lista_graficos[[i]], vp = grid::viewport(layout.pos.row = linha, layout.pos.col = coluna))
  }

  grid::popViewport()
  invisible(NULL)
}

salvar_grade_graficos_2x2 <- function(lista_graficos, file_saida, titulo_principal = NULL,
                                      largura = 14, altura = 10, resolucao = 300) {
  png(filename = file_saida, width = largura, height = altura, units = "in", res = resolucao, bg = "white")
  on.exit(dev.off(), add = TRUE)
  desenhar_grade_graficos_2x2(lista_graficos, titulo_principal = titulo_principal)
}

criar_painel_quatro_graficos_weather_outcomes <- function() {
  graficos_painel <- list(
    montar_grafico_dispersao_painel(
      integrated_data_admissions,
      "mp25",
      "rate_admission_10000",
      correl_intern %>% filter(variable == "mp25", lag == 0),
      "MP2.5 vs admission rate",
      unname(rotulos_variaveis["mp25"]),
      "Admission rate per 10,000 inhabitants"
    ),
    montar_grafico_dispersao_painel(
      integrated_data_deaths,
      "mp25",
      "rate_mortality_hosp_10000",
      correl_deaths %>% filter(variable == "mp25", lag == 0),
      "MP2.5 vs in-hospital mortality rate",
      unname(rotulos_variaveis["mp25"]),
      "In-hospital mortality rate per 10,000 inhabitants"
    ),
    montar_grafico_dispersao_painel(
      integrated_data_admissions,
      "humidity_mean",
      "rate_admission_10000",
      correl_intern %>% filter(variable == "humidity_mean", lag == 0),
      "Humidity mean vs admission rate",
      unname(rotulos_variaveis["humidity_mean"]),
      "Admission rate per 10,000 inhabitants"
    ),
    montar_grafico_dispersao_painel(
      integrated_data_deaths,
      "humidity_mean",
      "rate_mortality_hosp_10000",
      correl_deaths %>% filter(variable == "humidity_mean", lag == 0),
      "Humidity mean vs in-hospital mortality rate",
      unname(rotulos_variaveis["humidity_mean"]),
      "In-hospital mortality rate per 10,000 inhabitants"
    )
  )

  desenhar_grade_graficos_2x2(
    graficos_painel,
    titulo_principal = "MP2.5 e humidity mean vs outcomes em rate"
  )

  salvar_grade_graficos_2x2(
    graficos_painel,
    file_saida = file.path(dir_figures, "painel_mp25_humidity_outcomes.png"),
    titulo_principal = "MP2.5 e humidity mean vs outcomes em rate"
  )

  auditar("Joint MP2.5 and mean humidity panel saved successfully", "INFO")
}

criar_painel_quatro_graficos_weather_outcomes()

# ------------------------------------------------------------------------------
# 14. SÉRIE TEMPORAL INTEGRADA COM TODOS OS INDICADORES
# ------------------------------------------------------------------------------

padronizar_time_series <- function(x) {
  if(all(is.na(x))) {
    return(rep(NA_real_, length(x)))
  }

  desvio_padrao <- sd(x, na.rm = TRUE)

  if(is.na(desvio_padrao) || desvio_padrao == 0) {
    return(rep(0, length(x)))
  }

  (x - mean(x, na.rm = TRUE)) / desvio_padrao
}

variaveis_series_integrada <- c(
  "rate_admission_10000",
  "rate_mortality_hosp_10000",
  "temp_max_mean",
  "temp_min_mean",
  "humidity_mean",
  "umid_min_mean",
  "mp25"
)

rotulos_series_integrada <- c(
  rate_admission_10000 = "Admission rate",
  rate_mortality_hosp_10000 = "In-hospital mortality rate",
  temp_max_mean = "Temp. max. mean",
  temp_min_mean = "Temp. min. mean",
  humidity_mean = "Humidity mean",
  umid_min_mean = "Humidity minimum mean",
  mp25 = "MP2.5"
)

data_series_integrada <- integrated_data %>%
  select(data, all_of(variaveis_series_integrada)) %>%
  pivot_longer(
    cols = -data,
    names_to = "variable",
    values_to = "value"
  ) %>%
  group_by(variable) %>%
  mutate(value_standardized = padronizar_time_series(value)) %>%
  ungroup() %>%
  mutate(
    variable = factor(
      variable,
      levels = variaveis_series_integrada,
      labels = unname(rotulos_series_integrada[variaveis_series_integrada])
    )
  )

p_series_integrada <- ggplot(
  data_series_integrada %>% filter(is.finite(value_standardized)),
  aes(x = data, y = value_standardized, color = variable, linetype = variable)
) +
  geom_rect(
    inherit.aes = FALSE,
    aes(
      xmin = as.Date("2020-03-01"),
      xmax = as.Date("2021-12-31"),
      ymin = -Inf,
      ymax = Inf
    ),
    fill = "grey70",
    alpha = 0.15
  ) +
  geom_line(linewidth = 0.9, alpha = 0.9, na.rm = TRUE) +
  scale_color_manual(values = c(
    "Admission rate" = "darkred",
    "In-hospital mortality rate" = "black",
    "Temp. max. mean" = "steelblue",
    "Temp. min. mean" = "deepskyblue4",
    "Humidity mean" = "darkgreen",
    "Humidity minimum mean" = "olivedrab4",
    "MP2.5" = "darkorange3"
  )) +
  scale_linetype_manual(values = c(
    "Admission rate" = "solid",
    "In-hospital mortality rate" = "longdash",
    "Temp. max. mean" = "solid",
    "Temp. min. mean" = "dashed",
    "Humidity mean" = "dotted",
    "Humidity minimum mean" = "dotdash",
    "MP2.5" = "twodash"
  )) +
  labs(
    title = "Integrated time series of outcome rates, weather, and PM2.5 (2017-2024)",
    subtitle = "All series were standardized as z-scores for withparison on the same scale",
    x = "Date",
    y = "Value standardized (z-score)",
    color = "Variable",
    linetype = "Variable"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    plot.title = element_text(face = "bold")
  ) +
  annotate(
    "text",
    x = as.Date("2020-12-15"),
    y = max(data_series_integrada$value_standardized, na.rm = TRUE),
    label = "COVID-19 period",
    color = "grey30",
    size = 4,
    fontface = "bold"
  )

ggsave(file.path(dir_figures, "time_series_integrated_all.png"), p_series_integrada, width = 14, height = 8, bg = "white")
print(p_series_integrada)

auditar("Integrated time series with all indicators saved successfully", "INFO")

prepare_series_stl <- function(df, variable) {
  values <- df[[variable]]

  if(any(is.na(values))) {
    values <- zoo::na.approx(values, na.rm = FALSE)
    values <- zoo::na.locf(values, na.rm = FALSE)
    values <- zoo::na.locf(values, na.rm = FALSE, fromLast = TRUE)
  }

  ts(
    values,
    start = c(year(min(df$data)), month(min(df$data))),
    frequency = 12
  )
}

executar_decomposition_stl <- function(df, variable, nome_saida) {
  series_ts <- prepare_series_stl(df, variable)
  decomposition <- stats::stl(series_ts, s.window = "periodic")

  withponentes <- tibble(
    data = df$data,
    observed = as.numeric(series_ts),
    tendencia = as.numeric(decomposition$time.series[, "trend"]),
    seasonality = as.numeric(decomposition$time.series[, "seasonal"]),
    residuo = as.numeric(decomposition$time.series[, "remainder"])
  )

  salvar_csv_duplo(withponentes, paste0("stl_withponentes_", nome_saida, ".csv"))

  png(
    filename = file.path(dir_results, paste0("stl_", nome_saida, ".png")),
    width = 1400,
    height = 900,
    res = 150,
    bg = "white"
  )
  plot(decomposition, main = paste("STL decomposition -", nome_saida))
  dev.off()

  withponentes
}

stl_admissions <- executar_decomposition_stl(integrated_data %>% select(data, rate_admission_10000), "rate_admission_10000", "admissions")
stl_deaths <- executar_decomposition_stl(integrated_data %>% select(data, rate_mortality_hosp_10000), "rate_mortality_hosp_10000", "deaths")
stl_mp25 <- executar_decomposition_stl(integrated_data %>% select(data, mp25), "mp25", "mp25")


auditar("Publication-quality figures saved in results/figures", "INFO")
