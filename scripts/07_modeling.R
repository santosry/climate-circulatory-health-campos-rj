# ==============================================================================
# 07_modeling.R - Multivariable count models and daygnostics
# ==============================================================================

if(!exists(".cmc_setup_loaded", inherits = TRUE)) {
  source(file.path("scripts", "01_setup.R"), local = FALSE)
}

base_processada <- file.path(dir_data_processed, "base_integrada_with_lags.rds")
if(!exists("integrated_data") && file.exists(base_processada)) integrated_data <- readRDS(base_processada)
if(!exists("integrated_data")) stop("Execute scripts/04_data_cleaning.R before modeling.")
corr_lags_path <- file.path(dir_data_interim, "correlations_kendall_lags.rds")
if(!exists("correlations_kendall_lags") && file.exists(corr_lags_path)) correlations_kendall_lags <- readRDS(corr_lags_path)
if(!exists("correlations_kendall_lags")) stop("Execute scripts/06_time_series_analysis.R before modeling for selecionar lags.")

# ------------------------------------------------------------------------------
# 12. PREPARAÇÃO PARA MODELAGEM MULTIVARIADA
# ------------------------------------------------------------------------------

df_modelo <- integrated_data %>%
  mutate(
    mes_fator = factor(mes_num),
    ano = as.numeric(ano),
    tendencia = as.numeric(tendencia),
    periodo_covid = as.integer(periodo_covid)
  )

df_modelo_admissions <- df_modelo %>%
  filter(complete.cases(rate_admission_10000, temp_max_mean, umid_min_mean, mp25, ano, tendencia, periodo_covid, mes_fator))

df_modelo_deaths <- df_modelo %>%
  filter(complete.cases(rate_mortality_hosp_10000, temp_max_mean, umid_min_mean, mp25, ano, tendencia, periodo_covid, mes_fator))

salvar_csv_duplo(df_modelo, "df_modelo.csv")
salvar_csv_duplo(df_modelo_admissions, "df_modelo_admissions.csv")
salvar_csv_duplo(df_modelo_deaths, "df_modelo_deaths.csv")

modelo_lm_admissions <- lm(
  rate_admission_10000 ~ temp_max_mean + umid_min_mean + mp25 + tendencia + periodo_covid + ano + mes_fator,
  data = df_modelo_admissions
)

modelo_lm_deaths <- lm(
  rate_mortality_hosp_10000 ~ temp_max_mean + umid_min_mean + mp25 + tendencia + periodo_covid + ano + mes_fator,
  data = df_modelo_deaths
)

modelo_gam_admissions <- gam(
  rate_admission_10000 ~ s(temp_max_mean) + s(umid_min_mean) + s(mp25) + s(tendencia, bs = "cs") + periodo_covid + ano + mes_fator,
  data = df_modelo_admissions,
  method = "REML"
)

modelo_gam_deaths <- gam(
  rate_mortality_hosp_10000 ~ s(temp_max_mean) + s(umid_min_mean) + s(mp25) + s(tendencia, bs = "cs") + periodo_covid + ano + mes_fator,
  data = df_modelo_deaths,
  method = "REML"
)

salvar_txt_duplo(capture.output(summary(modelo_lm_admissions)), "summary_modelo_lm_admissions.txt")
salvar_txt_duplo(capture.output(summary(modelo_lm_deaths)), "summary_modelo_lm_deaths.txt")
salvar_txt_duplo(capture.output(summary(modelo_gam_admissions)), "summary_modelo_gam_admissions.txt")
salvar_txt_duplo(capture.output(summary(modelo_gam_deaths)), "summary_modelo_gam_deaths.txt")

fits_modelo_admissions <- df_modelo_admissions %>%
  mutate(
    fit_lm = predict(modelo_lm_admissions),
    fit_gam = predict(modelo_gam_admissions, type = "response")
  )

fits_modelo_deaths <- df_modelo_deaths %>%
  mutate(
    fit_lm = predict(modelo_lm_deaths),
    fit_gam = predict(modelo_gam_deaths, type = "response")
  )

salvar_csv_duplo(fits_modelo_admissions, "fits_modelo_admissions.csv")
salvar_csv_duplo(fits_modelo_deaths, "fits_modelo_deaths.csv")

dwtest_models_lm <- bind_rows(
  tibble(
    modelo = "modelo_lm_admissions",
    estatistica = as.numeric(lmtest::dwtest(modelo_lm_admissions)$statistic),
    p_value = lmtest::dwtest(modelo_lm_admissions)$p.value,
    decisao = ifelse(lmtest::dwtest(modelo_lm_admissions)$p.value < 0.05, "Autocorrelation residual detectada", "Sem evidence de autocorrelation residual")
  ),
  tibble(
    modelo = "modelo_lm_deaths",
    estatistica = as.numeric(lmtest::dwtest(modelo_lm_deaths)$statistic),
    p_value = lmtest::dwtest(modelo_lm_deaths)$p.value,
    decisao = ifelse(lmtest::dwtest(modelo_lm_deaths)$p.value < 0.05, "Autocorrelation residual detectada", "Sem evidence de autocorrelation residual")
  )
)

salvar_csv_duplo(dwtest_models_lm, "durbin_watson_models_lm.csv")

p_fit_modelo_admissions <- ggplot(fits_modelo_admissions, aes(x = data)) +
  geom_line(aes(y = rate_admission_10000, color = "Observed"), linewidth = 1) +
  geom_line(aes(y = fit_lm, color = "LM"), linewidth = 0.9, linetype = "dashed") +
  geom_line(aes(y = fit_gam, color = "GAM"), linewidth = 0.9) +
  scale_color_manual(values = c("Observed" = "black", "LM" = "grey40", "GAM" = "firebrick")) +
  labs(
    title = "Observed and fitted admission rate",
    subtitle = paste0(
      "GAM deviance explained = ",
      round(summary(modelo_gam_admissions)$dev.expl * 100, 1),
      "%"
    ),
    x = "Date",
    y = "Rate per 10,000 inhabitants",
    color = "Series"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(face = "bold", size = 13, color = "firebrick")
  )

p_fit_modelo_deaths <- ggplot(fits_modelo_deaths, aes(x = data)) +
  geom_line(aes(y = rate_mortality_hosp_10000, color = "Observed"), linewidth = 1) +
  geom_line(aes(y = fit_lm, color = "LM"), linewidth = 0.9, linetype = "dashed") +
  geom_line(aes(y = fit_gam, color = "GAM"), linewidth = 0.9) +
  scale_color_manual(values = c("Observed" = "black", "LM" = "grey40", "GAM" = "firebrick")) +
  labs(
    title = "Observed and fitted in-hospital mortality rate",
    subtitle = paste0(
      "GAM deviance explained = ",
      round(summary(modelo_gam_deaths)$dev.expl * 100, 1),
      "%"
    ),
    x = "Date",
    y = "Rate per 10,000 inhabitants",
    color = "Series"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(face = "bold", size = 13, color = "firebrick")
  )

ggsave(file.path(dir_results_models, "fit_modelo_admissions.png"), p_fit_modelo_admissions, width = 12, height = 6, bg = "white")
ggsave(file.path(dir_results_models, "fit_modelo_deaths.png"), p_fit_modelo_deaths, width = 12, height = 6, bg = "white")

obter_residuals_modelo <- function(modelo) {
  tryCatch(
    as.numeric(residuals(modelo, type = "pearson")),
    error = function(e) as.numeric(residuals(modelo))
  )
}

overdispersion_test <- function(modelo) {
  ratio <- sum(residuals(modelo, type = "pearson")^2, na.rm = TRUE) / modelo$df.residual
  return(ratio)
}

extrair_results_modelo <- function(modelo, nome_modelo, outcome, overdispersion_ratio = NA_real_, modelo_selected = FALSE) {
  coeficientes_summary <- summary(modelo)$coefficients

  if(is.null(dim(coeficientes_summary))) {
    coeficientes_summary <- matrix(
      coeficientes_summary,
      nrow = 1,
      dimnames = list(names(coef(modelo))[1], names(coeficientes_summary))
    )
  }

  tibble(
    outcome = outcome,
    modelo = nome_modelo,
    modelo_selected = modelo_selected,
    termo = rownames(coeficientes_summary),
    coeficiente = as.numeric(coeficientes_summary[, 1]),
    erro_padrao = as.numeric(coeficientes_summary[, 2]),
    estatistica = as.numeric(coeficientes_summary[, 3]),
    p_value = if(ncol(coeficientes_summary) >= 4) as.numeric(coeficientes_summary[, 4]) else NA_real_,
    irr = exp(as.numeric(coeficientes_summary[, 1])),
    irr_ic95_inf = exp(as.numeric(coeficientes_summary[, 1]) - 1.96 * as.numeric(coeficientes_summary[, 2])),
    irr_ic95_sup = exp(as.numeric(coeficientes_summary[, 1]) + 1.96 * as.numeric(coeficientes_summary[, 2])),
    aic = tryCatch(AIC(modelo), error = function(e) NA_real_),
    overdispersion_ratio = overdispersion_ratio
  )
}

gerar_diagnostics_modelo <- function(modelo, nome_modelo) {
  residuals_pearson <- obter_residuals_modelo(modelo)
  fitted_values <- as.numeric(fitted(modelo))

  if(sum(is.finite(residuals_pearson)) < 3) {
    return(invisible(NULL))
  }

  png(
    filename = file.path(dir_results_models, paste0("diagnostic_residuals_vs_fitted_", nome_modelo, ".png")),
    width = 1200,
    height = 900,
    res = 150,
    bg = "white"
  )
  plot(
    fitted_values,
    residuals_pearson,
    pch = 19,
    col = "steelblue",
    xlab = "Fitted values",
    ylab = "Pearson residuals",
    main = paste("Residuals vs fitted values -", nome_modelo)
  )
  abline(h = 0, col = "firebrick", lty = 2, lwd = 2)
  dev.off()

  png(
    filename = file.path(dir_results_models, paste0("diagnostic_qqplot_", nome_modelo, ".png")),
    width = 1200,
    height = 900,
    res = 150,
    bg = "white"
  )
  qqnorm(residuals_pearson, pch = 19, col = "grey30", main = paste("QQ plot of residuals -", nome_modelo))
  qqline(residuals_pearson, col = "firebrick", lwd = 2)
  dev.off()

  png(
    filename = file.path(dir_results_models, paste0("diagnostic_acf_residuals_", nome_modelo, ".png")),
    width = 1200,
    height = 900,
    res = 150,
    bg = "white"
  )
  acf(residuals_pearson, na.action = na.pass, main = paste("ACF of residuals -", nome_modelo))
  dev.off()

  png(
    filename = file.path(dir_results_models, paste0("diagnostic_pacf_residuals_", nome_modelo, ".png")),
    width = 1200,
    height = 900,
    res = 150,
    bg = "white"
  )
  pacf(residuals_pearson, na.action = na.pass, main = paste("PACF of residuals -", nome_modelo))
  dev.off()
}

selecionar_lags_otimos <- function(correlations_lag, outcome_correla, outcome_modelo, variaveis_alvo) {
  bind_rows(lapply(variaveis_alvo, function(variable_atual) {
    candidatos <- correlations_lag %>%
      filter(outcome == outcome_correla, variable == variable_atual, !is.na(lag))

    if(nrow(candidatos) == 0) {
      return(tibble(
        outcome_modelo = outcome_modelo,
        outcome = outcome_correla,
        variable = variable_atual,
        lag = 0L,
        tau = NA_real_,
        p_value = NA_real_,
        p_ajust_bonf = NA_real_,
        p_ajust_fdr = NA_real_,
        coluna_modelo = paste0(variable_atual, "_lag0")
      ))
    }

    candidatos %>%
      arrange(desc(abs(tau)), p_ajust_fdr, lag) %>%
      slice(1) %>%
      mutate(
        outcome_modelo = outcome_modelo,
        coluna_modelo = paste0(variable, "_lag", lag)
      ) %>%
      select(outcome_modelo, outcome, variable, lag, tau, p_value, p_ajust_bonf, p_ajust_fdr, coluna_modelo)
  }))
}

criar_tabela_irr_formatada <- function(results_modelo, nome_modelo_selected, outcome) {
  results_modelo %>%
    filter(modelo == nome_modelo_selected) %>%
    transmute(
      outcome = outcome,
      termo = termo,
      IRR = round(irr, 3),
      IC95_inf = round(irr_ic95_inf, 3),
      IC95_sup = round(irr_ic95_sup, 3),
      p_value = signif(p_value, 3),
      significancia = case_when(
        is.na(p_value) ~ "",
        p_value < 0.001 ~ "***",
        p_value < 0.01 ~ "**",
        p_value < 0.05 ~ "*",
        p_value < 0.1 ~ ".",
        TRUE ~ ""
      )
    )
}

ajustar_models_contagem <- function(data_modelo, formula_modelo, outcome, nome_base) {
  modelo_poisson <- glm(
    formula_modelo,
    family = poisson(link = "log"),
    data = data_modelo
  )

  ratio_overdisp <- overdispersion_test(modelo_poisson)
  houve_overdispersion <- is.finite(ratio_overdisp) && ratio_overdisp > 1.5

  modelo_quasi <- NULL
  modelo_nb <- NULL
  nome_modelo_selected <- paste0(nome_base, "_poisson")

  if(houve_overdispersion) {
    modelo_quasi <- glm(
      formula_modelo,
      family = quasipoisson(link = "log"),
      data = data_modelo
    )

    modelo_nb <- tryCatch(
      glm.nb(formula_modelo, data = data_modelo),
      error = function(e) {
        auditar(paste("Negative binomial model failed for", nome_base, ":", e$message), "AVISO")
        NULL
      }
    )

    if(!is.null(modelo_nb)) {
      nome_modelo_selected <- paste0(nome_base, "_binomial_negativa")
    } else {
      nome_modelo_selected <- paste0(nome_base, "_quasipoisson")
    }
  }

  withforceo_models <- bind_rows(
    tibble(
      outcome = outcome,
      modelo = paste0(nome_base, "_poisson"),
      familia = "poisson",
      aic = tryCatch(AIC(modelo_poisson), error = function(e) NA_real_),
      overdispersion_ratio = ratio_overdisp,
      houve_overdispersion = houve_overdispersion,
      selected = nome_modelo_selected == paste0(nome_base, "_poisson"),
      n_obs = nobs(modelo_poisson)
    ),
    if(!is.null(modelo_quasi)) {
      tibble(
        outcome = outcome,
        modelo = paste0(nome_base, "_quasipoisson"),
        familia = "quasipoisson",
        aic = NA_real_,
        overdispersion_ratio = ratio_overdisp,
        houve_overdispersion = houve_overdispersion,
        selected = nome_modelo_selected == paste0(nome_base, "_quasipoisson"),
        n_obs = nobs(modelo_quasi)
      )
    },
    if(!is.null(modelo_nb)) {
      tibble(
        outcome = outcome,
        modelo = paste0(nome_base, "_binomial_negativa"),
        familia = "negative binomial",
        aic = tryCatch(AIC(modelo_nb), error = function(e) NA_real_),
        overdispersion_ratio = ratio_overdisp,
        houve_overdispersion = houve_overdispersion,
        selected = nome_modelo_selected == paste0(nome_base, "_binomial_negativa"),
        n_obs = nobs(modelo_nb)
      )
    }
  )

  results_models <- bind_rows(
    extrair_results_modelo(
      modelo_poisson,
      paste0(nome_base, "_poisson"),
      outcome,
      overdispersion_ratio = ratio_overdisp,
      modelo_selected = nome_modelo_selected == paste0(nome_base, "_poisson")
    ),
    if(!is.null(modelo_quasi)) {
      extrair_results_modelo(
        modelo_quasi,
        paste0(nome_base, "_quasipoisson"),
        outcome,
        overdispersion_ratio = ratio_overdisp,
        modelo_selected = nome_modelo_selected == paste0(nome_base, "_quasipoisson")
      )
    },
    if(!is.null(modelo_nb)) {
      extrair_results_modelo(
        modelo_nb,
        paste0(nome_base, "_binomial_negativa"),
        outcome,
        overdispersion_ratio = ratio_overdisp,
        modelo_selected = nome_modelo_selected == paste0(nome_base, "_binomial_negativa")
      )
    }
  )

  modelo_selected <- if(nome_modelo_selected == paste0(nome_base, "_binomial_negativa") && !is.null(modelo_nb)) {
    modelo_nb
  } else if(nome_modelo_selected == paste0(nome_base, "_quasipoisson") && !is.null(modelo_quasi)) {
    modelo_quasi
  } else {
    modelo_poisson
  }

  salvar_txt_duplo(capture.output(summary(modelo_poisson)), paste0("summary_", nome_base, "_poisson.txt"))
  gerar_diagnostics_modelo(modelo_poisson, paste0(nome_base, "_poisson"))

  if(!is.null(modelo_quasi)) {
    salvar_txt_duplo(capture.output(summary(modelo_quasi)), paste0("summary_", nome_base, "_quasipoisson.txt"))
    gerar_diagnostics_modelo(modelo_quasi, paste0(nome_base, "_quasipoisson"))
  }

  if(!is.null(modelo_nb)) {
    salvar_txt_duplo(capture.output(summary(modelo_nb)), paste0("summary_", nome_base, "_binomial_negativa.txt"))
    gerar_diagnostics_modelo(modelo_nb, paste0(nome_base, "_binomial_negativa"))
  }

  salvar_csv_models(results_models, paste0("results_models_", nome_base, ".csv"))
  salvar_csv_models(withforceo_models, paste0("withforceo_models_", nome_base, ".csv"))

  list(
    modelo_poisson = modelo_poisson,
    modelo_quasi = modelo_quasi,
    modelo_nb = modelo_nb,
    results = results_models,
    withforceo = withforceo_models,
    overdispersion_ratio = ratio_overdisp,
    houve_overdispersion = houve_overdispersion,
    nome_modelo_selected = nome_modelo_selected,
    modelo_selected = modelo_selected
  )
}

gerar_diagnostics_modelo(modelo_gam_admissions, "modelo_gam_admissions")
gerar_diagnostics_modelo(modelo_gam_deaths, "modelo_gam_deaths")

data_modelo <- df_modelo %>%
  mutate(
    population_offset = population_total,
    ano = as.numeric(ano),
    tendencia = as.numeric(tendencia),
    periodo_covid = as.integer(periodo_covid)
  )

lags_selected <- bind_rows(
  selecionar_lags_otimos(correl_intern_lags, "rate_admission_10000", "admissions", c("temp_max_mean", "umid_min_mean", "mp25")),
  selecionar_lags_otimos(correl_deaths_lags, "rate_mortality_hosp_10000", "deaths", c("temp_max_mean", "umid_min_mean", "mp25"))
)

salvar_csv_duplo(lags_selected, "lags_selected.csv")
auditar(
  paste0(
    "Selected lags for count models: ",
    paste0(
      lags_selected$outcome_modelo,
      "/",
      lags_selected$variable,
      "=lag",
      lags_selected$lag,
      collapse = "; "
    )
  )
)

variaveis_lag_modelo_admissions <- c(
  lags_selected %>% filter(outcome_modelo == "admissions") %>% pull(coluna_modelo),
  "periodo_covid", "tendencia", "ano", "mes_num", "population_offset"
)

variaveis_lag_modelo_deaths <- c(
  lags_selected %>% filter(outcome_modelo == "deaths") %>% pull(coluna_modelo),
  "periodo_covid", "tendencia", "ano", "mes_num", "population_offset"
)

data_modelo_admissions_contagem <- data_modelo %>%
  filter(complete.cases(.[, c("admissions", variaveis_lag_modelo_admissions)]))

data_modelo_deaths_contagem <- data_modelo %>%
  filter(complete.cases(.[, c("deaths", variaveis_lag_modelo_deaths)]))

salvar_csv_models(data_modelo_admissions_contagem, "data_modelo_admissions_contagem.csv")
salvar_csv_models(data_modelo_deaths_contagem, "data_modelo_deaths_contagem.csv")

formula_modelo_admissions_contagem <- as.formula(
  paste(
    "admissions ~",
    paste(
      c(
        lags_selected %>% filter(outcome_modelo == "admissions") %>% pull(coluna_modelo),
        "periodo_covid",
        "tendencia",
        "ano",
        "factor(mes_num)",
        "offset(log(population_offset))"
      ),
      collapse = " + "
    )
  )
)

formula_modelo_deaths_contagem <- as.formula(
  paste(
    "deaths ~",
    paste(
      c(
        lags_selected %>% filter(outcome_modelo == "deaths") %>% pull(coluna_modelo),
        "periodo_covid",
        "tendencia",
        "ano",
        "factor(mes_num)",
        "offset(log(population_offset))"
      ),
      collapse = " + "
    )
  )
)

resultado_modelo_contagem_admissions <- ajustar_models_contagem(
  data_modelo = data_modelo_admissions_contagem,
  formula_modelo = formula_modelo_admissions_contagem,
  outcome = "admissions",
  nome_base = "admissions_lag"
)

resultado_modelo_contagem_deaths <- ajustar_models_contagem(
  data_modelo = data_modelo_deaths_contagem,
  formula_modelo = formula_modelo_deaths_contagem,
  outcome = "deaths",
  nome_base = "deaths_lag"
)

withforceo_models_contagem <- bind_rows(
  resultado_modelo_contagem_admissions$withforceo,
  resultado_modelo_contagem_deaths$withforceo
)

results_models_contagem <- bind_rows(
  resultado_modelo_contagem_admissions$results,
  resultado_modelo_contagem_deaths$results
)

salvar_csv_models(withforceo_models_contagem, "withforceo_models_contagem_lags.csv")
salvar_csv_models(results_models_contagem, "results_models_contagem_lags.csv")

tabela_irr_admissions_selected <- criar_tabela_irr_formatada(
  resultado_modelo_contagem_admissions$results,
  resultado_modelo_contagem_admissions$nome_modelo_selected,
  "admissions"
)

tabela_irr_deaths_selected <- criar_tabela_irr_formatada(
  resultado_modelo_contagem_deaths$results,
  resultado_modelo_contagem_deaths$nome_modelo_selected,
  "deaths"
)

salvar_csv_models(tabela_irr_admissions_selected, "tabela_irr_admissions_modelo_selected.csv")
salvar_csv_models(tabela_irr_deaths_selected, "tabela_irr_deaths_modelo_selected.csv")

auditar(
  paste(
    "Count models with lags fitted.",
    "Overdispersion admissions =", round(resultado_modelo_contagem_admissions$overdispersion_ratio, 3),
    "| Overdispersion deaths =", round(resultado_modelo_contagem_deaths$overdispersion_ratio, 3)
  )
)

auditar("Final dataset and multivariable models prepared")


modeling_outputs <- list(
  modelo_lm_admissions = modelo_lm_admissions,
  modelo_lm_deaths = modelo_lm_deaths,
  modelo_gam_admissions = modelo_gam_admissions,
  modelo_gam_deaths = modelo_gam_deaths,
  resultado_modelo_contagem_admissions = resultado_modelo_contagem_admissions,
  resultado_modelo_contagem_deaths = resultado_modelo_contagem_deaths,
  withforceo_models_contagem = withforceo_models_contagem,
  results_models_contagem = results_models_contagem,
  lags_selected = lags_selected
)

salvar_rds_atomico(modeling_outputs, file.path(dir_models, "models_contagem.rds"))
auditar("Models saved in results/models", "INFO")
