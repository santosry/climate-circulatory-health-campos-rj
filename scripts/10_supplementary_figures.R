# ==============================================================================
# 10_supplementary_figures.R - Figuras de suporte alinhadas ao resumo
#   (1) Extremos de seca (umidade minima P10) x mortalidade hospitalar
#   (2) Forest plot dos IRR do modelo de contagem (COVID-19 e exposicoes)
# ==============================================================================

if(!exists(".cmc_setup_loaded", inherits = TRUE)) {
  source(file.path("scripts", "01_setup.R"), local = FALSE)
}

base_processada <- file.path(dir_data_processed, "base_integrada_with_lags.rds")
if(!exists("integrated_data") && file.exists(base_processada)) integrated_data <- readRDS(base_processada)
if(!exists("integrated_data")) stop("Execute scripts/04_data_cleaning.R antes das figuras de suporte.")

auditar("Gerando figuras de suporte (seca P10 e forest plot de IRR)", "INFO")

# ------------------------------------------------------------------------------
# (1) Eventos de extrema seca: umidade minima no percentil 10 x mortalidade
# ------------------------------------------------------------------------------

d_seca <- integrated_data %>%
  filter(is.finite(umid_min_p10), is.finite(rate_mortality_hosp_10000))

if(nrow(d_seca) >= 3) {
  teste_seca <- cor.test(d_seca$umid_min_p10, d_seca$rate_mortality_hosp_10000,
                         method = "kendall", exact = FALSE)
  rotulo_seca <- paste0("tau = ", round(as.numeric(teste_seca$estimate), 3),
                        "\np = ", formatar_p(teste_seca$p.value))

  p_seca <- ggplot(d_seca, aes(x = umid_min_p10, y = rate_mortality_hosp_10000)) +
    geom_point(alpha = 0.7, color = "steelblue") +
    geom_smooth(method = "lm", se = TRUE, color = "grey30", fill = "grey80", alpha = 0.25) +
    geom_smooth(method = "gam", formula = y ~ s(x, bs = "cs"), se = TRUE,
                color = "firebrick", fill = "mistyrose", alpha = 0.20) +
    annotate("text",
             x = min(d_seca$umid_min_p10, na.rm = TRUE),
             y = max(d_seca$rate_mortality_hosp_10000, na.rm = TRUE) * 0.95,
             label = rotulo_seca, hjust = 0, vjust = 1, size = 4, fontface = "bold") +
    labs(
      title = "In-hospital mortality rate vs minimum humidity (P10)",
      subtitle = "Extreme drought indicator: 10th percentile of daily minimum relative humidity",
      x = "Minimum relative humidity, P10 (%)",
      y = "In-hospital mortality rate per 10,000 inhabitants",
      caption = "Gray line = LM; red line = GAM"
    ) +
    theme_minimal()

  ggsave(file.path(dir_figures, "scatter_umid_min_p10_rate_mortality_hosp_10000.png"),
         p_seca, width = 10, height = 6, bg = "white")
  auditar(paste0("Figura de seca (umid_min_p10 x mortalidade) salva; ", rotulo_seca), "INFO")
}

# ------------------------------------------------------------------------------
# (2) Forest plot dos IRR do modelo de contagem selecionado
# ------------------------------------------------------------------------------

caminho_irr <- file.path(dir_models, "tabela_irr_admissions_modelo_selected.csv")
if(file.exists(caminho_irr)) {
  irr <- read.csv(caminho_irr, stringsAsFactors = FALSE)

  termos_alvo <- c("periodo_covid", "mp25_lag0", "temp_max_mean_lag6", "umid_min_mean_lag3")
  rotulos_termo <- c(
    periodo_covid       = "COVID-19 period",
    mp25_lag0           = "PM2.5 (lag 0)",
    temp_max_mean_lag6  = "Max. temperature (lag 6)",
    umid_min_mean_lag3  = "Min. humidity (lag 3)"
  )

  irr_sel <- irr[irr$termo %in% termos_alvo, ]
  irr_sel$rotulo <- rotulos_termo[irr_sel$termo]
  irr_sel$rotulo <- factor(irr_sel$rotulo, levels = rev(rotulos_termo[termos_alvo]))
  irr_sel$sig <- ifelse(!is.na(irr_sel$p_value) & irr_sel$p_value < 0.05, "significant", "n.s.")

  p_forest <- ggplot(irr_sel, aes(x = IRR, y = rotulo)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey50") +
    geom_errorbarh(aes(xmin = IC95_inf, xmax = IC95_sup, color = sig), height = 0.25) +
    geom_point(aes(color = sig), size = 3) +
    scale_x_log10() +
    scale_color_manual(values = c("significant" = "firebrick", "n.s." = "grey40")) +
    labs(
      title = "Adjusted incidence rate ratios (IRR) for cardiovascular admissions",
      subtitle = "Negative binomial model (reference line = 1.0)",
      x = "IRR (log scale)",
      y = ""
    ) +
    theme_minimal() +
    theme(legend.position = "none")

  ggsave(file.path(dir_figures, "forest_plot_irr_admissions.png"),
         p_forest, width = 10, height = 5, bg = "white")
  auditar("Forest plot de IRR salvo", "INFO")
}

# ------------------------------------------------------------------------------
# (3) Letalidade hospitalar por faixa etaria (destaque para idosos 60+)
# ------------------------------------------------------------------------------

caminho_individuais <- file.path(dir_data_interim, "data_individuais.rds")
if(file.exists(caminho_individuais)) {
  data_individuais <- readRDS(caminho_individuais)

  d_idade <- data_individuais %>%
    filter(age_grupo != "Unknown", !is.na(MORTE)) %>%
    mutate(age_grupo = factor(age_grupo, levels = c("0-14", "15-59", "60+"))) %>%
    group_by(age_grupo, .drop = FALSE) %>%
    summarise(internacoes = n(), obitos = sum(MORTE == 1, na.rm = TRUE), .groups = "drop") %>%
    mutate(
      letalidade = 100 * obitos / internacoes,
      rotulo_pct = paste0(formatC(letalidade, digits = 2, format = "f", decimal.mark = ","), "%"),
      destaque = age_grupo == "60+"
    )

  chi_age <- read.csv(file.path(dir_results_tables, "chi_mortality_age.csv"), stringsAsFactors = FALSE)

  p_idade <- ggplot(d_idade, aes(x = age_grupo, y = letalidade, fill = destaque)) +
    geom_col(width = 0.65, alpha = 0.95) +
    geom_text(aes(label = rotulo_pct), vjust = -0.4, size = 6, fontface = "bold", color = "grey20") +
    scale_fill_manual(values = c("TRUE" = "firebrick", "FALSE" = "steelblue"), guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(
      title = "Letalidade hospitalar por faixa etária",
      subtitle = "Óbitos por 100 internações — doenças do aparelho circulatório, Campos dos Goytacazes (2017–2024)",
      x = "Faixa etária",
      y = "Letalidade hospitalar (%)",
      caption = paste0("χ² = ", round(chi_age$estatistica[1], 1), "; p < 0,001 (associação faixa etária × óbito)")
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 15),
      plot.subtitle = element_text(size = 11),
      axis.title = element_text(face = "bold"),
      panel.grid.major.x = element_blank()
    )

  ggsave(file.path(dir_figures, "letalidade_por_idade.png"), p_idade, width = 9, height = 6, bg = "white")
  auditar("Figura de letalidade por faixa etaria salva", "INFO")
}

auditar("Figuras de suporte concluidas", "FIM")
