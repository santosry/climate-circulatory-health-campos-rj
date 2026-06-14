# ==============================================================================
# 05_exploratory_analysis.R - Exploratory analysis of hospital admissions
# ==============================================================================

if(!exists(".cmc_setup_loaded", inherits = TRUE)) {
  source(file.path("scripts", "01_setup.R"), local = FALSE)
}

sih_raw_path <- file.path(dir_data_interim, "sih_raw.rds")
if(!exists("sih_raw") && file.exists(sih_raw_path)) sih_raw <- readRDS(sih_raw_path)
if(!exists("sih_raw")) stop("Execute scripts/02_download_datasus.R antes da analise exploratoria.")

# ==============================================================================
# ANÁLISE EXPLORATÓRIA DOS DADOS INDIVIDUAIS DE INTERNAÇÕES
# ==============================================================================

auditar("Starting analysis exploratória dos data individuais de admissions", "INFO")

# --------------------------------------------------------------------------
  # 1. PREPARAÇÃO DOS DADOS INDIVIDUAIS (criação de variables auxiliares)
  # --------------------------------------------------------------------------
  # Criamos um dataframe temporário apenas with as colunas necessárias e as
  # transformações já aplicadas. Isso evita repetir cálculos em cada gráfico.

  # Diagnostic: values brutos de RACA_COR antes da transformação
  cat("\n=== Values brutos únicos de RACA_COR (antes da normalização) ===\n")
  print(sort(table(sih_raw$RACA_COR, useNA = "ifany"), decreasing = TRUE))

  categorizar_age_audit <- function(age) {
    case_when(
      is.na(age) ~ "No valid age",
      age < 0 ~ "<0",
      age <= 14 ~ "0-14",
      age <= 59 ~ "15-59",
      age <= 110 ~ "60-110",
      age > 110 ~ ">110",
      TRUE ~ "No valid age"
    )
  }

  resumir_rates_estratificadas <- function(df, variable_grupo, tabela_population) {
    df %>%
      filter(!is.na(.data[[variable_grupo]]), .data[[variable_grupo]] != "Unknown") %>%
      group_by(across(all_of(variable_grupo))) %>%
      summarise(
        eventos_admission = n(),
        eventos_death = sum(MORTE == 1, na.rm = TRUE),
        days_perm_med = median(days_length_of_stay, na.rm = TRUE),
        value_total_med = median(VAL_TOT, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      left_join(tabela_population, by = variable_grupo) %>%
      mutate(
        rate_admission_10000 = calcular_rate_segura(eventos_admission, population),
        rate_mortality_hosp_10000 = calcular_rate_segura(eventos_death, population),
        mortality_hospitalar_percentual = calcular_rate_segura(eventos_death, eventos_admission, fator = 100)
      ) %>%
      arrange(.data[[variable_grupo]])
  }

  data_individuais <- sih_raw %>%
    mutate(
      data = as.Date(paste(ANO_CMPT, MES_CMPT, "01", sep = "-")),
      ano = suppressWarnings(as.integer(ANO_CMPT)),
      mes = suppressWarnings(as.integer(MES_CMPT)),
      SEXO = suppressWarnings(as.integer(SEXO)),
      RACA_COR = suppressWarnings(as.integer(trimws(as.character(RACA_COR)))),
      COD_IDADE = suppressWarnings(as.integer(COD_IDADE)),
      IDADE = suppressWarnings(as.numeric(IDADE)),
      DIAS_PERM = suppressWarnings(as.numeric(DIAS_PERM)),
      days_length_of_stay = suppressWarnings(as.numeric(days_length_of_stay)),
      VAL_TOT = suppressWarnings(as.numeric(VAL_TOT)),
      MORTE = case_when(
        trimws(as.character(MORTE)) %in% c("1", "01") ~ 1L,
        trimws(as.character(MORTE)) %in% c("0", "00") ~ 0L,
        TRUE ~ NA_integer_
      ),
      sex = case_when(
        SEXO == 1 ~ "Male",
        SEXO %in% c(2, 3) ~ "Female",
        TRUE ~ "Unknown"
      ),
      race_color = case_when(
        RACA_COR == 1 ~ "White",
        RACA_COR == 2 ~ "Black",
        RACA_COR == 3 ~ "Mixed race",
        RACA_COR == 4 ~ "Asian",
        RACA_COR == 5 ~ "Indigenous",
        TRUE ~ "Unknown"
      ),
      age_anos_bruta = case_when(
        COD_IDADE == 2 ~ IDADE / 365.25,
        COD_IDADE == 3 ~ IDADE / 12,
        COD_IDADE == 4 ~ IDADE,
        TRUE ~ NA_real_
      ),
      age_invalida_epidemiologica = !is.na(age_anos_bruta) & (age_anos_bruta < 0 | age_anos_bruta > 110),
      age_anos = ifelse(age_invalida_epidemiologica, NA_real_, age_anos_bruta),
      age_grupo = case_when(
        !is.na(age_anos) & age_anos >= 0 & age_anos <= 14 ~ "0-14",
        !is.na(age_anos) & age_anos >= 15 & age_anos <= 59 ~ "15-59",
        !is.na(age_anos) & age_anos >= 60 ~ "60+",
        TRUE ~ "Unknown"
      )
    ) %>%
    select(
      data, ano, mes, sex, race_color, age_anos_bruta, age_anos,
      age_invalida_epidemiologica, age_grupo, DIAS_PERM, days_length_of_stay, VAL_TOT, MORTE
    )
  
  auditar(paste("Date individuais processados with", nrow(data_individuais), "registros"))

  audit_age <- data_individuais %>%
    summarise(
      registros_totais = n(),
      age_convertida = sum(!is.na(age_anos_bruta)),
      age_valida = sum(!is.na(age_anos)),
      perdas_age_invalida = sum(age_invalida_epidemiologica, na.rm = TRUE),
      percentual_perdas_age_invalida = round(100 * perdas_age_invalida / registros_totais, 2),
      registros_sem_conversao = sum(is.na(age_anos_bruta))
    )

  distribution_age_limpeza <- bind_rows(
    data_individuais %>%
      mutate(etapa = "Antes da limpeza", faixa_audit = categorizar_age_audit(age_anos_bruta)) %>%
      count(etapa, faixa_audit, name = "n"),
    data_individuais %>%
      mutate(etapa = "Depois da limpeza", faixa_audit = categorizar_age_audit(age_anos)) %>%
      count(etapa, faixa_audit, name = "n")
  ) %>%
    group_by(etapa) %>%
    mutate(percentual = round(100 * n / sum(n), 2)) %>%
    ungroup()

  data_age_distribution_plot <- bind_rows(
    data_individuais %>% transmute(etapa = "Antes da limpeza", age = age_anos_bruta),
    data_individuais %>% transmute(etapa = "Depois da limpeza", age = age_anos)
  ) %>%
    filter(is.finite(age))

  p_audit_age <- ggplot(data_age_distribution_plot, aes(x = age, fill = etapa)) +
    geom_histogram(binwidth = 5, alpha = 0.65, position = "identity", color = "white") +
    facet_wrap(~ etapa, ncol = 1, scales = "free_y") +
    labs(
      title = "Distribution of age antes e depois da sanitização epidemiológica",
      x = "Age em anos",
      y = "Number de admissions"
    ) +
    theme_minimal() +
    theme(legend.position = "none")

  salvar_csv_duplo(audit_age, "audit_age_invalidity.csv")
  salvar_csv_duplo(distribution_age_limpeza, "distribution_age_antes_depois_limpeza.csv")
  ggsave(file.path(dir_audit_logs, "audit_age_limpeza.png"), p_audit_age, width = 10, height = 7, dpi = 300, bg = "white")

  auditar(
    paste0(
      "Perdas por age invalid after sanitização: ",
      audit_age$percentual_perdas_age_invalida,
      "% (",
      audit_age$perdas_age_invalida,
      " registros)."
    )
  )
  
  # --------------------------------------------------------------------------
  # 2. TABELAS RESUMO (exibidas e salvas)
  # --------------------------------------------------------------------------
  
  tab_sex <- resumir_rates_estratificadas(data_individuais, "sex", population_sex)
  print("=== Summary por sex ===")
  print(tab_sex)
  salvar_csv_duplo(tab_sex, "summary_por_sex.csv")
  
  tab_race <- resumir_rates_estratificadas(data_individuais, "race_color", population_race)
  print("=== Summary por race/color ===")
  print(tab_race)
  salvar_csv_duplo(tab_race, "summary_por_race.csv")
  
  tab_age <- resumir_rates_estratificadas(data_individuais, "age_grupo", population_age)
  print("=== Summary por age group ===")
  print(tab_age)
  salvar_csv_duplo(tab_age, "summary_por_age.csv")
  
  tab_ano <- data_individuais %>%
    group_by(ano) %>%
    summarise(
      eventos_admission = n(),
      eventos_death = sum(MORTE == 1, na.rm = TRUE),
      days_perm_med = median(days_length_of_stay, na.rm = TRUE),
      value_total_med = median(VAL_TOT, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      population = population_total,
      rate_admission_10000 = calcular_rate_segura(eventos_admission, population),
      rate_mortality_hosp_10000 = calcular_rate_segura(eventos_death, population),
      mortality_hospitalar_percentual = calcular_rate_segura(eventos_death, eventos_admission, fator = 100)
    )
  print("=== Summary por ano ===")
  print(tab_ano)
  salvar_csv_duplo(tab_ano, "summary_por_ano.csv")
  
  # --------------------------------------------------------------------------
  # 3. TESTES DE ASSOCIAÇÃO (with verificação de condições)
  # --------------------------------------------------------------------------

  if(!dir.exists(file.path(dir_figures, "exploratorio"))) dir.create(file.path(dir_figures, "exploratorio"), recursive = TRUE)

  executar_chi_square_mortality <- function(base_data, variable_grupo, rotulo_grupo,
                                               file_base, niveis_grupo = NULL) {
    data_teste <- base_data %>%
      filter(.data[[variable_grupo]] != "Unknown", !is.na(MORTE)) %>%
      transmute(
        grupo = .data[[variable_grupo]],
        MORTE = factor(
          as.integer(as.character(MORTE)),
          levels = c(0, 1),
          labels = c("No death", "Óbito")
        )
      ) %>%
      filter(!is.na(MORTE))

    if(!is.null(niveis_grupo)) {
      data_teste <- data_teste %>%
        mutate(grupo = factor(grupo, levels = niveis_grupo))
    } else {
      data_teste <- data_teste %>%
        mutate(grupo = factor(grupo))
    }

    cat("\n=== Frequência por", rotulo_grupo, "===\n")
    print(table(data_teste$grupo, useNA = "ifany"))

    tab_contingencia <- table(Grupo = data_teste$grupo, Death = data_teste$MORTE)
    tab_contingencia <- tab_contingencia[rowSums(tab_contingencia) > 0, , drop = FALSE]

    cat("\n=== Tabela de contingência", rotulo_grupo, "x mortality ===\n")
    print(tab_contingencia)

    if(nrow(tab_contingencia) <= 1 || ncol(tab_contingencia) <= 1) {
      msg <- paste("No foi possible realizar chi-square for mortality x", rotulo_grupo,
                   "(data insufficients).")
      auditar(msg, "AVISO")
      print(msg)
      return(NULL)
    }

    chi_pre <- suppressWarnings(chisq.test(tab_contingencia))
    usar_simulacao <- any(chi_pre$expected < 5)

    chi <- if(usar_simulacao) {
      suppressWarnings(chisq.test(tab_contingencia, simulate.p.value = TRUE, B = 10000))
    } else {
      chi_pre
    }

    res_chi <- tibble(
      id_teste = file_base,
      teste = paste("Mortality x", rotulo_grupo),
      estatistica = unname(chi$statistic),
      p_bruto = chi$p.value,
      df = if(usar_simulacao) NA else unname(chi$formeter),
      metodo = if(usar_simulacao) "Qui-quadrado with simulação de Monte Carlo" else "Qui-quadrado de Pearson",
      n_categorias_observeds = nrow(tab_contingencia)
    )

    p_values <<- c(p_values, chi$p.value)
    registro_testes_chi_square <<- bind_rows(registro_testes_chi_square, res_chi)

    print(res_chi)

    cat("\n=== Residuals standardized (|value| > 2 indica association) ===\n")
    print(round(chi$stdres, 3))

    data_prop <- as.data.frame(tab_contingencia) %>%
      group_by(Grupo) %>%
      mutate(proporcao = 100 * Freq / sum(Freq)) %>%
      ungroup()

    residuals_df <- as.data.frame(chi$stdres)
    names(residuals_df) <- c("grupo", "death", "residuo_standardized")

    list(
      id_teste = file_base,
      file_base = file_base,
      rotulo_grupo = rotulo_grupo,
      summary = res_chi,
      data_prop = data_prop,
      contingencia = tab_contingencia,
      residuals = residuals_df,
      teste = chi
    )
  }
  
  # Qui-quadrado for mortality vs sex
  resultado_chi_sex <- executar_chi_square_mortality(
    base_data = data_individuais,
    variable_grupo = "sex",
    rotulo_grupo = "Sex",
    file_base = "sex"
  )

  if(!is.null(resultado_chi_sex)) {
    res_chi_sex <- resultado_chi_sex$summary
    diagnostic_chi_sex <- resultado_chi_sex$diagnostic
  }
  
  # Qui-quadrado for mortality vs race/color
  resultado_chi_race <- executar_chi_square_mortality(
    base_data = data_individuais,
    variable_grupo = "race_color",
    rotulo_grupo = "Race/color",
    file_base = "race",
    niveis_grupo = c("White", "Black", "Mixed race", "Asian", "Indigenous")
  )

  if(!is.null(resultado_chi_race)) {
    res_chi_race <- resultado_chi_race$summary
  }

  # Qui-quadrado for mortality vs age group
  resultado_chi_age <- executar_chi_square_mortality(
    base_data = data_individuais,
    variable_grupo = "age_grupo",
    rotulo_grupo = "Age group",
    file_base = "age",
    niveis_grupo = c("0-14", "15-59", "60+")
  )

  if(!is.null(resultado_chi_age)) {
    res_chi_age <- resultado_chi_age$summary
  }

  results_chi_square_lista <- Filter(
    Negate(is.null),
    list(resultado_chi_sex, resultado_chi_race, resultado_chi_age)
  )

  if(length(results_chi_square_lista) > 0) {
    tabela_p_chi_square <- registro_testes_chi_square %>%
      mutate(
        p_adjust_bonf = p.adjust(p_values, method = "bonferroni"),
        p_adjust_fdr = p.adjust(p_values, method = "fdr"),
        decisao_bonf = ifelse(
          p_adjust_bonf < 0.05,
          "Rejeita H0 after Bonferroni",
          "No rejeita H0 after Bonferroni"
        ),
        decisao_fdr = ifelse(
          p_adjust_fdr < 0.05,
          "Rejeita H0 after FDR",
          "No rejeita H0 after FDR"
        )
      )

    salvar_csv_duplo(tabela_p_chi_square, "p_values_chi_square_fitted values.csv")

    for(resultado in results_chi_square_lista) {
      fit <- tabela_p_chi_square %>% filter(id_teste == resultado$id_teste)

      diagnostic_chi <- tibble(
        teste = fit$teste,
        p_bruto = fit$p_bruto,
        p_fitted_bonf = fit$p_adjust_bonf,
        p_fitted_fdr = fit$p_adjust_fdr,
        decisao_bonf = fit$decisao_bonf,
        decisao_fdr = fit$decisao_fdr,
        diagnostic_bonf = ifelse(
          fit$p_adjust_bonf < 0.05,
          paste("There are association entre mortality e", resultado$rotulo_grupo, "after fit de Bonferroni"),
          paste("No there are association entre mortality e", resultado$rotulo_grupo, "after fit de Bonferroni")
        ),
        diagnostic_fdr = ifelse(
          fit$p_adjust_fdr < 0.05,
          paste("There are association entre mortality e", resultado$rotulo_grupo, "after fit FDR"),
          paste("No there are association entre mortality e", resultado$rotulo_grupo, "after fit FDR")
        )
      )

      rotulo_p_chi_square <- paste0(
        "p bruto = ", format.pval(fit$p_bruto, digits = 3, eps = 0.001),
        " | p Bonf = ", format.pval(fit$p_adjust_bonf, digits = 3, eps = 0.001),
        " | p FDR = ", format.pval(fit$p_adjust_fdr, digits = 3, eps = 0.001)
      )

      p_prop <- ggplot(resultado$data_prop, aes(x = Grupo, y = proporcao, fill = Death)) +
        geom_col(alpha = 0.9) +
        labs(
          title = paste("Distribution of death por", resultado$rotulo_grupo),
          subtitle = rotulo_p_chi_square,
          x = resultado$rotulo_grupo,
          y = "Proporção dentro do grupo (%)",
          fill = "Outcome"
        ) +
        theme_minimal() +
        theme(
          legend.position = "bottom",
          axis.text.x = element_text(angle = 25, hjust = 1),
          plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(size = 10)
        )

      p_residuals <- ggplot(resultado$residuals, aes(x = death, y = grupo, fill = residuo_standardized)) +
        geom_tile(color = "white") +
        geom_text(aes(label = round(residuo_standardized, 2)), size = 4) +
        scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b", midpoint = 0) +
        labs(
          title = paste("Residuals standardized do chi-square:", resultado$rotulo_grupo),
          subtitle = rotulo_p_chi_square,
          x = "Outcome",
          y = resultado$rotulo_grupo,
          fill = "Resíduo"
        ) +
        theme_minimal() +
        theme(
          plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(size = 10)
        )

      print(diagnostic_chi)
      print(p_prop)
      print(p_residuals)

      salvar_csv_duplo(fit, paste0("chi_mortality_", resultado$file_base, ".csv"))
      salvar_csv_duplo(diagnostic_chi, paste0("diagnostic_chi_mortality_", resultado$file_base, ".csv"))
      salvar_csv_duplo(as.data.frame(resultado$contingencia), paste0("contingencia_chi_mortality_", resultado$file_base, ".csv"))
      salvar_csv_duplo(resultado$residuals, paste0("residuals_chi_", resultado$file_base, ".csv"))

      ggsave(
        file.path(file.path(dir_figures, "exploratorio"), paste0("chi_mortality_", resultado$file_base, "_proporcoes.png")),
        p_prop,
        width = 9,
        height = 6,
        bg = "white"
      )
      ggsave(
        file.path(file.path(dir_figures, "exploratorio"), paste0("chi_mortality_", resultado$file_base, "_residuals.png")),
        p_residuals,
        width = 9,
        height = 6,
        bg = "white"
      )
    }
  }
  # --------------------------------------------------------------------------
  # 4. SÉRIES TEMPORAIS
  # --------------------------------------------------------------------------
  
  # Criar diretório específico for séries temporais
  diretorio_series_temporais <- file.path(dir_figures, "series_temporais")
  if(!dir.exists(diretorio_series_temporais)) dir.create(diretorio_series_temporais, recursive = TRUE)
  datas_series_temporais <- seq(
    min(data_individuais$data, na.rm = TRUE),
    max(data_individuais$data, na.rm = TRUE),
    by = "month"
  )

  criar_series_monthly_categoria <- function(df, coluna_categoria, tabela_population) {
    tabela_pop_ref <- tabela_population
    names(tabela_pop_ref)[names(tabela_pop_ref) == coluna_categoria] <- "categoria"

    contagens_monthly <- df %>%
      filter(!is.na(.data[[coluna_categoria]]), .data[[coluna_categoria]] != "Unknown") %>%
      transmute(
        data = as.Date(format(data, "%Y-%m-01")),
        categoria = .data[[coluna_categoria]],
        death = ifelse(MORTE == 1, 1L, 0L)
      ) %>%
      group_by(data, categoria) %>%
      summarise(
        eventos_admission = n(),
        eventos_death = sum(death, na.rm = TRUE),
        .groups = "drop"
      )

    expand_grid(
      data = datas_series_temporais,
      categoria = tabela_pop_ref$categoria
    ) %>%
      left_join(contagens_monthly, by = c("data", "categoria")) %>%
      left_join(tabela_pop_ref, by = "categoria") %>%
      mutate(
        eventos_admission = coalesce(eventos_admission, 0L),
        eventos_death = coalesce(eventos_death, 0L),
        rate_admission_10000 = calcular_rate_segura(eventos_admission, population),
        rate_mortality_hosp_10000 = calcular_rate_segura(eventos_death, population),
        case_fatality_hospitalar_percentual = calcular_rate_segura(eventos_death, eventos_admission, fator = 100)
      )
  }
  
  if(interactive()) View(data_individuais)

  # Series monthly por sex
  series_sex <- criar_series_monthly_categoria(data_individuais, "sex", population_sex) %>%
    rename(sex = categoria)
  salvar_csv_duplo(series_sex, "series_monthly_rates_sex.csv")
  
  p_sex <- ggplot(series_sex, aes(x = data, y = rate_admission_10000, color = sex)) +
    geom_line(linewidth = 1) +
    labs(title = "Rate monthly de admission por sex (2017-2024)",
         x = "Date", y = "Rate per 10,000 inhabitants", color = "Sex") +
    theme_minimal()
  print(p_sex)
  ggsave(file.path(diretorio_series_temporais, "time_series_sex.png"), p_sex, width = 12, height = 6, bg = "white")
  
  # Series monthly por race/color
  series_race <- criar_series_monthly_categoria(data_individuais, "race_color", population_race) %>%
    rename(race_color = categoria)
  salvar_csv_duplo(series_race, "series_monthly_rates_race.csv")
  
  p_race <- ggplot(series_race, aes(x = data, y = rate_admission_10000, color = race_color)) +
    geom_line(linewidth = 1) +
    labs(title = "Rate monthly de admission por race/color (2017-2024)",
         x = "Date", y = "Rate per 10,000 inhabitants", color = "Race/color") +
    theme_minimal() +
    theme(legend.position = "bottom")
  print(p_race)
  ggsave(file.path(diretorio_series_temporais, "time_series_race.png"), p_race, width = 12, height = 6, bg = "white")
  
  # Series monthly por age group
  series_age <- criar_series_monthly_categoria(data_individuais, "age_grupo", population_age) %>%
    rename(age_grupo = categoria)
  salvar_csv_duplo(series_age, "series_monthly_rates_age.csv")
  
  p_age <- ggplot(series_age, aes(x = data, y = rate_admission_10000, color = age_grupo)) +
    geom_line(linewidth = 1) +
    labs(title = "Rate monthly de admission por age group (2017-2024)",
         x = "Date", y = "Rate per 10,000 inhabitants", color = "Age") +
    theme_minimal()
  print(p_age)
  ggsave(file.path(diretorio_series_temporais, "time_series_age.png"), p_age, width = 12, height = 6, bg = "white")
  
  # --------------------------------------------------------------------------
  # 5. BOXPLOTS DE DIAS DE PERMANÊNCIA E VALOR TOTAL
  # --------------------------------------------------------------------------

  limites_days_perm <- quantile(data_individuais$days_length_of_stay, probs = c(0, 0.95), na.rm = TRUE, names = FALSE)
  limites_value_tot <- quantile(data_individuais$VAL_TOT, probs = c(0, 0.95), na.rm = TRUE, names = FALSE)
  
  # Boxplot days de length of stay por sex
  p_box_days_sex <- ggplot(data_individuais %>% filter(sex != "Unknown", !is.na(days_length_of_stay)),
                            aes(x = sex, y = days_length_of_stay, fill = sex)) +
    geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
    coord_cartesian(ylim = limites_days_perm) +
    labs(title = "Days of length of stay por sex", x = "Sex", y = "Days") +
    theme_minimal() +
    theme(legend.position = "none")
  print(p_box_days_sex)
  ggsave(file.path(diretorio_series_temporais, "boxplot_days_sex.png"), p_box_days_sex, width = 8, height = 6, bg = "white")
  
  # Boxplot days de length of stay por race/color
  p_box_days_race <- ggplot(data_individuais %>% filter(race_color != "Unknown", !is.na(days_length_of_stay)),
                            aes(x = race_color, y = days_length_of_stay, fill = race_color)) +
    geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
    coord_cartesian(ylim = limites_days_perm) +
    labs(title = "Days of length of stay por race/color", x = "Race/color", y = "Days") +
    theme_minimal() +
    theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))
  print(p_box_days_race)
  ggsave(file.path(diretorio_series_temporais, "boxplot_days_race.png"), p_box_days_race, width = 10, height = 6, bg = "white")
  
  # Boxplot days de length of stay por age group
  p_box_days_age <- ggplot(data_individuais %>% filter(age_grupo != "Unknown", !is.na(days_length_of_stay)),
                             aes(x = age_grupo, y = days_length_of_stay, fill = age_grupo)) +
    geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
    coord_cartesian(ylim = limites_days_perm) +
    labs(title = "Days of length of stay por age group", x = "Age group", y = "Days") +
    theme_minimal() +
    theme(legend.position = "none")
  print(p_box_days_age)
  ggsave(file.path(diretorio_series_temporais, "boxplot_days_age.png"), p_box_days_age, width = 8, height = 6, bg = "white")
  
  # Boxplot value total por sex
  p_box_value_sex <- ggplot(data_individuais %>% filter(sex != "Unknown", !is.na(VAL_TOT)),
                             aes(x = sex, y = VAL_TOT, fill = sex)) +
    geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
    coord_cartesian(ylim = limites_value_tot) +
    labs(title = "Total AIH cost por sex", x = "Sex", y = "Value (R$)") +
    theme_minimal() +
    theme(legend.position = "none")
  print(p_box_value_sex)
  ggsave(file.path(diretorio_series_temporais, "boxplot_value_sex.png"), p_box_value_sex, width = 8, height = 6, bg = "white")
  
  # Boxplot value total por race/color
  p_box_value_race <- ggplot(data_individuais %>% filter(race_color != "Unknown", !is.na(VAL_TOT)),
                             aes(x = race_color, y = VAL_TOT, fill = race_color)) +
    geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
    coord_cartesian(ylim = limites_value_tot) +
    labs(title = "Total AIH cost por race/color", x = "Race/color", y = "Value (R$)") +
    theme_minimal() +
    theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))
  print(p_box_value_race)
  ggsave(file.path(diretorio_series_temporais, "boxplot_value_race.png"), p_box_value_race, width = 10, height = 6, bg = "white")
  
  # Boxplot value total por age group
  p_box_value_age <- ggplot(data_individuais %>% filter(age_grupo != "Unknown", !is.na(VAL_TOT)),
                              aes(x = age_grupo, y = VAL_TOT, fill = age_grupo)) +
    geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
    coord_cartesian(ylim = limites_value_tot) +
    labs(title = "Total AIH cost por age group", x = "Age group", y = "Value (R$)") +
    theme_minimal() +
    theme(legend.position = "none")
  print(p_box_value_age)
  ggsave(file.path(diretorio_series_temporais, "boxplot_value_age.png"), p_box_value_age, width = 8, height = 6, bg = "white")


salvar_rds_atomico(data_individuais, file.path(dir_data_interim, "data_individuais.rds"))
auditar("Artifacts exploratorios saved in data_interim", "INFO")
