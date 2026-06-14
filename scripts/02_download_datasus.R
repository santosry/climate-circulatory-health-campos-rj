# ==============================================================================
# 02_download_datasus.R - DATASUS extraction and hospital data prefortion
# ==============================================================================

if(!exists(".cmc_setup_loaded", inherits = TRUE)) {
  source(file.path("scripts", "01_setup.R"), local = FALSE)
}

# ------------------------------------------------------------------------------
# 3. DOWNLOAD DOS DADOS DE INTERNAÇÕES (DATASUS - SIH-RD) ANO A ANO
# ------------------------------------------------------------------------------

auditar("Downloading data de admissions of circulatory system diseases (microdatasus) - year by year")

# Lista for armazenar os data de cada lote monthly
lista_admissions <- list()
lotes_monthly_analise <- seq.Date(normalizar_inicio_mes(start_date), normalizar_inicio_mes(end_date), by = "month")
falhas_download_datasus <- list()

for(data_lote in lotes_monthly_analise) {
  data_lote <- normalizar_inicio_mes(data_lote)
  periodo_lote <- format(data_lote, "%Y-%m")
  cat("Processing period", periodo_lote, "\n")

  data_lote <- tryCatch(
    carregar_ou_baixar_datasus_mes(data_lote),
    error = function(e) {
      data_inicio_lote <- normalizar_inicio_mes(data_lote)
      data_fim_lote <- normalizar_fim_mes(data_lote)
      cache_file <- file.path(dir_cache_datasus, paste0("sih_rd_circulatorio_", format(data_inicio_lote, "%Y_%m"), ".rds"))

      atualizar_checkpoint_download(
        checkpoint_datasus,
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

      falhas_download_datasus[[length(falhas_download_datasus) + 1]] <<- tibble(
        periodo = periodo_lote,
        ano = year(data_inicio_lote),
        mes = month(data_inicio_lote),
        erro = e$message
      )

      auditar(paste("Falha persistente no lote DATASUS", periodo_lote, ":", e$message), "ERRO")
      NULL
    }
  )

  if(!is.null(data_lote)) {
    lista_admissions[[periodo_lote]] <- data_lote
  }
}

if(length(falhas_download_datasus) > 0) {
  tabela_falhas_datasus <- bind_rows(falhas_download_datasus)
  write.csv(tabela_falhas_datasus, file.path(dir_audit, "falhas_download_datasus.csv"), row.names = FALSE)

  stop(
    paste0(
      "Downloads DATASUS incomplete after retries. Rerun the script to resume from the checkpoint. ",
      "Lotes pendentes: ",
      paste(tabela_falhas_datasus$periodo, collapse = ", ")
    )
  )
}

if(length(lista_admissions) == 0) {
  stop("No lote DATASUS foi obtido with successfully.")
}

# Combina todos os anos em um único data frame
sih_raw <- bind_rows(lista_admissions)
salvar_rds_atomico(sih_raw, file.path(dir_cache_datasus, "sih_rd_circulatorio_2017_2024_filtrado.rds"))

if(interactive()) View(sih_raw)

# calcular days de length of stay a partir de DT_INTER e DT_SAIDA, with tratamento de formatos e values invalid
 calcular_length_of_stay_sih <- function(
   sih_raw,
   caminho_figura = file.path(dir_figures, "grafico_days_length_of_stay.png"),
   caminho_tabela = file.path(dir_figures, "frequencia_days_length_of_stay.csv")
 ) {
   normalizar_data_sih <- function(x) {
     x_chr <- trimws(as.character(x))
     x_chr[x_chr %in% c("", "NA", "<NA>")] <- NA_character_
     x_chr[!is.na(x_chr) & nchar(x_chr) != 8] <- NA_character_
 
     data_formatada <- ifelse(
       is.na(x_chr),
       NA_character_,
       paste0(
         substr(x_chr, 1, 4), "-",
         substr(x_chr, 5, 6), "-",
         substr(x_chr, 7, 8)
       )
     )
 
     as.Date(data_formatada)
   }
 
   if(!all(c("DT_INTER", "DT_SAIDA") %in% names(sih_raw))) {
     stop("O data frame sih_raw precisa conter as colunas DT_INTER e DT_SAIDA.")
   }
 
   data_length_of_stay <- sih_raw %>%
     mutate(
       data_entrada = normalizar_data_sih(DT_INTER),
       data_saida = normalizar_data_sih(DT_SAIDA),
       days_length_of_stay = as.numeric(data_saida - data_entrada)
     ) %>%
     mutate(
       days_length_of_stay = if_else(
         !is.na(days_length_of_stay) & days_length_of_stay >= 0,
         days_length_of_stay,
         NA_real_
       )
     )
 
   data_validos <- data_length_of_stay %>%
     filter(!is.na(days_length_of_stay))
 
   if(nrow(data_validos) == 0) {
     stop("No day de length_of_stay valido foi calculated a partir de DT_INTER e DT_SAIDA.")
   }
 
   frequencia_days <- data_validos %>%
     count(days_length_of_stay, name = "admissions") %>%
     arrange(days_length_of_stay)
 
   summary_length_of_stay <- data_validos %>%
     summarise(
       registros_totais = nrow(sih_raw),
       registros_validos = n(),
       registros_invalidos = nrow(sih_raw) - n(),
       length_of_stay_total_days = sum(days_length_of_stay, na.rm = TRUE),
       mean_days = mean(days_length_of_stay, na.rm = TRUE),
       median_days = median(days_length_of_stay, na.rm = TRUE),
       p25 = quantile(days_length_of_stay, 0.25, na.rm = TRUE),
       p75 = quantile(days_length_of_stay, 0.75, na.rm = TRUE),
       minimo = min(days_length_of_stay, na.rm = TRUE),
       maximo = max(days_length_of_stay, na.rm = TRUE)
     )

  limite_visualization_hist <- max(
    15,
    ceiling(as.numeric(quantile(data_validos$days_length_of_stay, probs = 0.99, na.rm = TRUE, names = FALSE)))
  )
  registros_cauda_hist <- sum(data_validos$days_length_of_stay > limite_visualization_hist, na.rm = TRUE)
  percentual_cauda_hist <- round(100 * registros_cauda_hist / nrow(data_validos), 2)

  summary_length_of_stay <- summary_length_of_stay %>%
    mutate(
      limite_visualization_hist = limite_visualization_hist,
      registros_cauda_hist = registros_cauda_hist,
      percentual_cauda_hist = percentual_cauda_hist
    )
 
   grafico_length_of_stay <- ggplot(data_validos, aes(x = days_length_of_stay)) +
     geom_histogram(
       binwidth = 1,
       boundary = 0,
       closed = "left",
       fill = viridis::viridis(5, option = "C")[4],
       color = "white",
       alpha = 0.95
     ) +
     geom_vline(
       xintercept = summary_length_of_stay$median_days,
       color = "#D55E00",
       linetype = "dashed",
       linewidth = 0.9
     ) +
     geom_vline(
       xintercept = summary_length_of_stay$mean_days,
       color = "#0072B2",
       linetype = "dotted",
       linewidth = 0.9
     ) +
    coord_cartesian(xlim = c(0, summary_length_of_stay$limite_visualization_hist)) +
     labs(
       title = "Distribuicao dos days de length_of_stay hospitalar",
       subtitle = paste0(
         "Doencas do aparelho circulatorio - Campos dos Goytacazes (n = ",
         format(
           summary_length_of_stay$registros_validos,
           big.mark = ".",
           scientific = FALSE,
           trim = TRUE
         ),
        ") | exibicao central ate o p99 = ",
        summary_length_of_stay$limite_visualization_hist,
        " days"
       ),
       x = "Days of length_of_stay",
       y = "Number de admissions",
       caption = paste0(
         "Dates normalizadas a partir de DT_INTER e DT_SAIDA. ",
         "Mean = ", round(summary_length_of_stay$mean_days, 1),
         " days; median = ", round(summary_length_of_stay$median_days, 1),
         " days; IIQ = ", round(summary_length_of_stay$p25, 1),
        "-", round(summary_length_of_stay$p75, 1), " days. ",
        registros_cauda_hist, " admissions (", percentual_cauda_hist,
        "%) ficaram acima do limite de exibição e seguem preservadas na tabela withpleta de frequências."
       )
     ) +
     theme_minimal(base_size = 12) +
     theme(
       panel.grid.minor = element_blank(),
       plot.title = element_text(face = "bold"),
       plot.subtitle = element_text(size = 10),
       plot.caption = element_text(size = 9, hjust = 0),
       axis.title = element_text(face = "bold")
     )
 
   write.csv(frequencia_days, caminho_tabela, row.names = FALSE)
   ggsave(caminho_figura, grafico_length_of_stay, width = 10, height = 6, dpi = 300, bg = "white")
 
   auditar(
     paste(
       "Days of length_of_stay calculated for",
       summary_length_of_stay$registros_validos,
       "admissions validas."
     )
   )
  auditar(
    paste0(
      "Grafico de length_of_stay exibido ate ",
      summary_length_of_stay$limite_visualization_hist,
      " days (p99), with ",
      summary_length_of_stay$registros_cauda_hist,
      " registros acima desse limite preservados fora da janela visual."
    )
  )
 
   list(
     data = data_length_of_stay,
     frequencia = frequencia_days,
     summary = summary_length_of_stay,
     grafico = grafico_length_of_stay
   )
 }
 
 resultado_length_of_stay <- calcular_length_of_stay_sih(sih_raw)
 sih_raw <- resultado_length_of_stay$data

auditar(paste("Total de registros baixados e filtrados:", nrow(sih_raw)))
 
if(interactive()) View(sih_raw)

# Agregar por month de admission e deaths
admissions_monthly <- sih_raw %>%
  mutate(
    data = as.Date(paste(ANO_CMPT, MES_CMPT, "01", sep = "-")),
    ano  = as.numeric(ANO_CMPT),
    mes  = as.numeric(MES_CMPT),
    deaths = case_when(
      trimws(as.character(MORTE)) %in% c("1", "01") ~ 1,
      trimws(as.character(MORTE)) %in% c("0", "00") ~ 0,
      TRUE ~ NA_real_
    )
  ) %>%
  group_by(data, ano, mes) %>%
  summarise(
    admissions = n(),
    deaths = sum(deaths, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    rate_admission_10000 = calcular_rate_segura(admissions, population_total),
    rate_mortality_hosp_10000 = calcular_rate_segura(deaths, population_total),
    case_fatality_hospitalar_percentual = calcular_rate_segura(deaths, admissions, fator = 100)
  ) %>%
  arrange(data)

auditar(paste("Admissions/deaths data processed:", nrow(admissions_monthly), "meses with registros"))


salvar_rds_atomico(sih_raw, file.path(dir_data_interim, "sih_raw.rds"))
salvar_rds_atomico(admissions_monthly, file.path(dir_data_interim, "admissions_monthly.rds"))
auditar("Artifacts DATASUS saved in data_interim", "INFO")
