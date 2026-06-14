# ==============================================================================
# _helpers.R
# Shared utility functions for logging, I/O, checkpoints, cache, retry and rates
# ==============================================================================

salvar_csv_duplo <- function(df, nome_file, salvar_em_results = TRUE) {
  write.csv(df, file.path(dir_audit, nome_file), row.names = FALSE)

  if(salvar_em_results) {
    write.csv(df, file.path(dir_results_tables, nome_file), row.names = FALSE)
  }
}

salvar_txt_duplo <- function(texto, nome_file) {
  writeLines(texto, file.path(dir_audit, nome_file))
  writeLines(texto, file.path(dir_results_models, nome_file))
}

salvar_csv_models <- function(df, nome_file, salvar_em_audit = TRUE) {
  if(salvar_em_audit) {
    write.csv(df, file.path(dir_audit, nome_file), row.names = FALSE)
  }

  write.csv(df, file.path(dir_results_models, nome_file), row.names = FALSE)
}

salvar_txt_audit <- function(texto, nome_file) {
  writeLines(texto, file.path(dir_audit, nome_file))
}

normalizar_inicio_mes <- function(data_ref) {
  data_ref <- if(inherits(data_ref, "Date")) data_ref else as.Date(data_ref, origin = "1970-01-01")
  as.Date(format(data_ref, "%Y-%m-01"))
}

normalizar_fim_mes <- function(data_ref, data_limite = end_date) {
  data_inicio <- normalizar_inicio_mes(data_ref)
  min(as.Date(ceiling_date(data_inicio, "month") - days(1)), data_limite)
}

criar_tabela_checkpoint_vazia <- function() {
  tibble(
    periodo = character(),
    ano = integer(),
    mes = integer(),
    data_inicio = character(),
    data_fim = character(),
    status = character(),
    attempts = integer(),
    origem = character(),
    registros = integer(),
    cache_file = character(),
    mensagem = character(),
    atualizado_em = character()
  )
}

ler_checkpoint_download <- function(caminho) {
  checkpoint_vazio <- criar_tabela_checkpoint_vazia()

  if(!file.exists(caminho)) {
    return(checkpoint_vazio)
  }

  checkpoint <- tryCatch(
    as_tibble(read.csv(caminho, stringsAsFactors = FALSE, na.strings = c("", "NA"))),
    error = function(e) {
      auditar(paste("Checkpoint corrompido em", caminho, "- recriando estrutura:" , e$message), "AVISO")
      checkpoint_vazio
    }
  )

  colunas_esperadas <- names(checkpoint_vazio)
  colunas_faltantes <- setdiff(colunas_esperadas, names(checkpoint))

  for(coluna in colunas_faltantes) {
    prototipo <- checkpoint_vazio[[coluna]]
    if(is.integer(prototipo)) {
      checkpoint[[coluna]] <- rep(NA_integer_, nrow(checkpoint))
    } else if(is.numeric(prototipo)) {
      checkpoint[[coluna]] <- rep(NA_real_, nrow(checkpoint))
    } else {
      checkpoint[[coluna]] <- rep(NA_character_, nrow(checkpoint))
    }
  }

  checkpoint %>%
    dplyr::select(all_of(colunas_esperadas))
}

atualizar_checkpoint_download <- function(
  caminho,
  periodo,
  data_inicio,
  data_fim,
  status,
  attempts = NA_integer_,
  origem = NA_character_,
  registros = NA_integer_,
  cache_file = NA_character_,
  mensagem = NA_character_
) {
  checkpoint <- ler_checkpoint_download(caminho)

  novo_registro <- tibble(
    periodo = periodo,
    ano = year(data_inicio),
    mes = month(data_inicio),
    data_inicio = as.character(data_inicio),
    data_fim = as.character(data_fim),
    status = status,
    attempts = as.integer(attempts),
    origem = origem,
    registros = as.integer(registros),
    cache_file = cache_file,
    mensagem = mensagem,
    atualizado_em = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )

  checkpoint <- checkpoint %>%
    filter(periodo != !!periodo) %>%
    bind_rows(novo_registro) %>%
    arrange(ano, mes)

  write.csv(checkpoint, caminho, row.names = FALSE)
  invisible(checkpoint)
}

salvar_rds_atomico <- function(objeto, caminho) {
  caminho_tmp <- paste0(caminho, ".tmp")

  if(file.exists(caminho_tmp)) {
    unlink(caminho_tmp)
  }

  saveRDS(objeto, caminho_tmp)

  if(file.exists(caminho)) {
    unlink(caminho)
  }

  file.rename(caminho_tmp, caminho)
}

carregar_cache_rds <- function(caminho) {
  if(!file.exists(caminho)) {
    return(NULL)
  }

  tryCatch(
    readRDS(caminho),
    error = function(e) {
      auditar(paste("Cache corrompido removido:", caminho, "-", e$message), "AVISO")
      unlink(caminho)
      NULL
    }
  )
}

executar_with_retry <- function(
  expr_fun,
  descricao,
  max_attempts = max_attempts_download,
  espera_segundos = espera_retry_download,
  timeout_segundos = timeout_download_segundos
) {
  ultimo_erro <- NULL

  for(attempt in seq_len(max_attempts)) {
    auditar(paste0(descricao, " | attempt ", attempt, "/", max_attempts), "INFO")

    resultado <- tryCatch(
      {
        timeout_anterior <- getOption("timeout")
        if(is.null(timeout_anterior)) timeout_anterior <- 60

        options(timeout = max(timeout_anterior, timeout_segundos))
        on.exit(options(timeout = timeout_anterior), add = TRUE)

        setTimeLimit(cpu = Inf, elapsed = timeout_segundos, transient = TRUE)
        on.exit(setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE), add = TRUE)

        expr_fun()
      },
      error = function(e) e
    )

    setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE)

    if(!inherits(resultado, "error")) {
      return(list(resultado = resultado, attempts = attempt))
    }

    ultimo_erro <- resultado
    auditar(paste0(descricao, " failed na attempt ", attempt, ": ", ultimo_erro$message), "AVISO")

    if(attempt < max_attempts) {
      pausa_atual <- espera_segundos * attempt
      auditar(paste0("Waiting ", pausa_atual, " segundos antes de nova attempt for ", descricao), "INFO")
      Sys.sleep(pausa_atual)
    }
  }

  stop(paste0(descricao, " failed after ", max_attempts, " attempts: ", ultimo_erro$message))
}

carregar_ou_baixar_datasus_mes <- function(data_mes) {
  data_inicio <- normalizar_inicio_mes(data_mes)
  data_fim <- normalizar_fim_mes(data_mes)
  periodo <- format(data_inicio, "%Y-%m")
  cache_file <- file.path(dir_cache_datasus, paste0("sih_rd_circulatorio_", format(data_inicio, "%Y_%m"), ".rds"))

  data_cache <- carregar_cache_rds(cache_file)
  if(!is.null(data_cache)) {
    atualizar_checkpoint_download(
      checkpoint_datasus,
      periodo = periodo,
      data_inicio = data_inicio,
      data_fim = data_fim,
      status = "cache",
      attempts = 0L,
      origem = "cache",
      registros = nrow(data_cache),
      cache_file = cache_file
    )
    auditar(paste("DATASUS", periodo, "loaded from cache with", nrow(data_cache), "filtered records"))
    return(data_cache)
  }

  resultado_download <- executar_with_retry(
    expr_fun = function() {
      fetch_datasus(
        year_start = year(data_inicio),
        month_start = month(data_inicio),
        year_end = year(data_inicio),
        month_end = month(data_inicio),
        uf = "RJ",
        information_system = "SIH-RD"
      )
    },
    descricao = paste("Download DATASUS SIH-RD", periodo)
  )

  data_filtrados <- resultado_download$resultado %>%
    filter(MUNIC_RES == "330100", substr(DIAG_PRINC, 1, 1) == "I")

  salvar_rds_atomico(data_filtrados, cache_file)

  atualizar_checkpoint_download(
    checkpoint_datasus,
    periodo = periodo,
    data_inicio = data_inicio,
    data_fim = data_fim,
    status = "ok",
    attempts = resultado_download$attempts,
    origem = "download",
    registros = nrow(data_filtrados),
    cache_file = cache_file
  )

  auditar(paste("DATASUS", periodo, "downloaded successfully e saved to cache with", nrow(data_filtrados), "filtered records"))
  data_filtrados
}

carregar_ou_baixar_weather_mes <- function(data_mes) {
  data_inicio <- normalizar_inicio_mes(data_mes)
  data_fim <- normalizar_fim_mes(data_mes)
  periodo <- format(data_inicio, "%Y-%m")
  cache_file <- file.path(dir_cache_weather, paste0("inmet_a607_", format(data_inicio, "%Y_%m"), ".rds"))

  data_cache <- carregar_cache_rds(cache_file)
  if(!is.null(data_cache)) {
    atualizar_checkpoint_download(
      checkpoint_weather,
      periodo = periodo,
      data_inicio = data_inicio,
      data_fim = data_fim,
      status = "cache",
      attempts = 0L,
      origem = "cache",
      registros = nrow(data_cache),
      cache_file = cache_file
    )
    auditar(paste("INMET", periodo, "loaded from cache with", nrow(data_cache), "daily records"))
    return(data_cache)
  }

  resultado_download <- executar_with_retry(
    expr_fun = function() {
      download_AWS_INMET_daily(
        stations = "A607",
        start_date = data_inicio,
        end_date = data_fim
      )
    },
    descricao = paste("Download INMET A607", periodo)
  )

  weather_data_lote <- resultado_download$resultado

  if(!"date" %in% names(weather_data_lote)) {
    stop(paste("Download INMET retornou lote sem coluna date for", periodo))
  }

  weather_data_lote$date <- as.Date(weather_data_lote$date)
  salvar_rds_atomico(weather_data_lote, cache_file)

  atualizar_checkpoint_download(
    checkpoint_weather,
    periodo = periodo,
    data_inicio = data_inicio,
    data_fim = data_fim,
    status = "ok",
    attempts = resultado_download$attempts,
    origem = "download",
    registros = nrow(weather_data_lote),
    cache_file = cache_file
  )

  auditar(paste("INMET", periodo, "downloaded successfully e saved to cache with", nrow(weather_data_lote), "daily records"))
  weather_data_lote
}

calcular_rate <- function(eventos, population, fator = 10000) {
  return((eventos / population) * fator)
}

calcular_rate_segura <- function(eventos, population, fator = 10000) {
  eventos <- as.numeric(eventos)
  population <- as.numeric(population)
  tamanho_saida <- max(length(eventos), length(population))

  eventos <- rep_len(eventos, tamanho_saida)
  population <- rep_len(population, tamanho_saida)

  resultado <- rep(NA_real_, tamanho_saida)
  flag_valido <- !is.na(eventos) & !is.na(population) & population > 0

  resultado[flag_valido] <- calcular_rate(eventos[flag_valido], population[flag_valido], fator = fator)
  resultado
}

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

    formatC(value, format = "f", digits = 4)
  }, character(1))
}
