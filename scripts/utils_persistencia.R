library(dplyr)
library(digest)
library(lubridate)
library(readr)
library(stringr)
library(tibble)

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

dir_create_if_needed <- function(path) {
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
  }
}

caminho_base_canonica <- function() {
  "data/alepe.rds"
}

schema_alepe <- function() {
  tibble(
    id_proposicao = character(),
    proposicao = character(),
    Ano = integer(),
    Numero = integer(),
    Tipo = character(),
    data = as.Date(character()),
    autor = character(),
    texto = character(),
    proposicao_original = character(),
    proposicao_link = character(),
    resumo = character(),
    hash_texto = character(),
    status_resumo = character(),
    data_coleta = as.Date(character()),
    data_atualizacao = as.POSIXct(character(), tz = "UTC"),
    data_resumo = as.POSIXct(character(), tz = "UTC")
  )
}

criar_id_proposicao <- function(tipo, ano, numero) {
  stringr::str_to_lower(paste(tipo, ano, numero, sep = "_"))
}

normalizar_texto_hash <- function(texto) {
  texto %>%
    tidyr::replace_na("") %>%
    stringr::str_replace_all("\\s+", " ") %>%
    stringr::str_trim()
}

gerar_hash_texto <- function(texto) {
  vapply(normalizar_texto_hash(texto), digest::digest, FUN.VALUE = character(1))
}

padronizar_base_alepe <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(schema_alepe())
  }

  df <- tibble::as_tibble(df)
  schema <- schema_alepe()
  n_linhas <- nrow(df)

  cols_faltantes <- setdiff(names(schema), names(df))
  for (coluna in cols_faltantes) {
    prototipo <- schema[[coluna]]

    if (inherits(prototipo, "Date")) {
      df[[coluna]] <- as.Date(rep(NA_character_, n_linhas))
    } else if (inherits(prototipo, "POSIXct")) {
      df[[coluna]] <- as.POSIXct(rep(NA_character_, n_linhas), tz = "UTC")
    } else if (is.integer(prototipo)) {
      df[[coluna]] <- rep(NA_integer_, n_linhas)
    } else if (is.double(prototipo)) {
      df[[coluna]] <- rep(NA_real_, n_linhas)
    } else {
      df[[coluna]] <- rep(NA_character_, n_linhas)
    }
  }

  if (all(is.na(df$id_proposicao)) || all(df$id_proposicao == "" | is.na(df$id_proposicao))) {
    tipo_base <- stringr::str_to_lower(df$Tipo %||% "")
    tipo_normalizado <- dplyr::case_when(
      stringr::str_detect(tipo_base, "projet") ~ "projeto",
      stringr::str_detect(tipo_base, "indica") ~ "indicacao",
      stringr::str_detect(tipo_base, "requer") ~ "requerimento",
      TRUE ~ "proposicao"
    )

    df$id_proposicao <- criar_id_proposicao(tipo_normalizado, df$Ano, df$Numero)
  } else {
    idx_sem_id <- is.na(df$id_proposicao) | df$id_proposicao == ""
    if (any(idx_sem_id)) {
      tipo_base <- stringr::str_to_lower(df$Tipo[idx_sem_id] %||% "")
      tipo_normalizado <- dplyr::case_when(
        stringr::str_detect(tipo_base, "projet") ~ "projeto",
        stringr::str_detect(tipo_base, "indica") ~ "indicacao",
        stringr::str_detect(tipo_base, "requer") ~ "requerimento",
        TRUE ~ "proposicao"
      )

      df$id_proposicao[idx_sem_id] <- criar_id_proposicao(
        tipo_normalizado,
        df$Ano[idx_sem_id],
        df$Numero[idx_sem_id]
      )
    }
  }

  idx_sem_proposicao <- is.na(df$proposicao) | df$proposicao == ""
  if (any(idx_sem_proposicao)) {
    df$proposicao[idx_sem_proposicao] <- paste(
      df$Ano[idx_sem_proposicao],
      df$Numero[idx_sem_proposicao],
      sep = "|"
    )
  }

  idx_sem_hash <- is.na(df$hash_texto) | df$hash_texto == ""
  if (any(idx_sem_hash)) {
    df$hash_texto[idx_sem_hash] <- gerar_hash_texto(df$texto[idx_sem_hash])
  }

  idx_sem_status <- is.na(df$status_resumo) | df$status_resumo == ""
  if (any(idx_sem_status)) {
    df$status_resumo[idx_sem_status] <- ifelse(
      is.na(df$resumo[idx_sem_status]) | df$resumo[idx_sem_status] == "",
      "pendente",
      "ok"
    )
  }

  idx_sem_data_coleta <- is.na(df$data_coleta)
  if (any(idx_sem_data_coleta)) {
    df$data_coleta[idx_sem_data_coleta] <- as.Date(df$data[idx_sem_data_coleta])
  }

  idx_sem_data_atualizacao <- is.na(df$data_atualizacao)
  if (any(idx_sem_data_atualizacao)) {
    df$data_atualizacao[idx_sem_data_atualizacao] <- as.POSIXct(
      df$data[idx_sem_data_atualizacao],
      tz = "UTC"
    )
  }

  idx_sem_data_resumo <- is.na(df$data_resumo) & !is.na(df$resumo) & df$resumo != ""
  if (any(idx_sem_data_resumo)) {
    df$data_resumo[idx_sem_data_resumo] <- df$data_atualizacao[idx_sem_data_resumo]
  }

  df %>%
    mutate(
      id_proposicao = as.character(id_proposicao),
      proposicao = as.character(proposicao),
      Ano = suppressWarnings(as.integer(Ano)),
      Numero = suppressWarnings(as.integer(Numero)),
      Tipo = as.character(Tipo),
      data = as.Date(data),
      autor = as.character(autor),
      texto = as.character(texto),
      proposicao_original = as.character(proposicao_original),
      proposicao_link = as.character(proposicao_link),
      resumo = as.character(resumo),
      hash_texto = as.character(hash_texto),
      status_resumo = as.character(status_resumo),
      data_coleta = as.Date(data_coleta),
      data_atualizacao = as.POSIXct(data_atualizacao, tz = "UTC"),
      data_resumo = as.POSIXct(data_resumo, tz = "UTC")
    ) %>%
    select(names(schema))
}

carregar_base_canonica <- function(path = caminho_base_canonica()) {
  if (!file.exists(path)) {
    return(schema_alepe())
  }

  padronizar_base_alepe(readRDS(path))
}

salvar_base_canonica <- function(df, path = caminho_base_canonica()) {
  dir_create_if_needed(dirname(path))
  tmp <- paste0(path, ".tmp")
  saveRDS(padronizar_base_alepe(df), tmp)
  file.rename(tmp, path)
}

criar_backup_base <- function(path = caminho_base_canonica(), data_ref = Sys.Date()) {
  if (!file.exists(path)) {
    return(invisible(NULL))
  }

  dir_create_if_needed("data/backups")
  destino <- file.path("data/backups", paste0("alepe_", format(data_ref, "%Y-%m-%d"), ".rds"))
  file.copy(path, destino, overwrite = TRUE)
  invisible(destino)
}

salvar_snapshot_delta <- function(df, prefixo, data_ref = Sys.Date()) {
  dir_create_if_needed("data/raw")
  caminho <- file.path("data/raw", paste0(prefixo, "_", format(data_ref, "%Y%m%d"), ".rds"))
  saveRDS(tibble::as_tibble(df), caminho)
  invisible(caminho)
}

deduplicar_base_alepe <- function(df) {
  padronizar_base_alepe(df) %>%
    arrange(id_proposicao, desc(data_atualizacao), desc(data_coleta)) %>%
    distinct(id_proposicao, .keep_all = TRUE)
}

marcar_pendencia_resumo <- function(df) {
  agora <- Sys.time()

  df %>%
    mutate(
      resumo = NA_character_,
      status_resumo = "pendente",
      data_atualizacao = agora,
      data_resumo = as.POSIXct(NA, origin = "1970-01-01", tz = "UTC")
    )
}

reaproveitar_resumos <- function(base_atual, base_nova) {
  base_atual <- padronizar_base_alepe(base_atual)
  base_nova <- padronizar_base_alepe(base_nova)

  historico_resumos <- base_atual %>%
    select(
      id_proposicao,
      hash_texto,
      resumo,
      status_resumo,
      data_resumo
    )

  base_nova %>%
    left_join(
      historico_resumos,
      by = c("id_proposicao", "hash_texto"),
      suffix = c("", "_historico")
    ) %>%
    mutate(
      resumo = coalesce(resumo_historico, resumo),
      status_resumo = case_when(
        !is.na(resumo_historico) ~ coalesce(status_resumo_historico, "ok"),
        TRUE ~ coalesce(status_resumo, "pendente")
      ),
      data_resumo = coalesce(data_resumo_historico, data_resumo)
    ) %>%
    select(-ends_with("_historico"))
}

selecionar_pendencias_resumo <- function(df) {
  padronizar_base_alepe(df) %>%
    filter(is.na(resumo) | resumo == "" | status_resumo %in% c(NA, "", "pendente", "erro"))
}
