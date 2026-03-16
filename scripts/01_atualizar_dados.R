library(dplyr)
library(lubridate)
library(purrr)
library(readr)
library(stringr)
library(tibble)

source("scripts/biblioteca.R")
source("scripts/utils_persistencia.R")

link_proposicao <- function(tipo_api, numero, ano) {
  paste0(
    "https://dadosabertos.alepe.pe.gov.br/api/v1/proposicoes/",
    tipo_api,
    "/?numero=",
    numero,
    "&ano=",
    ano
  )
}

coletar_projetos_ano <- function(ano_ref) {
  projetos_df <- get_lista_projetos(ano_ref)
  if (is.null(projetos_df) || nrow(projetos_df) == 0) {
    return(schema_alepe())
  }

  purrr::map_dfr(seq_len(nrow(projetos_df)), function(i) {
    numero <- as.integer(projetos_df$numero[i])
    ano_item <- as.integer(projetos_df$ano[i])
    xml <- get_projeto(numero, ano_item)
    parsed <- parse_projeto(xml, numero, ano_item)

    if (is.null(parsed)) {
      return(tibble())
    }

    data_criacao <- parsed$datas %>%
      filter(tipo == "criacao") %>%
      summarise(
        data = if (all(is.na(valor))) as.Date(NA) else min(valor, na.rm = TRUE)
      ) %>%
      pull(data)

    autores <- parsed$autores %>%
      distinct(nome, tipo) %>%
      summarise(nome = paste(nome, collapse = "; ")) %>%
      pull(nome)

    texto <- dplyr::coalesce(parsed$principal$materia, parsed$principal$ementa)
    id <- criar_id_proposicao("projeto", ano_item, numero)

    tibble(
      id_proposicao = id,
      proposicao = paste(ano_item, numero, sep = "|"),
      Ano = ano_item,
      Numero = numero,
      Tipo = "Projetos",
      data = as.Date(data_criacao),
      autor = autores %||% "Não declarado",
      texto = texto,
      proposicao_original = paste0("Projeto ", numero, "/", ano_item),
      proposicao_link = link_proposicao("projetos", numero, ano_item)
    )
  })
}

coletar_indicacoes_ano <- function(ano_ref) {
  indicacoes <- get_lista_indicacoes(ano_ref)
  if (is.null(indicacoes) || nrow(indicacoes) == 0) {
    return(schema_alepe())
  }

  indicacoes %>%
    transmute(
      id_proposicao = criar_id_proposicao("indicacao", ano, numero),
      proposicao = paste(ano, numero, sep = "|"),
      Ano = as.integer(ano),
      Numero = as.integer(numero),
      Tipo = "Indicação",
      data = as.Date(dataPublicacao),
      autor = autores,
      texto = ementa,
      proposicao_original = paste0("Indicação ", numero, "/", ano),
      proposicao_link = link_proposicao("indicacoes", numero, ano)
    )
}

coletar_requerimentos_ano <- function(ano_ref) {
  requerimentos <- get_lista_requerimentos(ano_ref)
  if (is.null(requerimentos) || nrow(requerimentos) == 0) {
    return(schema_alepe())
  }

  requerimentos %>%
    mutate(
      ementa = purrr::map_chr(ementa, ~ xml2::xml_text(xml2::read_html(.x %||% ""))),
      dataPublicacao = suppressWarnings(lubridate::dmy(dataPublicacao))
    ) %>%
    transmute(
      id_proposicao = criar_id_proposicao("requerimento", ano, numero),
      proposicao = paste(ano, numero, sep = "|"),
      Ano = as.integer(ano),
      Numero = as.integer(numero),
      Tipo = "Requerimento",
      data = as.Date(dataPublicacao),
      autor = nome,
      texto = ementa,
      proposicao_original = paste0("Requerimento ", numero, "/", ano),
      proposicao_link = link_proposicao("requerimentos", numero, ano)
    )
}

coletar_proposicoes_ano <- function(ano_ref) {
  bind_rows(
    coletar_projetos_ano(ano_ref),
    coletar_indicacoes_ano(ano_ref),
    coletar_requerimentos_ano(ano_ref)
  ) %>%
    mutate(
      hash_texto = gerar_hash_texto(texto),
      resumo = NA_character_,
      status_resumo = "pendente",
      data_coleta = Sys.Date(),
      data_atualizacao = Sys.time(),
      data_resumo = as.POSIXct(NA, origin = "1970-01-01", tz = "UTC")
    ) %>%
    padronizar_base_alepe()
}

mesclar_base_incremental <- function(base_atual, base_nova) {
  base_atual <- padronizar_base_alepe(base_atual)
  base_nova <- padronizar_base_alepe(base_nova)

  base_nova <- reaproveitar_resumos(base_atual, base_nova)

  ids_atualizados <- unique(base_nova$id_proposicao)

  bind_rows(
    base_atual %>% filter(!id_proposicao %in% ids_atualizados),
    base_nova
  ) %>%
    deduplicar_base_alepe()
}

atualizar_base_monitor <- function(ano_ref = lubridate::year(Sys.Date())) {
  base_atual <- carregar_base_canonica()
  criar_backup_base()

  base_nova <- coletar_proposicoes_ano(ano_ref)
  if (nrow(base_nova) == 0) {
    warning("Nenhuma proposição foi coletada para o ano informado.")
    return(invisible(base_atual))
  }
  salvar_snapshot_delta(base_nova, paste0("proposicoes_", ano_ref))

  base_final <- mesclar_base_incremental(base_atual, base_nova)
  salvar_base_canonica(base_final)

  dir_create_if_needed("data/final")
  readr::write_excel_csv2(base_final, "data/final/alepe_base_consolidada.csv")

  resumo_execucao <- tibble(
    ano_processado = ano_ref,
    total_base = nrow(base_final),
    total_coletado = nrow(base_nova),
    pendentes_resumo = nrow(selecionar_pendencias_resumo(base_final)),
    data_execucao = Sys.time()
  )

  print(resumo_execucao)
  invisible(base_final)
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  ano_arg <- if (length(args) >= 1) as.integer(args[[1]]) else lubridate::year(Sys.Date())
  atualizar_base_monitor(ano_ref = ano_arg)
}
