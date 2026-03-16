library(dplyr)
library(glue)
library(purrr)
library(tibble)

source("scripts/biblioteca.R")
source("scripts/utils_persistencia.R")

processar_resumos_pendentes <- function(modelo = "llama3.2") {
  base <- carregar_base_canonica()
  pendentes <- selecionar_pendencias_resumo(base)

  if (nrow(pendentes) == 0) {
    message("Nenhuma proposição pendente de resumo.")
    return(invisible(base))
  }

  dir_create_if_needed("data/checkpoints")
  checkpoint <- file.path(
    "data/checkpoints",
    paste0("resumos_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds")
  )

  MODELO_LOCAL <<- modelo

  for (i in seq_len(nrow(pendentes))) {
    cat(glue::glue("\rProcessando resumo {i}/{nrow(pendentes)}..."))

    id_item <- pendentes$id_proposicao[i]
    texto_item <- pendentes$texto[i]
    resultado <- resumir_classificar_ollama(texto_item)
    data_resumo_item <- Sys.time()
    status_item <- if (is.na(resultado) || resultado == "") "erro" else "ok"

    base <- base %>%
      mutate(
        resumo = case_when(id_proposicao == id_item ~ resultado, TRUE ~ resumo),
        status_resumo = case_when(id_proposicao == id_item ~ status_item, TRUE ~ status_resumo),
        data_resumo = case_when(id_proposicao == id_item ~ data_resumo_item, TRUE ~ data_resumo)
      )

    salvar_base_canonica(base)
    saveRDS(
      list(
        processados = pendentes$id_proposicao[1:i],
        pendentes_totais = pendentes$id_proposicao,
        ultima_atualizacao = Sys.time()
      ),
      checkpoint
    )
  }

  cat("\nResumos atualizados.\n")
  invisible(base)
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  modelo_arg <- if (length(args) >= 1) args[[1]] else "llama3.2"
  processar_resumos_pendentes(modelo = modelo_arg)
}
