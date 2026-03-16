library(dplyr)
library(ellmer)
library(glue)
library(readr)
library(tidyr)

source("scripts/utils_persistencia.R")
source("scripts/utils_preparo.R")

gerar_prompt_executivo <- function(df_recente) {
  total_geral <- nrow(df_recente)

  contagem_tipos <- df_recente %>%
    mutate(tipo_prompt = stringr::word(proposicao_original, 1)) %>%
    count(tipo_prompt) %>%
    tibble::deframe()

  top_temas <- df_recente %>%
    tidyr::separate_rows(temas, sep = "\\|") %>%
    count(temas, sort = TRUE) %>%
    head(5) %>%
    mutate(texto = paste0("- ", temas, ": ", n)) %>%
    pull(texto) %>%
    paste(collapse = "\n")

  projetos_texto <- df_recente %>%
    filter(stringr::str_detect(proposicao_original, "Projeto")) %>%
    mutate(texto = paste0("Autor: ", autor, " | Resumo: ", resumo)) %>%
    pull(texto) %>%
    paste(collapse = "\n")

  glue::glue(
    "Atue como um Analista de Dados. Com base nos dados abaixo da ALEPE, gere um relatório executivo conciso.\n\n",
    "PERÍODO: {min(df_recente$data)} a {max(df_recente$data)}\n",
    "TOTAL DE PROPOSIÇÕES: {total_geral}\n",
    "INDICAÇÕES: {if ('Indicação' %in% names(contagem_tipos)) contagem_tipos['Indicação'] else 0}\n",
    "PROJETOS DE LEI: {if ('Projeto' %in% names(contagem_tipos)) contagem_tipos['Projeto'] else 0}\n\n",
    "RANKING DE TEMAS:\n{top_temas}\n\n",
    "DETALHAMENTO DE PROJETOS DE LEI:\n{projetos_texto}\n\n",
    "INSTRUÇÕES DE SAÍDA:\n",
    "- Resuma os principais temas discutidos na semana.\n",
    "- Destaque impactos no Orçamento Público.\n",
    "- Use um tom formal e direto.\n",
    "- Não inclua próximos passos, tabelas ou títulos extras."
  )
}

gerar_relatorio_executivo <- function(janela_dias = 10, model = "gemini-2.5-flash") {
  api_key <- Sys.getenv("GEMINI_API_KEY_MONITOR_ALEPE")
  if (api_key == "") {
    stop("A variável de ambiente GEMINI_API_KEY_MONITOR_ALEPE não está configurada.")
  }

  base <- carregar_base_canonica()
  contexto <- dados_relatorio_semanal(base, janela_dias = janela_dias)
  if (nrow(contexto$base_recente) == 0) {
    stop("Não há dados recentes suficientes para gerar o relatório semanal.")
  }
  prompt <- gerar_prompt_executivo(contexto$base_recente)

  chat <- ellmer::chat_google_gemini(
    base_url = "https://generativelanguage.googleapis.com/v1beta/",
    api_key = api_key,
    model = model
  )

  resposta <- chat$chat(prompt)

  dir_create_if_needed("relatorio_semanal")
  dir_create_if_needed("data/final")
  readr::write_excel_csv2(contexto$base_recente, "data/final/data_rel.csv")
  writeLines(as.character(resposta), "relatorio_semanal/relatorio.txt", useBytes = TRUE)
  writeLines(as.character(resposta), "data/final/relatorio_semanal.txt", useBytes = TRUE)

  invisible(resposta)
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  janela_arg <- if (length(args) >= 1) as.integer(args[[1]]) else 10
  gerar_relatorio_executivo(janela_dias = janela_arg)
}
