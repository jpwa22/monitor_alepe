library(dplyr)
library(glue)
library(purrr)
library(stringr)
library(tidyr)

eixos_monitor <- c(
  "Educação, Conhecimento e Inovação",
  "Saúde e Qualidade de Vida",
  "Segurança Cidadã",
  "Políticas para Mulheres",
  "Inclusão Social e Direitos Humanos",
  "Cidades Sustentáveis e Resilientes",
  "Zona Rural Mais Forte",
  "Clima e Meio Ambiente",
  "Competitividade e Dinamismo Econômico",
  "Turismo",
  "Cultura e Economia Criativa",
  "Ciência, Tecnologia e Inovação",
  "Gestão, Transparência e Colaboração"
)

autores_especiais_monitor <- c(
  "ASSUNTOS Municipais",
  "Administração Pública",
  "Cidadania, Direitos Humanos e Participação Popular",
  "Educação e Cultura",
  "Finanças, Orçamento e Tributação",
  "Redação Final",
  "Segurança Pública e Defesa Social",
  "Constituição, Legislação e Justiça",
  "Defesa dos Direitos da Mulher",
  "Desenvolvimento Econômico e Turismo",
  "Saúde e Assistência Social",
  "Comissão de Ciência, Tecnologia e Inovação",
  "Agricultura, Pecuária e desenvolvimento Rural",
  "Meio Ambiente, Sustentabilidade E PROTEÇÃO ANIMAL",
  "RAQUEL TEIXEIRA LYRA LUCENA",
  "PRESIDENTE DA ASSEMBLEIA LEGISLATIVA DO ESTADO DE PERNAMBUCO"
)

lista_passiva_monitor <- c(
  "voto de aplauso",
  "votos de aplauso",
  "voto de aplausos",
  "votos de aplausos",
  "votação de aplauso",
  "voto de congratulações"
)

regex_temas_monitor <- function() {
  eixos_monitor %>%
    sort() %>%
    stringr::str_to_lower() %>%
    glue::glue_collapse(sep = "|")
}

regex_passiva_monitor <- function() {
  glue::glue("\\b{lista_passiva_monitor}\\b") %>%
    glue::glue_collapse(sep = "|")
}

limpar_html_monitor <- function(texto) {
  texto %>%
    replace_na("") %>%
    stringr::str_replace_all("<[^>]+>", "") %>%
    stringr::str_squish()
}

preparar_base_alepe <- function(df, data_minima = as.Date("2023-01-01")) {
  temas_regex <- regex_temas_monitor()

  df %>%
    mutate(
      autor = ifelse(is.na(autor) | autor == "", "Não declarado", autor),
      resumo = ifelse(is.na(resumo), "", resumo)
    ) %>%
    filter(data >= data_minima) %>%
    filter(stringr::str_detect(resumo, "\n")) %>%
    mutate(
      temas = stringr::str_split_i(resumo, "\n{1,2}", 2),
      resumo = stringr::str_split_i(resumo, "\n{1,2}", 1)
    ) %>%
    mutate(
      resumo = stringr::str_remove(resumo, "^(Resumo do texto: |Resumo: )"),
      temas = stringr::str_to_lower(temas),
      temas = stringr::str_extract_all(temas, temas_regex),
      temas = purrr::map(temas, glue::glue_collapse, sep = "|"),
      temas = purrr::map_chr(temas, ~ ifelse(purrr::is_empty(.x), "", .x))
    ) %>%
    filter(stringr::str_length(temas) > 0) %>%
    mutate(
      tipoAutor = ifelse(
        autor %in% autores_especiais_monitor,
        "Comissão ou ente especial",
        "Deputada(o)"
      )
    ) %>%
    arrange(desc(data), autor, proposicao_original)
}

dados_relatorio_semanal <- function(df, janela_dias = 10) {
  base <- preparar_base_alepe(df)
  data_final <- max(base$data, na.rm = TRUE)
  data_ref <- data_final - janela_dias

  list(
    base = base,
    base_recente = base %>% filter(data >= data_ref),
    temas_expandido = base %>% tidyr::separate_rows(temas, sep = "\\|"),
    data_ref = data_ref,
    data_final = data_final
  )
}
