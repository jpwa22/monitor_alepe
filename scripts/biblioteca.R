library(tidyverse)
library(httr)
library(httr2)
library(glue)
library(xml2)
library(dplyr)
library(purrr)
library(tidyr)
library(lubridate)
library(arrow)
library(DBI)
library(duckdb)
library(jsonlite)

# Indicações --------------------------------------------------------------
# 1. Buscar lista de indicacoes por ano
get_lista_indicacoes <- function(ano) {
  url <- paste0("https://dadosabertos.alepe.pe.gov.br/api/v1/proposicoes/indicacoes/?ano=", ano)
  
  resp <- GET(url)
  if (status_code(resp) != 200) {
    warning(paste("Falha ao buscar ano", ano, "- código:", status_code(resp)))
    return(NULL)
  }
  
  conteudo <- content(resp, as = "text", encoding = "UTF-8")
  xml_data <- read_xml(conteudo)
  
  # 2. Encontrar todos os nós <indicacao>
  nos_indicacao <- xml_find_all(xml_data, ".//indicacao")
  
  # Se não houver indicações, retorna um dataframe vazio ou NULL
  if (length(nos_indicacao) == 0) return(data.frame())
  
  # 3. Extrair os dados
  df_indicacoes <- map_df(nos_indicacao, function(no) {
    
    # Extrair todos os atributos da tag <indicacao>
    dados <- as.list(xml_attrs(no))
    
    # Limpar tags HTML da ementa
    if (!is.null(dados$ementa)) {
      dados$ementa <- dados$ementa %>%
        read_html() %>%
        xml_text()
    }
    
    # Extrair e concatenar autores
    autores <- xml_find_all(no, ".//autor") %>%
      xml_attr("nome") %>%
      paste(collapse = " | ")
    
    dados$autores <- autores
    
    return(as.data.frame(dados, stringsAsFactors = FALSE))
  })
  
  # 4. Ajustar tipos de dados
  df_indicacoes <- df_indicacoes %>%
    mutate(
      ano = as.numeric(ano),
      numero = as.numeric(numero),
      dataPublicacao = dmy(dataPublicacao)
    )
  
  # RETORNO: Adicione esta linha abaixo
  return(df_indicacoes)
}




# 2. Buscar detalhes de um projeto

get_indicacao <- function(numero, ano) {
  url <- glue("https://dadosabertos.alepe.pe.gov.br/api/v1/proposicoes/indicacoes/?numero={numero}&ano={ano}")
  
  resp <- GET(url)
  if (status_code(resp) == 200) {
    conteudo <- content(resp, as = "text", encoding = "UTF-8")
    return(read_xml(conteudo))
  } else {
    warning(glue("Falha para {numero}/{ano}: código {status_code(resp)}"))
    return(NULL)
  }
}





# 3. Parse detalhado de projeto (CORRIGIDO COM CHAVES)

parse_indicacao <- function(resp) {
  
  # Lê o conteúdo XML da resposta
  xml <- resp
  
  # Atributos do nó principal (<indicacao>)
  atributos <- xml_attrs(xml) |> as.list() |> as_tibble()
  
  # Captura as chaves para propagar
  chave_numero <- atributos$numero
  chave_ano <- atributos$ano
  
  # Se não tiver número/ano, aborta ou avisa (segurança)
  if(is.null(chave_numero) || is.null(chave_ano)) {
    warning("Indicação sem Número ou Ano nos atributos.")
    return(NULL)
  }
  
  # Campos simples (tags únicas)
  campos <- tibble(
    materia = xml_text(xml_find_first(xml, ".//materia")),
    justificativa = xml_text(xml_find_first(xml, ".//justificativa")),
    dataPublicacao = xml_text(xml_find_first(xml, ".//dataPublicacao")),
    numeroDpl = xml_text(xml_find_first(xml, ".//numeroDpl")),
    lotacaoAtual = xml_text(xml_find_first(xml, ".//lotacaoAtual")),
    dataPrimeiraInsercaoOrdemDoDia = xml_text(xml_find_first(xml, ".//dataPrimeiraInsercaoOrdemDoDia"))
  ) |> mutate(numero = chave_numero, ano = chave_ano)
  
  # Seção de datas
  datas <- xml_find_all(xml, ".//datas/data") |>
    map_df(~tibble(
      tipo = xml_attr(.x, "tipo"),
      valor = xml_text(xml_find_first(.x, ".//valor"))
    )) |> mutate(numero = chave_numero, ano = chave_ano)
  
  # Histórico (eventos)
  historico <- xml_find_all(xml, ".//historico/evento") |>
    map_df(~tibble(
      data = xml_attr(.x, "data"),
      acao = xml_text(xml_find_first(.x, ".//acao"))
    )) |> mutate(numero = chave_numero, ano = chave_ano)
  
  # Destinatários
  destinatarios <- xml_find_all(xml, ".//destinatarios/destinatario") |>
    map_df(~tibble(
      nome = xml_text(xml_find_first(.x, ".//nome")),
      cargo = xml_text(xml_find_first(.x, ".//cargo"))
    )) |> mutate(numero = chave_numero, ano = chave_ano)
  
  # Retorna lista estruturada
  list(
    atributos = atributos,
    campos = campos,
    datas = datas,
    historico = historico,
    destinatarios = destinatarios
  )
}

# 4. Pipeline Principal

#processar_indicacao_duckdb <- function(ano, db_path = "dadosabertos_alepe_i_2026.duckdb") {
inserir_indicacao_duckdb <- function(parsed, con) {
  
  message("Buscando lista de indicações para ", ano, "...")
  indicacoes_df <- get_lista_indicacoes(ano)
  
  if (is.null(indicacoes_df) || nrow(indicacoes_df) == 0) {
    warning(paste("Nenhuma indicação encontrada para o ano", ano))
    return(NULL)
  }
  
  if (!dbExistsTable(con, "indicacoes_principal")) {
    dbWriteTable(con, "indicacoes_principal", indicacoes_df, overwrite = TRUE)
  } else {
    dbWriteTable(con, "indicacoes_principal", indicacoes_df, append = TRUE)
  }
  
  total <- nrow(indicacoes_df)
  message("Encontradas ", total, " indicações. Iniciando processamento...")
  
  for (i in seq_len(total)) {
    numero <- indicacoes_df$numero[i]
    ano_projeto <- indicacoes_df$ano[i]
    
    # Progresso
    if(i %% 10 == 0) message(sprintf("Processando %d/%d: Indicação %s/%s", i, total, numero, ano_projeto))
    
    xml <- get_indicacao(numero, ano_projeto)
    if (is.null(xml)) next
    
    parsed <- parse_indicacao(xml)
    if (is.null(parsed)) next
    
    tabelas <- list(
      indicacoes_atributos = parsed$atributos,
      indicacoes_campos = parsed$campos,
      indicacoes_datas = parsed$datas,
      indicacoes_historico = parsed$historico,
      indicacoes_destinatarios = parsed$destinatarios
    )
    
    for (nome in names(tabelas)) {
      df <- tabelas[[nome]]
      if (nrow(df) == 0) next
      
      # Garante que numero e ano são character para consistência
      if("numero" %in% names(df)) df$numero <- as.character(df$numero)
      if("ano" %in% names(df)) df$ano <- as.character(df$ano)
      
      if (!dbExistsTable(con, nome)) {
        dbWriteTable(con, nome, df, overwrite = TRUE)
      } else {
        dbWriteTable(con, nome, df, append = TRUE)
      }
    }
  }
  message("✔ Processamento de ", ano, " concluído!")
}



# Projetos ----------------------------------------------------------------

# 1. Buscar lista de projetos por ano

get_lista_projetos <- function(ano) {
  url <- paste0("https://dadosabertos.alepe.pe.gov.br/api/v1/proposicoes/projetos/?ano=", ano)

  resp <- GET(url)
  if (status_code(resp) != 200) {
    warning(paste("Falha ao buscar ano", ano, "- código:", status_code(resp)))
    return(NULL)
  }

  conteudo <- content(resp, as = "text", encoding = "UTF-8")
  xml_file <- read_xml(conteudo)

  projetos_nodes <- xml_find_all(xml_file, "//projeto")

  map_df(projetos_nodes, function(node) {
    tibble(
      numero      = xml_attr(node, "numero"),
      ano         = xml_attr(node, "ano"),
      legislatura = xml_attr(node, "legislatura"),
      subtipo     = xml_attr(node, "subtipo"),
      tipo        = xml_attr(node, "tipo")
    )
  })
}


# 2. Buscar detalhes de um projeto

get_projeto <- function(numero, ano) {
  url <- glue("https://dadosabertos.alepe.pe.gov.br/api/v1/proposicoes/projetos/?numero={numero}&ano={ano}")

  resp <- GET(url)
  if (status_code(resp) == 200) {
    conteudo <- content(resp, as = "text", encoding = "UTF-8")
    return(read_xml(conteudo))
  } else {
    warning(glue("Falha para {numero}/{ano}: código {status_code(resp)}"))
    return(NULL)
  }
}


# 3. Parse detalhado de projeto

parse_projeto <- function(xml, numero, ano) {
  if (is.null(xml)) return(NULL)
  node <- xml_find_first(xml, "//projeto")

  principal <- tibble(
    ano         = xml_attr(node, "ano"),
    legislatura = xml_attr(node, "legislatura"),
    numero      = xml_attr(node, "numero"),
    subtipo     = xml_attr(node, "subtipo"),
    tipo        = xml_attr(node, "tipo"),
    ementa      = xml_text(xml_find_first(node, ".//ementa")),
    materia     = xml_text(xml_find_first(node, ".//materia")),
    justificativa = xml_text(xml_find_first(node, ".//justificativa")),
    regimeTramitacao = xml_text(xml_find_first(node, ".//regimeTramitacao")),
    impactoOrcamentario = xml_text(xml_find_first(node, ".//impactoOrcamentario")),
    resultadoFinal = xml_text(xml_find_first(node, ".//resultadoFinal"))
  )

  autores <- xml_find_all(node, ".//autores/autor") %>%
    map_df(~tibble(ano=ano, numero=numero,
                   nome=xml_attr(.x, "nome"),
                   tipo=xml_attr(.x, "tipo")))

  datas <- xml_find_all(node, ".//datas/data") %>%
    map_df(~tibble(ano=ano, numero=numero,
                   tipo=xml_attr(.x, "tipo"),
                   valor=dmy(xml_text(.x))))

  historicos <- xml_find_all(node, ".//historico/evento") %>%
    map_df(~tibble(ano=ano, numero=numero,
                   data=dmy(xml_attr(.x, "data")),
                   acao=xml_text(xml_find_first(.x, ".//acao"))))

  distribuicoes <- xml_find_all(node, ".//distribuicao/distribuido") %>%
    map_df(~tibble(ano=ano, numero=numero,
                   comissao=xml_attr(.x, "comissao"),
                   data=dmy(xml_attr(.x, "data"))))

  pareceres <- xml_find_all(node, ".//pareceres/parecer") %>%
    map_df(~tibble(ano=ano, numero=numero,
                   comissao=xml_attr(.x, "comissao"),
                   numeroParecer=xml_attr(.x, "numero"),
                   anoParecer=xml_attr(.x, "ano"),
                   data=dmy(xml_text(xml_find_first(.x, ".//data"))),
                   tipo=xml_text(xml_find_first(.x, ".//tipo")),
                   relatorio=xml_text(xml_find_first(.x, ".//relatorio")),
                   conclusao=xml_text(xml_find_first(.x, ".//conclusao"))))

  resultados <- xml_find_all(node, ".//historicoResultado/discussao") %>%
    map_df(~tibble(ano=ano, numero=numero,
                   data=dmy(xml_attr(.x, "data")),
                   resultado=xml_text(xml_find_first(.x, ".//resultado"))))

  list(
    principal=principal,
    autores=autores,
    datas=datas,
    historicos=historicos,
    distribuicoes=distribuicoes,
    pareceres=pareceres,
    resultados=resultados
  )}

# 2. Função para inserir dados de um projeto no banco

inserir_projeto_duckdb <- function(parsed, con) {

  projetos_df <- get_lista_projetos(ano)
  if (is.null(projetos_df) || nrow(projetos_df) == 0) {
    warning(paste("Nenhum projeto encontrado para o ano", ano))
    return(NULL)
  }

  for (i in seq_len(nrow(projetos_df))) {

    numero <- projetos_df$numero[i]
    ano_projeto <- projetos_df$ano[i]
    message("🔎 Processando projeto ", numero, "/", ano_projeto)
    xml <- get_projeto(numero, ano_projeto)
    parsed <- parse_projeto(xml, numero, ano_projeto)
    if (is.null(parsed)) return(NULL)
    tabelas <- list(
      projetos_principais    = parsed$principal,
      projetos_autores       = parsed$autores,
      projetos_datas         = parsed$datas,
      projetos_historicos    = parsed$historicos,
      projetos_distribuicoes = parsed$distribuicoes,
      projetos_pareceres     = parsed$pareceres,
      projetos_resultados    = parsed$resultados
    )

    for (nome in names(tabelas)) {
      df <- tabelas[[nome]]
      if (nrow(df) == 0) next

      if (!dbExistsTable(con, nome)) {
        # cria tabela na primeira vez
        dbWriteTable(con, nome, df, overwrite = TRUE)
      } else {
        # insere nas próximas vezes
        dbWriteTable(con, nome, df, append = TRUE)
      }
    }
  }

  dbDisconnect(con, shutdown = TRUE)
  message("✔ Projetos de ", ano, " inseridos no banco DuckDB")
}






# Requerimentos -----------------------------------------------------------


#  1. Buscar lista de indicacoes por ano

get_lista_requerimentos <- function(ano) {
  url <- paste0("https://dadosabertos.alepe.pe.gov.br/api/v1/proposicoes/requerimentos/?ano=", ano)
  resp <- GET(url)
  conteudo <- content(resp, as = "text", encoding = "UTF-8")
  xml_file <- read_xml(conteudo)
  requerimentos_nodes <- xml_find_all(xml_file, "//requerimento")

  purrr::map_dfr(requerimentos_nodes, function(node) {
    autores <- xml_find_all(node, ".//autores/autor")

    tibble(
      docid = xml_attr(node, "docid"),
      numero = xml_attr(node, "numero"),
      ano = xml_attr(node, "ano"),
      tipo = xml_attr(node, "tipo"),
      subtipo = xml_attr(node, "subtipo"),
      ementa = xml_attr(node, "ementa"),
      dataPublicacao = xml_attr(node, "dataPublicacao"),
      nome = paste(xml_attr(autores, "nome"), collapse = " | "),
      cargo = paste(xml_attr(autores, "tipo"), collapse = " | ")
    )
  })
}


# 2. Buscar detalhes de um projeto

get_requerimento <- function(numero, ano) {
  url <- glue("https://dadosabertos.alepe.pe.gov.br/api/v1/proposicoes/requerimentos/?numero={numero}&ano={ano}")
  resp <- GET(url)
  conteudo <- content(resp, as = "text", encoding = "UTF-8")
  xml_file <- read_xml(conteudo)
  req_node <- xml_file
  rm(xml_file)
  # Extrai informações em formato de tibble
  tibble(
    ano = xml_attr(req_node, "ano"),
    legislatura = xml_attr(req_node, "legislatura"),
    numero = xml_attr(req_node, "numero"),
    tipo = xml_attr(req_node, "tipo"),
    materia = xml_text(xml_find_first(req_node, ".//materia")),
    justificativa = xml_text(xml_find_first(req_node, ".//justificativa")),
    data_publicacao = xml_text(xml_find_first(req_node, ".//datas/data[@tipo='publicacao']/valor")),
    lotacao_atual = xml_text(xml_find_first(req_node, ".//lotacaoAtual")),
    # Histórico concatenado
    historico = paste(
      xml_text(xml_find_all(req_node, ".//historico/evento/acao")),
      collapse = " | "
    )
  )
}




# Requisição dos requerimentos para o ano todo
inserir_requerimentos_duckdb <- function(con) {
  requerimentos_df <- get_lista_requerimentos(ano)
  requerimentos_df$ementa <- requerimentos_df$ementa |>
    purrr::map_chr(~ xml2::xml_text(xml2::read_html(.x))) |>
    stringi::stri_enc_toutf8() |> stringr::str_squish()
  
  # Selecionando as colunas de interesse para completar a base posteriormente.
  ementa_df <- requerimentos_df |> select(numero,subtipo, nome, ementa)
  
  # Criando a lista de requerimentos para trazer os detalhes de cada um deles.
  lista_req <- requerimentos_df$numero |> unique()
  df <- tibble(
    ano = character(),
    legislatura = character(),
    numero = character(),
    tipo = character(),
    materia = character(),
    justificativa = character(),
    data_publicacao = character(),
    lotacao_atual = character(),
    historico = character()
  )
  # Looping para ler os detalhes de cada um dos requerimentos
  for (i in seq_along(lista_req)) {
    
    numero <- requerimentos_df$numero[i]
    ano_projeto <- requerimentos_df$ano[i]
    message("🔎 Processando requerimento ", numero, "/", ano_projeto)
    xml <- get_requerimento(numero, ano_projeto)
    df <- rbind(df, xml)
  }
  #  df <- left_join(df,ementa_df)
  
  # 3. Conectar ao DuckDB e salvar os dados ---------------------------
  
  if (!dbExistsTable(con, "requerimentos_detalhado")) {
    # cria tabela na primeira vez
    dbWriteTable(con, "requerimentos_detalhado", df, overwrite = TRUE)
  } else {
    # insere nas próximas vezes
    dbWriteTable(con, "requerimentos_detalhado", df, append = TRUE)
  }
  
  if (!dbExistsTable(con, "requerimentos_principal")) {
    # cria tabela na primeira vez
    dbWriteTable(con, "requerimentos_principal", requerimentos_df, overwrite = TRUE)
  } else {
    # insere nas próximas vezes
    dbWriteTable(con, "requerimentos_principal", requerimentos_df, append = TRUE)
  }
  
  dbDisconnect(con, shutdown = TRUE)
  message("✔ Requerimentos de ", ano, " inseridos no banco DuckDB")
}




# Resumir -----------------------------------------------------------------

# 1. Configurações do Ollama
# Certifique-se de que o Ollama está rodando e você já deu 'ollama run mistral' (ou similar)
OLLAMA_URL <- "http://localhost:11434/api/generate"
MODELO_LOCAL <- "mistral" # Você pode usar mistral, llama3, qwen2, etc.
## Lista temas a classificar
temas <- c(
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
temas <- tolower(temas)
temas_collapse <- glue::glue_collapse(temas, sep = " | ")




# Função adaptada para Ollama
resumir_classificar_ollama <- function(texto) {
  

  
  prompt <- glue::glue("Leia o texto a seguir: {texto}
  
Apresente em um parágrafo, precedido pela expressão 'Resumo: ', um resumo do texto com no máximo 200 caracteres. 
Em outro parágrafo precedido pela expressão 'Temas: ' apresente apenas os nomes de dois dos temas a seguir que possuem alto grau de pertencimento, separados por |:
{temas_collapse}")  
  
  # O Ollama usa uma estrutura de JSON mais simples que o Gemini
  body_list <- list(
    model = MODELO_LOCAL,
    prompt = prompt,
    stream = FALSE, # Importante: FALSE para receber a resposta completa de uma vez
    options = list(
      temperature = 0.5
    )
  )
  
  tryCatch({
    response <- request(OLLAMA_URL) %>% 
      req_body_json(body_list) %>%
      req_method("POST") %>%
      req_perform()
    
    response_data <- resp_body_json(response)
    return(response_data$response) # O texto gerado fica no campo 'response'
    
  }, error = function(e) {
    message("Erro na requisição: ", e$message)
    return(NA_character_)
  })
}


processar_resumo <- function(modelo, df) {
  message("ATENÇÃO! ertifique-se de que o Ollama está rodando com o modelo desejado
          'ollama run llama3' (ou similar)")
  
  # --- Configurações Iniciais ---
  # 1. Configurações do Ollama
  # Certifique-se de que o Ollama está rodando e você já deu 'ollama run mistral' (ou similar)
  OLLAMA_URL <- "http://localhost:11434/api/generate"
  MODELO_LOCAL <<- modelo # Você pode usar mistral, llama3, qwen2, etc.
  ARQUIVO_BACKUP <<- "data/temp/df_processado_checkpoint.rds"
  df <- df |> select(proposicao, materia)
  n_total <- nrow(df)
  
  # Se o arquivo já existir, carregamos para continuar de onde parou
  if (file.exists(ARQUIVO_BACKUP)) {
    df_processado <- readRDS(ARQUIVO_BACKUP)
    inicio <- nrow(df_processado) + 1
    message("Retomando do registro: ", inicio)
  } else {
    # Criamos um dataframe vazio com a estrutura desejada
    df_processado <- data.frame()
    inicio <- 1
  }
  
  # --- Loop de Processamento ---
  if (inicio <= n_total) {
    for (i in inicio:n_total) {
      
      # Mensagem de progresso no console
      cat(glue::glue("\rProcessando linha {i} de {n_total} ({(i/n_total*100) %>% round(1)}%)..."))
      
      # Executa a função na linha atual
      materia_atual <- df$materia[i]
      resultado <- resumir_classificar_ollama(materia_atual)
      
      # Cria a linha processada
      nova_linha <- df[i, ] %>%
        mutate(resultado_llm = resultado)
      
      # Acumula no dataframe final
      df_processado <- bind_rows(df_processado, nova_linha)
      
      # SALVAMENTO PERSISTENTE: Salva a cada iteração (ou a cada X iterações)
      # Isso garante que você não perca nada se interromper
      saveRDS(df_processado, ARQUIVO_BACKUP)
    }
    cat("\nProcessamento concluído!\n")
  } else {
    message("Todos os registros já foram processados.")
  }
}

