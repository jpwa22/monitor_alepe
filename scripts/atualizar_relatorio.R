args <- commandArgs(trailingOnly = TRUE)
ano_arg <- if (length(args) >= 1) args[[1]] else format(Sys.Date(), "%Y")
modelo_arg <- if (length(args) >= 2) args[[2]] else "llama3.2"
janela_arg <- if (length(args) >= 3) args[[3]] else "10"

source("scripts/01_atualizar_dados.R", local = TRUE)
source("scripts/02_enriquecer_resumos.R", local = TRUE)
source("scripts/03_gerar_relatorio_llm.R", local = TRUE)
source("scripts/04_render_relatorio.R", local = TRUE)

atualizar_base_monitor(as.integer(ano_arg))
processar_resumos_pendentes(modelo_arg)
gerar_relatorio_executivo(as.integer(janela_arg))
renderizar_relatorio_monitor()
