# Monitor ALEPE

Repositório de atualização incremental e publicação do relatório semanal do Monitor ALEPE.

## Objetivo

O produto principal do projeto é um relatório HTML estático. O fluxo antigo baseado em `app.R` foi mantido apenas como legado.

## Fluxo oficial

```bash
Rscript scripts/atualizar_relatorio.R 2026 llama3.2 10
```

Esse comando executa:

1. coleta incremental dos dados da ALEPE;
2. reaproveitamento de resumos antigos quando o texto não mudou;
3. enriquecimento apenas de pendências;
4. geração do texto executivo semanal;
5. renderização do relatório HTML.

## Arquivos principais

- [scripts/atualizar_relatorio.R](/scripts/atualizar_relatorio.R): orquestra o fluxo completo.
- [scripts/01_atualizar_dados.R](/scripts/01_atualizar_dados.R): atualização incremental da base.
- [scripts/02_enriquecer_resumos.R](/scripts/02_enriquecer_resumos.R): processamento de resumos pendentes.
- [scripts/03_gerar_relatorio_llm.R](/scripts/03_gerar_relatorio_llm.R): geração do texto executivo.
- [scripts/04_render_relatorio.R](/scripts/04_render_relatorio.R): renderização do Quarto.
- [relatorio_semanal/relatorio_semanal.qmd](/relatorio_semanal/relatorio_semanal.qmd): relatório fonte.
- [data/alepe.rds](/data/alepe.rds): base consolidada oficial.

## Documentação

- [docs/OPERACAO.md](/docs/OPERACAO.md): execução, rollback, validação e dependências.
- [docs/MANUTENCAO.md](/docs/MANUTENCAO.md): decisões do projeto, diretrizes e próximos passos.

## Saídas esperadas

- `data/alepe.rds`
- `relatorio_semanal/relatorio.txt`
- `relatorio_semanal/relatorio_semanal.html`

## Limpeza

O legado do Shiny e dos scripts antigos foi removido da operação principal. O repositório agora contém apenas o que é necessário para atualizar a base incremental e publicar o relatório HTML.
