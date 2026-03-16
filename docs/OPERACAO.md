# Operação do Monitor ALEPE

## Visão Geral

O fluxo oficial do repositório é incremental. A base consolidada é mantida em `data/alepe.rds` e nunca deve ser reconstruída do zero como rotina normal.

Produto final:

- `relatorio_semanal/relatorio_semanal.html`

## Etapas do fluxo

1. Coletar proposições novas ou alteradas do ano corrente.
2. Reaproveitar resumos antigos quando o texto não mudou.
3. Enriquecer apenas os registros pendentes.
4. Gerar o texto executivo semanal.
5. Renderizar o relatório Quarto em HTML.

## Comando principal

```bash
Rscript scripts/atualizar_relatorio.R 2026 llama3.2 10
```

Parâmetros:

- `2026`: ano consultado na API da ALEPE.
- `llama3.2`: modelo local do Ollama usado para resumir/classificar pendências.
- `10`: janela de dias usada para o relatório semanal.

## Execução por etapa

### 1. Atualização incremental da base

```bash
Rscript scripts/01_atualizar_dados.R 2026
```

Entrada:

- `data/alepe.rds`, se já existir.

Saídas:

- `data/alepe.rds`
- `data/backups/`
- `data/raw/`
- `data/final/alepe_base_consolidada.csv`

### 2. Enriquecimento de resumos

```bash
Rscript scripts/02_enriquecer_resumos.R llama3.2
```

Pré-requisito:

- Ollama local em execução com o modelo disponível.

Saídas:

- atualização incremental de `data/alepe.rds`
- checkpoints em `data/checkpoints/`

### 3. Texto executivo semanal

```bash
Rscript scripts/03_gerar_relatorio_llm.R 10
```

Pré-requisito:

- variável de ambiente `GEMINI_API_KEY_MONITOR_ALEPE`

Saídas:

- `relatorio_semanal/relatorio.txt`
- `data/final/relatorio_semanal.txt`
- `data/final/data_rel.csv`

### 4. Renderização HTML

```bash
Rscript scripts/04_render_relatorio.R
```

Saída:

- `relatorio_semanal/relatorio_semanal.html`

## Estrutura dos dados

Base canônica:

- `data/alepe.rds`

Campos principais esperados:

- `id_proposicao`
- `Tipo`
- `Ano`
- `Numero`
- `data`
- `autor`
- `texto`
- `resumo`
- `hash_texto`
- `status_resumo`

## Regras de segurança

- Sempre manter `data/alepe.rds` como fonte oficial.
- Nunca apagar backups automáticos sem revisão.
- Nunca sobrescrever a base manualmente sem confirmar que há cópia de segurança.
- Nunca reprocessar todos os resumos se apenas uma atualização semanal for necessária.

## Rollback

Se uma atualização falhar ou produzir resultado inconsistente:

1. Identifique o backup mais recente em `data/backups/`.
2. Restaure o arquivo para `data/alepe.rds`.
3. Reexecute a etapa necessária.

Exemplo em PowerShell:

```powershell
Copy-Item data\backups\alepe_YYYY-MM-DD.rds data\alepe.rds -Force
```

## Validação após atualização

Checklist mínimo:

- `data/alepe.rds` abre normalmente.
- `status_resumo` não deixou pendências inesperadas.
- `relatorio_semanal/relatorio.txt` foi atualizado.
- `relatorio_semanal/relatorio_semanal.html` foi gerado.
- O período exibido no relatório corresponde à janela esperada.

## Dependências operacionais

- R
- Quarto
- Ollama
- chave Gemini

## Escopo atual

O repositório foi limpo para conter apenas o fluxo incremental e os artefatos necessários ao relatório HTML.
