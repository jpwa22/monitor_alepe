# Manutenção e Decisões do Projeto

## Diretriz principal

O repositório foi reorganizado para privilegiar atualização incremental com preservação do histórico já enriquecido por LLM.

## Por que o fluxo mudou

O `app.R` deixou de ser o produto final e foi removido. O foco agora é publicar um HTML estático do relatório semanal.

Isso permite:

- operação mais simples;
- menor custo de hospedagem;
- menos dependências de interface;
- atualização mais previsível.

## Decisões importantes

### Base consolidada única

`data/alepe.rds` é a base oficial. O projeto não depende mais de um arquivo histórico externo como `alepe_2025.RDS`.

### Chave única por proposição

A consolidação passou a usar `id_proposicao`, derivado de tipo, ano e número.

### Reaproveitamento de resumo

O resumo anterior é reaproveitado quando o `hash_texto` não muda.

### Escrita atômica

A gravação da base consolidada usa arquivo temporário e rename para reduzir risco de corrupção em interrupções.

### Backups automáticos

Toda atualização cria backup antes de alterar a base principal.

## O que observar em futuras mudanças

- Compatibilidade do `ellmer` com novas versões da API Gemini.
- Disponibilidade do modelo local do Ollama.
- Mudanças no schema da API da ALEPE.
- Crescimento do tempo de processamento do Quarto conforme a base aumenta.

## Melhorias futuras recomendadas

- Adicionar `renv` para congelar dependências.
- Criar um `_quarto.yml`.
- Automatizar execução agendada.
- Gerar logs estruturados por execução.
- Criar testes para funções de normalização e migração da base legada.
