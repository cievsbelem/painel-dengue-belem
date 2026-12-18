# Painel Epidemiológico da Dengue — Belém / SESMA / CIEVS

Site público: **https://cievsbelem.github.io/painel-dengue-belem/**

O painel tem duas partes:

| Parte | Arquivos | Para quem |
|---|---|---|
| **Site público** (GitHub Pages) | `index.html`, `app.js`, `dados_dengue_publico.json`, `bairros_belem.geojson` | População, gestores, imprensa. Só números agregados. |
| **Painel Shiny interno** | `dengue.R`, `app.R` | Equipe técnica, no computador do CIEVS. Usa a base individual, que nunca sai da máquina. |

---

## Atualização semanal (passo a passo)

1. No SINAN Online, exporte o DBF de dengue **do ano inteiro** (ex.: `DENGON2026.dbf`).
2. Copie o arquivo para a pasta `dados/`. Pode deixar os arquivos antigos lá: para cada ano de notificação, vale o arquivo mais recente.
3. Dê dois cliques em **`ATUALIZAR_PAINEL.bat`**. Ele:
   - sincroniza a pasta com o GitHub;
   - lê os DBF, descarta nome, endereço, telefone e CNS, e atualiza a base por ano em `dados/base/`;
   - recalcula os indicadores e grava `dados_dengue_publico.json` e `relatorio_atualizacao.md`;
   - abre o relatório para revisão e **pergunta antes de publicar** no site.
4. Confira o relatório. Se estiver tudo certo, responda **S** e o site atualiza em 1 a 2 minutos.

Sem o atalho: `Rscript atualizar_painel.R` (depois `git add`, `commit` e `push`).

**Trava de segurança:** se o arquivo novo de um ano tiver menos de 90% dos registros que a base já tinha, o script para sem alterar nada (parece arquivo parcial). Para forçar: `Rscript atualizar_painel.R --forcar`.

**No início de cada ano:** nada a mudar no código. O ano vigente é detectado pelos dados. Só inclua a população do novo ano em `config/populacao_belem.csv`.

---

## Regras de cálculo (padrão Ministério da Saúde)

- **População considerada:** apenas **residentes em Belém** (`ID_MN_RESI = 150140`). Notificações de outros municípios ficam fora dos indicadores; o site informa quantas foram.
- **Tempo:** ano e semana epidemiológica de **início dos sintomas** (`SEM_PRI`). Quando ausente ou implausível, usa a semana de notificação.
- **Casos prováveis:** todos os notificados, exceto descartados (`CLASSI_FIN` 5; o 13, chikungunya, também sai).
- **Confirmados:** `CLASSI_FIN` 10 (dengue), 11 (dengue com sinais de alarme) e 12 (dengue grave).
- **Incidência:** casos prováveis ÷ população do ano × 100 mil.
- **Óbitos por dengue:** evolução 2 (óbito pelo agravo) em caso confirmado. Óbitos em investigação (evolução 4) aparecem à parte.
- **Letalidade:** óbitos por dengue ÷ casos prováveis × 100.
- **Canal endêmico:** casos prováveis de residentes por SE de início dos sintomas; anos de referência e multiplicador do desvio padrão em `config.R`.
- **Semanas em revisão:** as últimas 4 semanas ficam sombreadas (atraso de notificação).
- **Registro único:** número da notificação + município notificador + data de notificação.
- **Idade:** código SINAN decodificado (menores de 1 ano entram na faixa "<1").
- **Bairros:** só os 71 bairros oficiais (`bairros_belem.geojson`). Grafias variantes são corrigidas em `R/padronizacao.R` (`ALIAS_BAIRROS`).

---

## Estrutura

```text
ATUALIZAR_PAINEL.bat         Atalho da atualização semanal (Windows)
atualizar_painel.R           Fluxo oficial de atualização
config.R                     Parâmetros editáveis (município, canal endêmico, travas)
config/populacao_belem.csv   População por ano (ano;populacao;fonte)
R/padronizacao.R             Leitura e padronização do SINAN
R/indicadores.R              Cálculo dos indicadores do site
migrar_historico.R           Migração única da série 2015–2025 (já executada)
index.html, app.js           Site público
dados_dengue_publico.json    Dados agregados do site (gerado automaticamente)
relatorio_atualizacao.md     Resumo e alertas da última atualização
dengue.R, app.R              Painel Shiny interno
dados/                       DBF do SINAN e base padronizada (BLOQUEADA no Git)
  base/ano_AAAA.rds          Base padronizada por ano de notificação, sem dados nominais
  backup/                    Cópias datadas da base do Shiny
```

Scripts antigos `atualizar_dados.R` e `exportar_dados_web.R` só redirecionam para `atualizar_painel.R`.
`atualizar_dados_2024_2026.R`, `atualizar_mapas_api.R`, `gerar_dados_exemplo.R` e `test_metricas_calor.R` não fazem parte do fluxo atual.

---

## LGPD

- `.gitignore` bloqueia `*.dbf`, `*.dbc`, a pasta `dados/` e `dados_historico_dengue.rds`.
- O atalho confere a lista de envio e cancela a publicação se encontrar microdados.
- O site publica apenas totais por ano, semana, faixa etária, raça/cor, bairro oficial e unidade notificadora.
- `deploy_shinyapps.R` não envia a base individual para o shinyapps.io e bloqueia a publicação se ela estiver na lista.

---

**Secretaria Municipal de Saúde de Belém (SESMA)** · Centro de Informações Estratégicas em Vigilância em Saúde (CIEVS)
