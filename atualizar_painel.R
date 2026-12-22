# ==============================================================================
# ATUALIZAÇÃO DO PAINEL DA DENGUE — BELÉM / SESMA / CIEVS
# ------------------------------------------------------------------------------
# Uso semanal:
#   1. Exporte do SINAN o DBF de dengue do ano (ex.: DENGON2026.dbf) e copie
#      para a pasta 'dados/'. Pode deixar os arquivos antigos lá: para cada ano
#      de notificação, o arquivo mais recente é o que vale.
#   2. Dê dois cliques em ATUALIZAR_PAINEL.bat (ou rode: Rscript atualizar_painel.R)
#
# O script:
#   - lê e padroniza os DBF (sem guardar nome, endereço, telefone ou CNS);
#   - substitui na base apenas os anos que vieram em arquivo novo;
#   - recalcula os indicadores e grava 'dados_dengue_publico.json' (site);
#   - grava 'dados_historico_dengue.rds' para o painel Shiny interno;
#   - grava 'relatorio_atualizacao.md' com o resumo e os alertas de qualidade.
# Opções: --forcar  (ignora a trava de queda de registros)
# ==============================================================================

options(warn = 1, encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
FORCAR <- "--forcar" %in% args

# Garante que roda a partir da pasta do projeto
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(f) == 1 && nzchar(f)) setwd(dirname(normalizePath(f)))
})

source("config.R", encoding = "UTF-8")
source(file.path("R", "padronizacao.R"), encoding = "UTF-8")
source(file.path("R", "indicadores.R"), encoding = "UTF-8")

cat("==============================================================\n")
cat(" PAINEL DA DENGUE - BELEM | Atualizacao dos dados\n")
cat("==============================================================\n\n")

dir.create(CONFIG$pasta_base, showWarnings = FALSE, recursive = TRUE)
alertas <- character(0)
alertar <- function(msg) { alertas <<- c(alertas, msg); cat("  [ALERTA] ", msg, "\n", sep = "") }

bairros_oficiais <- carregar_bairros_oficiais("bairros_belem.geojson")
pop_tab <- read.csv2(CONFIG$arquivo_populacao, stringsAsFactors = FALSE, encoding = "UTF-8")

dic_cnes <- character(0)
if (file.exists("estabelecimentos_pa.rds")) {
  e <- readRDS("estabelecimentos_pa.rds")
  e <- e[order(-e$ano), ]; e <- e[!duplicated(e$cnes), ]
  dic_cnes <- setNames(e$nome, e$cnes)
}

# ------------------------------------------------------------------------------
# 0. Primeira execução: migra a série histórica da base antiga (2015–2025)
#    O arquivo legado de 21/11/2026 é a última versão com todos os registros.
# ------------------------------------------------------------------------------
if (length(list.files(CONFIG$pasta_base, pattern = "^ano_[0-9]{4}\\.rds$")) == 0) {
  legado <- c("dados_historico_dengue.rds.bak", file.path("dados", "backup", "legado_historico_20261121.rds"))
  legado <- legado[file.exists(legado)][1]
  if (is.na(legado)) stop("Base por ano vazia e nenhum arquivo legado encontrado para migrar a serie historica.")
  cat("[0/4] Primeira execucao: migrando a serie historica de '", legado, "'...\n", sep = "")
  dir.create(file.path("dados", "backup"), showWarnings = FALSE, recursive = TRUE)
  invisible(file.copy(legado, file.path("dados", "backup", "legado_historico_20261121.rds"), overwrite = FALSE))
  migrar_legado(legado, bairros_oficiais, CONFIG$pasta_base, CONFIG$cod_municipio)
  cat("\n")
}

# ------------------------------------------------------------------------------
# 1. Arquivos do SINAN: o mais recente de cada ano de notificação
# ------------------------------------------------------------------------------
cat("[1/4] Lendo arquivos do SINAN em '", CONFIG$pasta_dbf, "/'...\n", sep = "")
arqs <- list.files(CONFIG$pasta_dbf, pattern = "\\.(dbf|dbc)$", ignore.case = TRUE, full.names = TRUE)
if (length(arqs) == 0) stop("Nenhum arquivo .dbf/.dbc encontrado na pasta '", CONFIG$pasta_dbf, "'.")

lidos <- list()
for (a in arqs) {
  df <- tryCatch(ler_sinan(a), error = function(e) { alertar(paste0("Falha ao ler ", basename(a), ": ", e$message)); NULL })
  if (is.null(df) || nrow(df) == 0) next
  if (!all(c("NU_NOTIFIC", "DT_NOTIFIC", "SEM_NOT", "CLASSI_FIN", "ID_MN_RESI") %in% names(df))) {
    alertar(paste0(basename(a), " nao parece ser um DBF de dengue do SINAN (faltam colunas). Ignorado."))
    next
  }
  anos_arq <- as.integer(names(sort(table(df$NU_ANO), decreasing = TRUE)))[1]
  lidos[[a]] <- list(df = df, ano = anos_arq, mtime = file.mtime(a), arquivo = basename(a))
}
if (length(lidos) == 0) stop("Nenhum arquivo valido do SINAN foi lido.")

info <- do.call(rbind, lapply(lidos, function(x) data.frame(arquivo = x$arquivo, ano = x$ano, mtime = x$mtime)))
info <- info[order(info$ano, -as.numeric(info$mtime)), ]
escolhidos <- info[!duplicated(info$ano), ]
for (i in seq_len(nrow(info))) {
  usado <- info$arquivo[i] %in% escolhidos$arquivo
  cat(sprintf("  %-32s ano %d  %s  %s\n", info$arquivo[i], info$ano[i],
              format(info$mtime[i], "%d/%m/%Y %H:%M"), if (usado) "<- USADO" else "(substituido por arquivo mais novo)"))
}

# ------------------------------------------------------------------------------
# 2. Padroniza e substitui os anos na base
# ------------------------------------------------------------------------------
cat("\n[2/4] Padronizando e atualizando a base por ano...\n")
resumo_anos <- list()
for (i in seq_len(nrow(escolhidos))) {
  x <- lidos[[which(sapply(lidos, `[[`, "arquivo") == escolhidos$arquivo[i])]]
  d <- padronizar_sinan(x$df, bairros_oficiais, dic_cnes, CONFIG$cod_municipio, origem = x$arquivo)
  d <- d[d$nu_ano == x$ano | is.na(d$nu_ano), ]

  n_bruto <- nrow(d)
  dup <- duplicated(d$chave)
  if (any(dup)) alertar(sprintf("%s: %d registro(s) repetido(s) (mesma notificacao) removido(s).", x$arquivo, sum(dup)))
  d <- d[!dup, ]

  sem_dt <- sum(is.na(d$dt_notific)); if (sem_dt > 0) alertar(sprintf("%s: %d registro(s) sem data de notificacao.", x$arquivo, sem_dt))
  sem_se <- sum(is.na(d$ano_ref));    if (sem_se > 0) alertar(sprintf("%s: %d registro(s) sem semana epidemiologica valida (fora dos indicadores).", x$arquivo, sem_se))
  futuras <- sum(d$dt_notific > Sys.Date(), na.rm = TRUE); if (futuras > 0) alertar(sprintf("%s: %d data(s) de notificacao no futuro.", x$arquivo, futuras))

  caminho <- file.path(CONFIG$pasta_base, sprintf("ano_%d.rds", x$ano))
  if (file.exists(caminho)) {
    antigo <- readRDS(caminho)
    if (nrow(d) < CONFIG$limite_queda_registros * nrow(antigo) && !FORCAR) {
      stop(sprintf(paste0("O arquivo %s tem %d registros, mas a base de %d ja tinha %d. ",
                          "Parece um arquivo parcial. Nada foi alterado. ",
                          "Se tiver certeza, rode novamente com --forcar."),
                   x$arquivo, nrow(d), x$ano, nrow(antigo)))
    }
    invisible(file.copy(caminho, sub("\\.rds$", ".anterior.rds", caminho), overwrite = TRUE))
  }
  saveRDS(d, caminho)
  res <- d[d$residente, ]
  pct_bairro <- if (nrow(res)) round(100 * mean(!is.na(res$bairro)), 1) else NA
  if (!is.na(pct_bairro) && pct_bairro < 90) alertar(sprintf("%s: so %.1f%% dos residentes com bairro reconhecido.", x$arquivo, pct_bairro))
  cat(sprintf("  Ano %d: %d registros (%d residentes, %d nao residentes); bairro reconhecido em %.1f%% dos residentes; SE notif. ate %s\n",
              x$ano, nrow(d), nrow(res), nrow(d) - nrow(res), pct_bairro,
              max(d$ano_not * 100 + d$se_not, na.rm = TRUE)))
  resumo_anos[[as.character(x$ano)]] <- list(arquivo = x$arquivo, registros = nrow(d), brutos = n_bruto,
                                             residentes = nrow(res), pct_bairro = pct_bairro)
}

# ------------------------------------------------------------------------------
# 3. Consolida e calcula indicadores
# ------------------------------------------------------------------------------
cat("\n[3/4] Calculando indicadores...\n")
partes <- list.files(CONFIG$pasta_base, pattern = "^ano_[0-9]{4}\\.rds$", full.names = TRUE)
base <- do.call(rbind, lapply(partes, readRDS))
data_extracao <- max(base$dt_notific[base$nu_ano == max(base$nu_ano, na.rm = TRUE)], na.rm = TRUE)

distritos <- carregar_distritos("distritos_belem.geojson")
notif_estab <- if (file.exists("notificacoes_estabelecimentos.rds")) readRDS("notificacoes_estabelecimentos.rds") else NULL
ind <- gerar_indicadores(base, pop_tab, bairros_oficiais, CONFIG, data_extracao, distritos, notif_estab)
ano_vig <- ind$meta$ano_vigente
if (!any(pop_tab$ano == ano_vig)) alertar(sprintf("Populacao de %d nao cadastrada em %s.", ano_vig, CONFIG$arquivo_populacao))
if (grepl("provisorio", tolower(ind$meta$fonte_populacao %||% ""))) alertar("Populacao usada ainda e provisoria (Censo 2022). Atualize config/populacao_belem.csv com a estimativa oficial.")

writeLines(jsonlite::toJSON(ind, auto_unbox = TRUE, pretty = FALSE, na = "null", digits = NA),
           "dados_dengue_publico.json", useBytes = TRUE)

# Base para o painel Shiny interno (nunca vai para o GitHub)
# (cópia de segurança datada da versão anterior em dados/backup/, nunca sobrescrita)
if (file.exists("dados_historico_dengue.rds")) {
  dir.create(file.path("dados", "backup"), showWarnings = FALSE, recursive = TRUE)
  invisible(file.copy("dados_historico_dengue.rds",
                      file.path("dados", "backup", paste0("dados_historico_dengue_", format(Sys.time(), "%Y%m%d_%H%M"), ".rds"))))
}
saveRDS(para_formato_shiny(base), "dados_historico_dengue.rds")

# ------------------------------------------------------------------------------
# 4. Resumo e relatório
# ------------------------------------------------------------------------------
k <- ind$kpis[[as.character(ano_vig)]]
fmt <- function(x) format(x, big.mark = ".", decimal.mark = ",")
linhas <- c(
  "# Relatório de atualização do Painel da Dengue (Belém)",
  "",
  paste0("- **Gerado em:** ", ind$meta$data_atualizacao),
  paste0("- **Dados até:** SE ", ind$meta$max_semana_vigente, "/", ano_vig, " (última notificação em ", ind$meta$data_extracao, ")"),
  paste0("- **Arquivos usados:** ", paste(sprintf("%s (%d)", escolhidos$arquivo, escolhidos$ano), collapse = ", ")),
  "",
  paste0("## Ano ", ano_vig, " (residentes em Belém, por início dos sintomas)"),
  "",
  "| Indicador | Valor |", "|---|---|",
  paste0("| Notificados | ", fmt(k$notificados), " |"),
  paste0("| Casos prováveis | ", fmt(k$provaveis), " |"),
  paste0("| Incidência (por 100 mil hab.) | ", fmt(k$incidencia), " |"),
  paste0("| Confirmados | ", fmt(k$confirmados), " |"),
  paste0("| Dengue com sinais de alarme | ", fmt(k$sinais_alarme), " |"),
  paste0("| Dengue grave | ", fmt(k$grave), " |"),
  paste0("| Óbitos por dengue | ", fmt(k$obitos), " |"),
  paste0("| Óbitos em investigação | ", fmt(k$obitos_investigacao), " |"),
  paste0("| Letalidade (% dos prováveis) | ", fmt(k$letalidade), " |"),
  paste0("| Notificações de não residentes (fora dos indicadores) | ", fmt(k$nao_residentes), " |"),
  "",
  "## Qualidade dos dados",
  "",
  paste0("- Encerramento oportuno (até ", CONFIG$prazo_encerramento_dias, " dias): ", fmt(ind$qualidade$encerramento_oportuno), "%"),
  paste0("- Residentes sem bairro reconhecido: ", fmt(ind$qualidade$bairro_nao_mapeado), "%"),
  paste0("- Confirmados por critério laboratorial: ", fmt(ind$qualidade$confirmados_laboratorial), "%"),
  paste0("- Registros com sorotipo identificado: ", fmt(ind$qualidade$com_sorotipo)),
  "",
  "## Alertas",
  "",
  if (length(alertas)) paste0("- ", alertas) else "- Nenhum alerta.",
  "",
  "## Casos prováveis por ano",
  "",
  "| Ano | Notificados | Prováveis | Incidência | Óbitos |", "|---|---|---|---|---|",
  sapply(names(ind$kpis), function(a) { x <- ind$kpis[[a]]
    paste0("| ", a, " | ", fmt(x$notificados), " | ", fmt(x$provaveis), " | ", fmt(x$incidencia), " | ", fmt(x$obitos), " |") })
)
writeLines(linhas, "relatorio_atualizacao.md", useBytes = TRUE)

cat(sprintf("\n  %d - SE %d | Provaveis: %s | Incidencia: %s/100 mil | Confirmados: %s | Obitos: %s\n",
            ano_vig, ind$meta$max_semana_vigente, fmt(k$provaveis), fmt(k$incidencia), fmt(k$confirmados), fmt(k$obitos)))
cat(sprintf("  Alertas: %d (veja relatorio_atualizacao.md)\n", length(alertas)))
cat("\n[4/4] Arquivos gravados: dados_dengue_publico.json, dados_historico_dengue.rds, relatorio_atualizacao.md\n")
cat("==============================================================\n")
cat(" ATUALIZACAO CONCLUIDA\n")
cat("==============================================================\n")
