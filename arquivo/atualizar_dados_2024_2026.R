# ==============================================================================
# SCRIPT DE ATUALIZAÇÃO DOS DADOS DE 2024 E 2026 DO PAINEL DA DENGUE (SINAN)
# Belém / SESMA / CIEVS / CISC
# ==============================================================================

suppressPackageStartupMessages({
  library(foreign)
  library(dplyr)
  library(lubridate)
  library(sf)
})

cat("Iniciando processo de atualização dos dados 2024 e 2026...\n")

DIR_PAINEL <- "C:/Users/CISC/Desktop/Painel dengue"
ARQ_HIST   <- file.path(DIR_PAINEL, "dados_historico_dengue.rds")
ARQ_NOTIF  <- file.path(DIR_PAINEL, "notificacoes_estabelecimentos.rds")
ARQ_ESTAB  <- file.path(DIR_PAINEL, "estabelecimentos_pa.rds")
ARQ_MAPA   <- file.path(DIR_PAINEL, "mapa_bairros_belem.rds")

DBF_2024   <- file.path(DIR_PAINEL, "DENGON2628033_00-2024.dbf")
DBF_2026   <- file.path(DIR_PAINEL, "DENGON2855999_00-2026.dbf")

# 1. Backups de Segurança
cat("1. Criando backups dos arquivos originais...\n")
file.copy(ARQ_HIST, paste0(ARQ_HIST, ".bak"), overwrite = TRUE)
file.copy(ARQ_NOTIF, paste0(ARQ_NOTIF, ".bak"), overwrite = TRUE)
file.copy(ARQ_ESTAB, paste0(ARQ_ESTAB, ".bak"), overwrite = TRUE)

# 2. Carregar referências
df_hist             <- readRDS(ARQ_HIST)
MAPA_BELEM_SF       <- readRDS(ARQ_MAPA)
ESTABELECIMENTOS_PA <- readRDS(ARQ_ESTAB)

cat("Base histórica atual possui", nrow(df_hist), "registros.\n")
cat("Registros 2024 atuais:", sum(df_hist$ANO_NOTIF == 2024), "\n")
cat("Registros 2026 atuais:", sum(df_hist$ANO_NOTIF == 2026), "\n")

# 3. Enriquecer estabelecimentos com principais unidades notificadoras de Belém
novos_estab <- data.frame(
  cnes = c("7780966", "9046720", "2332809", "0904597", "3106225", "3472264", "5654335", "6996515", "4635612", "3240231", "9917322"),
  nome = c(
    "DEVS DEPARTAMENTO DE VIGILANCIA EM SAUDE SESMA",
    "HOSPITAL RIO MAR",
    "HOSPITAL PORTO DIAS",
    "HOSPITAL UNIMED PRIME",
    "HOSPITAL AMAZONIA",
    "HOSPITAL HSM (SAUDE DA MULHER)",
    "HOSPITAL LAYR MAIA",
    "INSTITUTO EVANDRO CHAGAS IEC",
    "HPSM DO BENGUI DR ROBERTO MACEDO",
    "HOSPITAL GUADALUPE",
    "HOSPITAL REGIONAL DR ABELARDO SANTOS"
  ),
  stringsAsFactors = FALSE
)

# Adicionar para anos recentes (2024, 2025, 2026)
for (ano_e in c(2024, 2025, 2026)) {
  for (i in seq_len(nrow(novos_estab))) {
    cod_i <- novos_estab$cnes[i]
    if (!any(ESTABELECIMENTOS_PA$ano == ano_e & ESTABELECIMENTOS_PA$cnes == cod_i)) {
      ESTABELECIMENTOS_PA <- bind_rows(
        ESTABELECIMENTOS_PA,
        data.frame(ano = as.integer(ano_e), cnes = cod_i, nome = novos_estab$nome[i], stringsAsFactors = FALSE)
      )
    }
  }
}
saveRDS(ESTABELECIMENTOS_PA, ARQ_ESTAB)
cat("Dicionário de estabelecimentos enriquecido e salvo (", nrow(ESTABELECIMENTOS_PA), "registros).\n")

# 4. Helpers de mapeamento de bairros e estabelecimentos
normalizar_texto <- function(s) {
  if (is.null(s)) return("")
  s <- toupper(as.character(s))
  s <- iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  s <- gsub("[^A-Z0-9 ]", "", s)
  trimws(s)
}

alias_bairros_belem <- c(
  "SAO BRAZ" = "SAO BRAS",
  "SÃO BRAZ" = "SAO BRAS",
  "VAL DE CANS" = "VALDECAES",
  "VAL DE CAES" = "VALDECAES",
  "VALDE CANS" = "VALDECAES",
  "VALDECANS" = "VALDECAES",
  "MONTESE" = "MONTESE TERRA FIRME",
  "TERRA FIRME" = "MONTESE TERRA FIRME",
  "TERRRA FIRME" = "MONTESE TERRA FIRME",
  "TERR FIRME" = "MONTESE TERRA FIRME",
  "TERRA FRIME" = "MONTESE TERRA FIRME",
  "CURIO UTINGA" = "CURIOUTINGA",
  "CURIO" = "CURIOUTINGA",
  "SACRAMETA" = "SACRAMENTA",
  "SACRAM" = "SACRAMENTA",
  "SAO JOAO DE OUTEIRO" = "SAO JOAO DO OUTEIRO",
  "S JOAO DE OUTEIRO" = "SAO JOAO DO OUTEIRO",
  "OUTEIRO" = "SAO JOAO DO OUTEIRO",
  "ITAITEUA OUTEIRO" = "ITAITEUA",
  "FAROL MOSQUEIRO" = "FAROL",
  "VILA MOSQUEIRO" = "VILA",
  "MARACUERA" = "MARACACUERA",
  "MARACACUERA ICOARACI" = "MARACACUERA",
  "PARACURI ICOARACI" = "PARACURI",
  "CAMPINA ICOARACI" = "CAMPINA DE ICOARACI",
  "CRUZEIRO ICOARACI" = "CRUZEIRO",
  "AGULHA ICOARACI" = "AGULHA",
  "PARQUE GUAJARA ICOARACI" = "PARQUE GUAJARA",
  "TENONE" = "TENONE",
  "PARQUE VERDE BELEM" = "PARQUE VERDE",
  "PRATINHA I" = "PRATINHA",
  "PRATINHA II" = "PRATINHA",
  "TAPANHA" = "TAPANA",
  "CABANAGEM BELEM" = "CABANAGEM",
  "CIDADE VELHA BELEM" = "CIDADE VELHA",
  "COMERCIO" = "CAMPINA",
  "CENTRO HISTORICO" = "CAMPINA",
  "SOUSA" = "SOUZA",
  "BENGUI II" = "BENGUI",
  "NOVO BENGUI" = "BENGUI",
  "NEWTON MIRANDA" = "BENGUI",
  "CONJ RES ALMIR GABRIEL" = "MARAMBAIA",
  "COQUEIRO VILA" = "COQUEIRO",
  "AGUAS NEGRAS ICOARACI" = "AGUAS NEGRAS",
  "PONTA GROSSA ICOARACI" = "PONTA GROSSA"
)

mapear_bairro_mapa <- function(vetor_bairros) {
  if (is.null(MAPA_BELEM_SF) || length(vetor_bairros) == 0) return(rep(NA_character_, length(vetor_bairros)))
  df_ref <- data.frame(
    oficial = MAPA_BELEM_SF$nm_bairro,
    key = normalizar_texto(MAPA_BELEM_SF$nm_bairro),
    stringsAsFactors = FALSE
  )
  key_in <- normalizar_texto(vetor_bairros)
  key_in_aliased <- ifelse(key_in %in% names(alias_bairros_belem), alias_bairros_belem[key_in], key_in)
  match_idx <- match(key_in_aliased, df_ref$key)
  ifelse(!is.na(match_idx), df_ref$oficial[match_idx], NA_character_)
}

obter_dicionario_estabelecimentos <- function(anos_sel = NULL) {
  if (is.null(ESTABELECIMENTOS_PA) || nrow(ESTABELECIMENTOS_PA) == 0) return(list())
  df_sub <- ESTABELECIMENTOS_PA
  if (!is.null(anos_sel) && length(anos_sel) > 0) {
    anos_num <- suppressWarnings(as.numeric(anos_sel))
    anos_num <- anos_num[!is.na(anos_num)]
    if (length(anos_num) > 0) {
      df_ano <- df_sub %>% filter(ano %in% anos_num)
      if (nrow(df_ano) > 0) df_sub <- df_ano
    }
  }
  df_cnes <- df_sub %>%
    arrange(desc(ano), nome) %>%
    distinct(cnes, .keep_all = TRUE)
  dic <- as.list(df_cnes$nome)
  names(dic) <- as.character(df_cnes$cnes)
  return(dic)
}

# 5. Função de processamento e padronização do DBF
process_dbf <- function(caminho_dbf, ano_alvo) {
  df_raw <- read.dbf(caminho_dbf, as.is = TRUE)
  names(df_raw) <- toupper(trimws(names(df_raw)))
  
  for (col in names(df_raw)) {
    if (is.character(df_raw[[col]])) {
      df_raw[[col]] <- trimws(iconv(df_raw[[col]], from = "latin1", to = "UTF-8", sub = ""))
    }
  }
  
  n <- nrow(df_raw)
  cat(paste0("  -> Lendo ", basename(caminho_dbf), ": ", n, " registros para o ano ", ano_alvo, "...\n"))
  
  dt_notif <- suppressWarnings(as.Date(as.character(df_raw[["DT_NOTIFIC"]])))
  dt_notif[is.na(dt_notif)] <- as.Date(paste0(ano_alvo, "-01-01"))
  
  ano_notif <- as.numeric(ano_alvo)
  
  sem_raw <- as.character(df_raw[["SEM_NOT"]])
  sem_epid <- suppressWarnings(as.numeric(substr(sem_raw, nchar(sem_raw)-1, nchar(sem_raw))))
  sem_epid[is.na(sem_epid)] <- epiweek(dt_notif[is.na(sem_epid)])
  sem_epid[sem_epid < 1 | sem_epid > 53] <- 1
  
  sem_notific_num <- suppressWarnings(as.numeric(sem_raw))
  sem_notific_num[is.na(sem_notific_num)] <- ano_notif * 100 + sem_epid[is.na(sem_notific_num)]
  
  dt_sint <- suppressWarnings(as.character(as.Date(as.character(df_raw[["DT_SIN_PRI"]]))))
  sem_pri_num <- suppressWarnings(as.numeric(as.character(df_raw[["SEM_PRI"]])))
  
  cs_sexo_raw <- as.character(df_raw[["CS_SEXO"]])
  cs_sexo_val <- ifelse(cs_sexo_raw %in% c("M", "F", "I"), cs_sexo_raw, "I")
  cs_sexo_label <- case_when(
    cs_sexo_val == "M" ~ "Masculino",
    cs_sexo_val == "F" ~ "Feminino",
    TRUE ~ "Ignorado"
  )
  sexo_short <- ifelse(cs_sexo_val %in% c("M", "F"), cs_sexo_val, "I")
  
  idade_raw <- suppressWarnings(as.numeric(as.character(df_raw[["NU_IDADE_N"]])))
  idade_anos <- case_when(
    is.na(idade_raw) ~ 0,
    idade_raw >= 4000 & idade_raw < 5000 ~ as.numeric(idade_raw - 4000),
    idade_raw >= 100 ~ as.numeric(idade_raw),
    TRUE ~ as.numeric(idade_raw)
  )
  
  cs_raca_raw <- trimws(as.character(df_raw[["CS_RACA"]]))
  cs_raca_val <- ifelse(cs_raca_raw %in% c("1","2","3","4","5","9"), cs_raca_raw, "9")
  cs_raca_label <- case_when(
    cs_raca_val == "1" ~ "Branca",
    cs_raca_val == "2" ~ "Preta",
    cs_raca_val == "3" ~ "Amarela",
    cs_raca_val == "4" ~ "Parda",
    cs_raca_val == "5" ~ "Indígena",
    TRUE ~ "Ignorado/Sem Info"
  )
  
  cd_mun_res <- trimws(as.character(df_raw[["ID_MN_RESI"]]))
  cd_mun_res[is.na(cd_mun_res) | cd_mun_res == ""] <- "150140"
  is_belem <- (cd_mun_res == "150140")
  
  cd_mun_not <- trimws(as.character(df_raw[["ID_MUNICIP"]]))
  cd_mun_not[is.na(cd_mun_not) | cd_mun_not == ""] <- "150140"
  
  nm_bairro <- toupper(trimws(as.character(df_raw[["NM_BAIRRO"]])))
  nm_bairro[is.na(nm_bairro) | nm_bairro == ""] <- "NÃO INFORMADO"
  nm_bairro_mapa <- mapear_bairro_mapa(nm_bairro)
  
  classi_raw <- trimws(as.character(df_raw[["CLASSI_FIN"]]))
  classi_val <- ifelse(classi_raw == "" | is.na(classi_raw), NA_character_, classi_raw)
  classi_label <- case_when(
    classi_val %in% c("10", "11", "12", "1", "Confirmado", "CONFIRMADO") ~ "Confirmado",
    classi_val %in% c("8", "Inconclusivo", "INCONCLUSIVO") ~ "Inconclusivo",
    classi_val %in% c("5", "2", "Descartado", "DESCARTADO") ~ "Descartado",
    TRUE ~ "Em Investigação/Suspeito"
  )
  
  crit_raw <- trimws(as.character(df_raw[["CRITERIO"]]))
  crit_diag <- ifelse(crit_raw == "" | is.na(crit_raw), NA_character_, crit_raw)
  crit_final <- case_when(
    crit_diag %in% c("1", "Laboratorial", "LABORATORIAL") ~ "Laboratorial",
    crit_diag %in% c("2", "Clínico-Epidemiológico", "CLINICO-EPIDEMIOLOGICO") ~ "Clínico-Epidemiológico",
    TRUE ~ "Em Investigação"
  )
  
  evo_raw <- trimws(as.character(df_raw[["EVOLUCAO"]]))
  evo_val <- ifelse(evo_raw == "" | is.na(evo_raw), NA_character_, evo_raw)
  evo_label <- case_when(
    evo_val %in% c("1", "Cura", "CURA") ~ "Cura",
    evo_val %in% c("2", "Óbito por dengue", "OBITO POR DENGUE") ~ "Óbito por dengue",
    evo_val %in% c("3", "Óbito por outras causas") ~ "Óbito por outras causas",
    TRUE ~ "Ignorado/Investigação"
  )
  
  soro_raw <- trimws(as.character(df_raw[["SOROTIPO"]]))
  soro_val <- case_when(
    soro_raw %in% c("1", "DENV 1", "DENV-1", "DENV1") ~ "DENV 1",
    soro_raw %in% c("2", "DENV 2", "DENV-2", "DENV2") ~ "DENV 2",
    soro_raw %in% c("3", "DENV 3", "DENV-3", "DENV3") ~ "DENV 3",
    soro_raw %in% c("4", "DENV 4", "DENV-4", "DENV4") ~ "DENV 4",
    TRUE ~ "Não Realizado/Sem Info"
  )
  
  id_unidade <- trimws(as.character(df_raw[["ID_UNIDADE"]]))
  dic_estab <- obter_dicionario_estabelecimentos(ano_notif)
  dic_vec <- unlist(dic_estab)
  unidade_trad <- unname(dic_vec[id_unidade])
  unidade_notif <- ifelse(!is.na(unidade_trad) & unidade_trad != "", unidade_trad, id_unidade)
  unidade_notif[is.na(unidade_notif) | unidade_notif == "" | unidade_notif == "0"] <- "NÃO INFORMADO"
  
  nu_notific <- trimws(as.character(df_raw[["NU_NOTIFIC"]]))
  hash_id <- sprintf("%064x", as.numeric(factor(paste(ano_notif, nu_notific, seq_len(n)))) )
  if (requireNamespace("openssl", quietly = TRUE)) {
    hash_id <- as.character(openssl::sha256(paste0("DENGUE_", ano_notif, "_", nu_notific, "_", seq_len(n))))
  }
  
  gestante <- trimws(as.character(df_raw[["CS_GESTANT"]]))
  gestante[is.na(gestante) | gestante == ""] <- "9"
  
  escolaridade <- trimws(as.character(df_raw[["CS_ESCOL_N"]]))
  escolaridade[is.na(escolaridade) | escolaridade == ""] <- "9"
  
  hospitaliz <- trimws(as.character(df_raw[["HOSPITALIZ"]]))
  hospitaliz[is.na(hospitaliz) | hospitaliz == ""] <- NA_character_
  
  dt_hosp <- suppressWarnings(as.character(as.Date(as.character(df_raw[["DT_INTERNA"]]))))
  
  res <- data.frame(
    ID_NOTIFICACAO_HASH    = as.character(hash_id),
    DT_NOTIFICACAO         = as.character(dt_notif),
    ANO_NOTIFICACAO        = as.numeric(ano_notif),
    SEMANA_NOTIFICACAO     = as.numeric(sem_notific_num),
    DT_SINTOMAS            = as.character(dt_sint),
    SEMANA_SINTOMAS        = as.numeric(sem_pri_num),
    SEXO                   = as.character(sexo_short),
    IDADE_ANOS             = as.numeric(idade_anos),
    GESTANTE               = as.character(gestante),
    RACA_COR               = as.character(cs_raca_val),
    ESCOLARIDADE           = as.character(escolaridade),
    CD_MUNICIPIO_NOT       = as.character(cd_mun_not),
    CD_MUNICIPIO_RES       = as.character(cd_mun_res),
    IS_RESIDENTE_BELEM     = as.logical(is_belem),
    BAIRRO_RES             = as.character(nm_bairro),
    CLASSIFICACAO_FINAL    = as.character(classi_val),
    CRITERIO_DIAGNOSTICO   = as.character(crit_diag),
    EVOLUCAO_CASO          = as.character(evo_val),
    HOSPITALIZACAO         = as.character(hospitaliz),
    DT_HOSPITALIZACAO      = as.character(dt_hosp),
    CD_SETOR               = as.numeric(NA),
    PRECISAO_GEOCODIFICACAO= as.character("municipio_spatial_match"),
    COD_MUN_RES            = as.character(cd_mun_res),
    DT_NOTIFIC             = as.Date(dt_notif),
    ANO_NOTIF              = as.numeric(ano_notif),
    SEMANA_EPID            = as.numeric(sem_epid),
    CS_SEXO_VAL            = as.character(cs_sexo_val),
    CS_SEXO                = as.character(cs_sexo_label),
    CS_RACA_VAL            = as.character(cs_raca_val),
    CS_RACA                = as.character(cs_raca_label),
    CLASSI_FIN_VAL         = as.character(classi_val),
    CLASSI_FIN             = as.character(classi_label),
    EVOLUCAO_VAL           = as.character(evo_val),
    EVOLUCAO               = as.character(evo_label),
    RESUL_SORO             = as.character(soro_val),
    CRITERIO_FINAL         = as.character(crit_final),
    NM_BAIRRO              = as.character(nm_bairro),
    NM_BAIRRO_MAPA         = as.character(nm_bairro_mapa),
    UNIDADE_NOTIF          = as.character(unidade_notif),
    ORIGEM_DADO            = as.character("historico_cisc"),
    TP_SOROTIPO            = as.character(soro_val),
    tp_sorotipo            = as.character(soro_val),
    stringsAsFactors       = FALSE
  )
  return(res)
}

# 6. Processar 2024 e 2026
cat("2. Processando novos arquivos DBF...\n")
df24_novo <- process_dbf(DBF_2024, 2024)
df26_novo <- process_dbf(DBF_2026, 2026)

# 7. Unificar com histórico excluindo os anos antigos de 2024 e 2026
cat("3. Consolidando base histórica...\n")
df_hist_outros <- df_hist %>% filter(!ANO_NOTIF %in% c(2024, 2026))

df_hist_atualizado <- bind_rows(
  df_hist_outros,
  df24_novo,
  df26_novo
) %>%
  arrange(ANO_NOTIF, DT_NOTIFIC)

saveRDS(df_hist_atualizado, ARQ_HIST)
cat("Base histórica atualizada salva com sucesso! Total registros:", nrow(df_hist_atualizado), "\n")
print(table(df_hist_atualizado$ANO_NOTIF))

# 8. Atualizar notificacoes_estabelecimentos.rds
cat("4. Atualizando notificacoes_estabelecimentos.rds...\n")
notif_hist <- readRDS(ARQ_NOTIF)

agg_notif <- function(df_proc, ano_val) {
  df_proc %>%
    filter(!is.na(UNIDADE_NOTIF) & UNIDADE_NOTIF != "" & UNIDADE_NOTIF != "NÃO INFORMADO") %>%
    group_by(
      ano = as.integer(ANO_NOTIF),
      cnes = as.character(ifelse(!is.na(CD_MUNICIPIO_NOT), CD_MUNICIPIO_NOT, "150140")), # placeholder cnes
      nome_raw = as.character(UNIDADE_NOTIF)
    ) %>%
    summarise(total = as.integer(n()), .groups = "drop")
}

# Pegar com CNES real direto do DBF
agg_notif_real <- function(caminho_dbf, ano_val) {
  df_raw <- read.dbf(caminho_dbf, as.is = TRUE)
  names(df_raw) <- toupper(trimws(names(df_raw)))
  cnes_raw <- trimws(as.character(df_raw[["ID_UNIDADE"]]))
  
  dic_estab <- obter_dicionario_estabelecimentos(ano_val)
  dic_vec <- unlist(dic_estab)
  nome_trad <- unname(dic_vec[cnes_raw])
  
  data.frame(
    ano = as.integer(ano_val),
    cnes = as.character(cnes_raw),
    nome_raw = ifelse(!is.na(nome_trad) & nome_trad != "", nome_trad, paste("Estabelecimento CNES", cnes_raw)),
    stringsAsFactors = FALSE
  ) %>%
    filter(!is.na(nome_raw) & nome_raw != "" & !grepl("^Estabelecimento CNES$", nome_raw)) %>%
    group_by(ano, cnes, nome_raw) %>%
    summarise(total = as.integer(n()), .groups = "drop")
}

notif24 <- agg_notif_real(DBF_2024, 2024)
notif26 <- agg_notif_real(DBF_2026, 2026)

notif_outros <- notif_hist %>% filter(!ano %in% c(2024, 2026))

notif_atualizado <- bind_rows(
  notif_outros,
  notif24,
  notif26
) %>%
  arrange(ano, desc(total))

saveRDS(notif_atualizado, ARQ_NOTIF)
cat("notificacoes_estabelecimentos.rds atualizado com sucesso (", nrow(notif_atualizado), "linhas)!\n")

cat("\n==================================================================\n")
cat("ATUALIZAÇÃO DE DADOS DE 2024 E 2026 CONCLUÍDA COM 100% DE SUCESSO!\n")
cat("==================================================================\n")
