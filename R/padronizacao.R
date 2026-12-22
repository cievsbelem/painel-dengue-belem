# ==============================================================================
# PADRONIZAÇÃO DOS DADOS DO SINAN (DENGUE) — funções compartilhadas
# Usado por atualizar_painel.R e migrar_historico.R
# Regras seguem o SINAN Online (classificação desde 2014) e o padrão do
# Ministério da Saúde: casos prováveis = notificados exceto descartados.
# ==============================================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a[1])) b else a

suppressPackageStartupMessages({
  library(dplyr)
  library(foreign)
  library(jsonlite)
})

# ------------------------------------------------------------------------------
# Texto e bairros
# ------------------------------------------------------------------------------
normalizar_texto <- function(s) {
  s <- toupper(as.character(s))
  s <- iconv(s, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  s <- gsub("[^A-Z0-9 ]", " ", s)
  s <- gsub(" +", " ", s)
  trimws(s)
}

# Grafias frequentes no SINAN -> nome oficial (comparação feita sem acento)
ALIAS_BAIRROS <- c(
  "SAO BRAZ" = "SAO BRAS", "VAL DE CANS" = "VAL DE CAES", "VALDE CANS" = "VAL DE CAES",
  "VALDECANS" = "VAL DE CAES", "VAL DECAES" = "VAL DE CAES", "VALDECAES" = "VAL DE CAES",
  "MONTESE" = "MONTESE TERRA FIRME", "TERRA FIRME" = "MONTESE TERRA FIRME",
  "TERRRA FIRME" = "MONTESE TERRA FIRME", "TERR FIRME" = "MONTESE TERRA FIRME",
  "CURIO UTINGA" = "CURIO UTINGA", "CURIOUTINGA" = "CURIO UTINGA", "CURIO" = "CURIO UTINGA",
  "SACRAMETA" = "SACRAMENTA", "SACRAM" = "SACRAMENTA", "SACRA" = "SACRAMENTA",
  "TELEG" = "TELEGRAFO", "BATIOSTA CAMPO" = "BATISTA CAMPOS", "BAIRRO DA MARAMBAIA" = "MARAMBAIA",
  "MARNBAIA" = "MARAMBAIA", "JURUANS" = "JURUNAS", "JURUNA" = "JURUNAS",
  "TENO" = "TENONE", "TENOME" = "TENONE", "PRATINHA 2" = "PRATINHA",
  "PRATINHA I" = "PRATINHA", "PRATINHA II" = "PRATINHA", "PARQUE VERDE BAIRRO" = "PARQUE VERDE",
  "PARK VERDE" = "PARQUE VERDE", "SIDERAL" = "PARQUE VERDE", "SIIDERAL" = "PARQUE VERDE",
  "NOVO HORIZONTE" = "PARQUE VERDE", "AGUSTO MONTE NEGRO" = "PARQUE VERDE",
  "AUGUSTO MONTENEGRO" = "PARQUE VERDE", "PARACURI II BAIRRO" = "PARACURI",
  "PARACURI I" = "PARACURI", "PARACURI II" = "PARACURI", "CONJUNTO PARACURI" = "PARACURI",
  "CAMPINA ICOARACI" = "CAMPINA DE ICOARACI", "RAMAL DE ICOARACI" = "CAMPINA DE ICOARACI",
  "BAIRRO NOVO" = "CAMPINA DE ICOARACI", "DISTRITO INDUSTRIAL FABRICAS" = "MARACACUERA",
  "SAO JOA DO OUTEIRO" = "SAO JOAO DO OUTEIRO", "SAO JOAO OUTEIRO" = "SAO JOAO DO OUTEIRO",
  "FIDELIS" = "SAO JOAO DO OUTEIRO", "FAMA" = "SAO JOAO DO OUTEIRO",
  "ILHA DE COTIJUBA" = "SAO JOAO DO OUTEIRO", "COTIJUBA" = "SAO JOAO DO OUTEIRO",
  "BAHIA DO SOL" = "BAIA DO SOL", "BAIIA DO SOL" = "BAIA DO SOL", "VILA MOSQUEIRO" = "VILA",
  "SUCURIJAQUARA" = "SUCURIJUQUARA", "MARI MARI" = "MARAHU", "MARIMARI" = "MARAHU",
  "CONCEICAO" = "CARANANDUBA", "CAMBOINHA" = "CARANANDUBA", "CAICARA" = "ARIRAMBA",
  "BOM FIM" = "BONFIM", "CARUARU" = "CARUARA", "CENTRO" = "CAMPINA", "COMERCIO" = "CAMPINA",
  "CENTRO HISTORICO" = "CAMPINA", "SOUSA" = "SOUZA", "BENGUI II" = "BENGUI",
  "NOVO BENGUI" = "BENGUI", "NEWTON MIRANDA" = "BENGUI", "CONJ RES ALMIR GABRIEL" = "MARAMBAIA",
  "COQUEIRO VILA" = "COQUEIRO", "AGUAS NEGRAS ICOARACI" = "AGUAS NEGRAS",
  "PONTA GROSSA ICOARACI" = "PONTA GROSSA", "UAMRIZAL" = "UMARIZAL",
  "TAPANAICOARACI" = "TAPANA", "VIAL DOS CABANOS" = "CABANAGEM"
)

carregar_bairros_oficiais <- function(caminho = "bairros_belem.geojson") {
  g <- jsonlite::fromJSON(caminho)
  p <- g$features$properties
  data.frame(
    bairro = as.character(p$nm_bairro),
    distrito = as.character(p$sigla_distrito),
    populacao = as.numeric(p$populacao_total),
    domicilios = if (!is.null(p$domicilios)) as.numeric(p$domicilios) else NA_real_,
    chave = normalizar_texto(p$nm_bairro),
    stringsAsFactors = FALSE
  )
}

carregar_distritos <- function(caminho = "distritos_belem.geojson") {
  if (!file.exists(caminho)) return(NULL)
  p <- jsonlite::fromJSON(caminho)$features$properties
  data.frame(sigla = p$sigla, nome = p$nome, qtd_bairros = p$qtd_bairros,
             populacao = as.numeric(p$populacao), domicilios = as.numeric(p$domicilios),
             stringsAsFactors = FALSE)
}

mapear_bairro <- function(nomes, bairros_oficiais) {
  n <- normalizar_texto(nomes)
  n <- ifelse(n %in% names(ALIAS_BAIRROS), unname(ALIAS_BAIRROS[n]), n)
  idx <- match(n, bairros_oficiais$chave)
  bairros_oficiais$bairro[idx]   # NA quando não é bairro oficial de Belém
}

# ------------------------------------------------------------------------------
# Datas e semanas epidemiológicas
# ------------------------------------------------------------------------------
para_data <- function(x) {
  if (inherits(x, "Date")) return(x)
  x <- trimws(as.character(x))
  x[x == ""] <- NA
  d <- suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
  falta <- is.na(d) & !is.na(x)
  if (any(falta)) d[falta] <- suppressWarnings(as.Date(x[falta], format = "%Y%m%d"))
  falta <- is.na(d) & !is.na(x)
  if (any(falta)) d[falta] <- suppressWarnings(as.Date(x[falta], format = "%d/%m/%Y"))
  d
}

# "YYYYWW" -> lista(ano, semana); inválido vira NA (nunca vira SE 1)
separar_semana <- function(x) {
  s <- gsub("[^0-9]", "", as.character(x))
  s[is.na(s) | nchar(s) != 6] <- NA
  ano <- suppressWarnings(as.integer(substr(s, 1, 4)))
  se  <- suppressWarnings(as.integer(substr(s, 5, 6)))
  ruim <- is.na(se) | se < 1 | se > 53
  ano[ruim] <- NA; se[ruim] <- NA
  list(ano = ano, se = se)
}

# ------------------------------------------------------------------------------
# Leitura do DBF/DBC do SINAN
# ------------------------------------------------------------------------------
ler_sinan <- function(arquivo) {
  ext <- tolower(tools::file_ext(arquivo))
  df <- if (ext == "dbf") {
    foreign::read.dbf(arquivo, as.is = TRUE)
  } else if (ext == "dbc") {
    if (!requireNamespace("read.dbc", quietly = TRUE)) stop("Instale o pacote 'read.dbc' para ler arquivos .dbc")
    read.dbc::read.dbc(arquivo, as.is = TRUE)
  } else stop("Formato não suportado: ", arquivo)
  names(df) <- toupper(trimws(names(df)))
  df[] <- lapply(df, function(x) {
    if (is.factor(x)) x <- as.character(x)
    if (is.character(x)) x <- trimws(iconv(x, from = "latin1", to = "UTF-8", sub = ""))
    x
  })
  df
}

col <- function(df, nome, padrao = NA_character_) {
  if (nome %in% names(df)) as.character(df[[nome]]) else rep(padrao, nrow(df))
}

# ------------------------------------------------------------------------------
# Padronização: recebe o DBF bruto e devolve a base padronizada SEM dados
# nominais (nome, mãe, endereço, telefone, CNS são descartados aqui).
# ------------------------------------------------------------------------------
padronizar_sinan <- function(df, bairros_oficiais, dic_cnes = character(0),
                             cod_municipio = "150140", origem = "") {
  n <- nrow(df)
  dt_not <- para_data(col(df, "DT_NOTIFIC"))
  dt_sin <- para_data(col(df, "DT_SIN_PRI"))
  nu_ano <- suppressWarnings(as.integer(col(df, "NU_ANO")))
  nu_ano[is.na(nu_ano)] <- as.integer(format(dt_not[is.na(nu_ano)], "%Y"))

  sn <- separar_semana(col(df, "SEM_NOT"))
  sp <- separar_semana(col(df, "SEM_PRI"))

  # Semana de início dos sintomas é a referência (padrão MS). Se ausente ou
  # implausível (início mais de 1 ano antes da notificação), usa a de notificação.
  sp_ok <- !is.na(sp$ano) & !is.na(sn$ano) & sp$ano >= sn$ano - 1 & sp$ano <= sn$ano
  ano_ref <- ifelse(sp_ok, sp$ano, sn$ano)
  se_ref  <- ifelse(sp_ok, sp$se, sn$se)

  classi <- col(df, "CLASSI_FIN", ""); classi[is.na(classi)] <- ""
  classificacao <- case_when(
    classi %in% c("10", "11", "12") ~ "Confirmado",
    classi %in% c("5", "13") ~ "Descartado",       # 13 = chikungunya (não é dengue)
    classi == "8" ~ "Inconclusivo",
    TRUE ~ "Em investigação"
  )
  gravidade <- case_when(
    classi == "10" ~ "Dengue",
    classi == "11" ~ "Dengue com sinais de alarme",
    classi == "12" ~ "Dengue grave",
    TRUE ~ NA_character_
  )

  crit <- col(df, "CRITERIO", "")
  criterio <- case_when(
    crit == "1" ~ "Laboratorial",
    crit == "2" ~ "Clínico-epidemiológico",
    TRUE ~ "Em investigação"
  )

  evo <- col(df, "EVOLUCAO", ""); evo[is.na(evo)] <- ""
  evolucao <- case_when(
    evo == "1" ~ "Cura",
    evo == "2" ~ "Óbito pelo agravo",
    evo == "3" ~ "Óbito por outras causas",
    evo == "4" ~ "Óbito em investigação",
    TRUE ~ "Ignorado/em aberto"
  )

  # Idade SINAN: 1xxx horas, 2xxx dias, 3xxx meses, 4xxx anos
  id_raw <- suppressWarnings(as.numeric(col(df, "NU_IDADE_N")))
  idade <- case_when(
    is.na(id_raw) ~ NA_real_,
    id_raw >= 4000 & id_raw < 5000 ~ id_raw - 4000,
    id_raw >= 1000 & id_raw < 4000 ~ 0,
    TRUE ~ NA_real_
  )
  idade[!is.na(idade) & idade > 120] <- NA

  sexo <- col(df, "CS_SEXO", "")
  sexo <- case_when(sexo %in% c("M", "1") ~ "Masculino", sexo %in% c("F", "2") ~ "Feminino", TRUE ~ "Ignorado")

  raca <- col(df, "CS_RACA", "")
  raca <- case_when(
    raca == "1" ~ "Branca", raca == "2" ~ "Preta", raca == "3" ~ "Amarela",
    raca == "4" ~ "Parda", raca == "5" ~ "Indígena", TRUE ~ "Ignorado"
  )

  soro <- col(df, "SOROTIPO", "")
  sorotipo <- ifelse(soro %in% c("1", "2", "3", "4"), paste0("DENV-", soro), NA_character_)

  mun_res <- col(df, "ID_MN_RESI", "")
  residente <- !is.na(mun_res) & substr(mun_res, 1, 6) == cod_municipio

  bairro <- mapear_bairro(col(df, "NM_BAIRRO", ""), bairros_oficiais)
  bairro[!residente] <- NA

  cnes <- col(df, "ID_UNIDADE", "")
  unidade <- unname(dic_cnes[cnes])
  unidade <- ifelse(is.na(unidade) | unidade == "", ifelse(cnes == "" | is.na(cnes), NA, paste0("CNES ", cnes)), unidade)

  dt_enc <- para_data(col(df, "DT_ENCERRA"))

  # Chave da notificação no SINAN: número + município notificador + data.
  # (O número sozinho se repete entre unidades/anos e não identifica o registro.)
  chave <- paste(col(df, "NU_NOTIFIC"), col(df, "ID_MUNICIP"), format(dt_not, "%Y%m%d"), sep = "|")

  data.frame(
    chave = chave,
    nu_ano = nu_ano,
    dt_notific = dt_not,
    ano_not = sn$ano, se_not = sn$se,
    dt_sin_pri = dt_sin,
    ano_sin = sp$ano, se_sin = sp$se,
    ano_ref = as.integer(ano_ref), se_ref = as.integer(se_ref),
    ref_sintomas = sp_ok,
    cod_mun_res = mun_res,
    residente = residente,
    bairro_sinan = toupper(col(df, "NM_BAIRRO", "")),
    bairro = bairro,
    classi_fin = classi,
    classificacao = classificacao,
    provavel = classificacao != "Descartado",
    gravidade = gravidade,
    criterio = criterio,
    evolucao = evolucao,
    obito_dengue = evolucao == "Óbito pelo agravo" & classificacao == "Confirmado",
    obito_investigacao = evolucao == "Óbito em investigação",
    idade = idade,
    sexo = sexo,
    raca = raca,
    sorotipo = sorotipo,
    hospitalizado = col(df, "HOSPITALIZ", "") %in% "1",
    cnes = cnes,
    unidade = unidade,
    dt_encerra = dt_enc,
    origem = origem,
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------------------------
# Converte a base consolidada antiga (dados_historico_dengue.rds, formato de
# 42 colunas) em um "DBF equivalente" para reaproveitar a padronização.
# Usado apenas na migração inicial da série 2015–2025.
# ------------------------------------------------------------------------------
legado_para_sinan <- function(b) {
  idade <- suppressWarnings(as.numeric(b$IDADE_ANOS))
  idade_cod <- ifelse(is.na(idade), NA, ifelse(idade >= 1000, idade, 4000 + idade))
  soro <- as.character(b$TP_SOROTIPO)
  soro_cod <- ifelse(grepl("1$", soro), "1", ifelse(grepl("2$", soro), "2",
               ifelse(grepl("3$", soro), "3", ifelse(grepl("4$", soro), "4", ""))))
  data.frame(
    NU_NOTIFIC = paste0(b$ID_NOTIFICACAO_HASH, "#", seq_len(nrow(b))),
    ID_MUNICIP = as.character(b$CD_MUNICIPIO_NOT),
    DT_NOTIFIC = as.character(b$DT_NOTIFICACAO),
    SEM_NOT = as.character(b$SEMANA_NOTIFICACAO),
    NU_ANO = as.character(b$ANO_NOTIFICACAO),
    DT_SIN_PRI = as.character(b$DT_SINTOMAS),
    SEM_PRI = as.character(b$SEMANA_SINTOMAS),
    NU_IDADE_N = as.character(idade_cod),
    CS_SEXO = as.character(b$SEXO),
    CS_RACA = as.character(b$RACA_COR),
    ID_MN_RESI = as.character(b$COD_MUN_RES),
    NM_BAIRRO = as.character(b$BAIRRO_RES),
    CLASSI_FIN = as.character(b$CLASSIFICACAO_FINAL),
    CRITERIO = as.character(b$CRITERIO_DIAGNOSTICO),
    EVOLUCAO = as.character(b$EVOLUCAO_CASO),
    HOSPITALIZ = as.character(b$HOSPITALIZACAO),
    SOROTIPO = soro_cod,
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------------------------
# Gera a base no formato antigo (42 colunas) para o painel Shiny interno
# continuar funcionando, já com as regras corrigidas. ANO_NOTIF/SEMANA_EPID
# passam a ser o ano/semana epidemiológica de início dos sintomas.
# ------------------------------------------------------------------------------
para_formato_shiny <- function(d) {
  classi_lbl <- ifelse(d$classificacao == "Em investigação", "Em Investigação/Suspeito", d$classificacao)
  evo_lbl <- case_when(
    d$evolucao == "Cura" ~ "Cura",
    d$evolucao == "Óbito pelo agravo" ~ "Óbito por dengue",
    d$evolucao == "Óbito por outras causas" ~ "Óbito por outras causas",
    TRUE ~ "Ignorado/Investigação"
  )
  soro_lbl <- ifelse(is.na(d$sorotipo), "Não Realizado/Sem Info", sub("-", " ", d$sorotipo))
  data.frame(
    ID_NOTIFICACAO_HASH = d$chave,
    DT_NOTIFICACAO = as.character(d$dt_notific),
    ANO_NOTIFICACAO = d$nu_ano,
    SEMANA_NOTIFICACAO = ifelse(is.na(d$ano_not), NA, d$ano_not * 100 + d$se_not),
    DT_SINTOMAS = as.character(d$dt_sin_pri),
    SEMANA_SINTOMAS = ifelse(is.na(d$ano_sin), NA, d$ano_sin * 100 + d$se_sin),
    SEXO = substr(d$sexo, 1, 1),
    IDADE_ANOS = d$idade,
    GESTANTE = NA, RACA_COR = d$raca, ESCOLARIDADE = NA,
    CD_MUNICIPIO_NOT = NA, CD_MUNICIPIO_RES = d$cod_mun_res,
    IS_RESIDENTE_BELEM = d$residente,
    BAIRRO_RES = d$bairro_sinan,
    CLASSIFICACAO_FINAL = d$classi_fin,
    CRITERIO_DIAGNOSTICO = d$criterio,
    EVOLUCAO_CASO = d$evolucao,
    HOSPITALIZACAO = ifelse(d$hospitalizado, "1", "2"),
    DT_HOSPITALIZACAO = NA, CD_SETOR = NA, PRECISAO_GEOCODIFICACAO = NA,
    COD_MUN_RES = d$cod_mun_res,
    DT_NOTIFIC = d$dt_notific,
    ANO_NOTIF = d$ano_ref,
    SEMANA_EPID = d$se_ref,
    CS_SEXO_VAL = substr(d$sexo, 1, 1),
    CS_SEXO = d$sexo,
    CS_RACA_VAL = d$raca,
    CS_RACA = ifelse(d$raca == "Ignorado", "Ignorado/Sem Info", d$raca),
    CLASSI_FIN_VAL = d$classi_fin,
    CLASSI_FIN = classi_lbl,
    EVOLUCAO_VAL = d$evolucao,
    EVOLUCAO = evo_lbl,
    RESUL_SORO = soro_lbl,
    CRITERIO_FINAL = d$criterio,
    NM_BAIRRO = d$bairro_sinan,
    NM_BAIRRO_MAPA = ifelse(is.na(d$bairro), "NÃO INFORMADO", d$bairro),
    UNIDADE_NOTIF = ifelse(is.na(d$unidade), "NÃO INFORMADO", d$unidade),
    ORIGEM_DADO = d$origem,
    TP_SOROTIPO = soro_lbl,
    tp_sorotipo = soro_lbl,
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------------------------
# Migração da base consolidada antiga para dados/base/ano_AAAA.rds.
# Só grava anos que ainda não existem na base nova.
# ------------------------------------------------------------------------------
migrar_legado <- function(arquivo, bairros_oficiais, pasta_base, cod_municipio = "150140") {
  b <- readRDS(arquivo)
  if (!all(c("ANO_NOTIFICACAO", "SEMANA_SINTOMAS", "CLASSIFICACAO_FINAL") %in% names(b)))
    stop("Arquivo ", arquivo, " não está no formato antigo esperado.")
  dir.create(pasta_base, showWarnings = FALSE, recursive = TRUE)
  d <- padronizar_sinan(legado_para_sinan(b), bairros_oficiais, character(0),
                        cod_municipio, origem = paste0("migracao:", basename(arquivo)))
  for (a in sort(unique(d$nu_ano))) {
    caminho <- file.path(pasta_base, sprintf("ano_%d.rds", a))
    if (file.exists(caminho)) next
    saveRDS(d[d$nu_ano == a, ], caminho)
    cat(sprintf("  Ano %d: %d registros migrados da base antiga\n", a, sum(d$nu_ano == a)))
  }
}
