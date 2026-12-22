# ==============================================================================
# CÁLCULO DOS INDICADORES PÚBLICOS (dados_dengue_publico.json)
# Todos os indicadores epidemiológicos usam RESIDENTES no município e o
# ano/semana epidemiológica de INÍCIO DOS SINTOMAS (padrão Ministério da Saúde).
# Só saem números agregados; bairros apenas os 71 oficiais de Belém.
# ==============================================================================

semanas_no_ano <- function(ano) {
  # Calendário epidemiológico (MMWR): a SE 1 é a semana (domingo a sábado) que contém 4 de janeiro
  inicio <- function(a) { d <- as.Date(paste0(a, "-01-04")); d - as.integer(format(d, "%w")) }
  as.integer((inicio(ano + 1) - inicio(ano)) / 7)
}

data_inicio_se <- function(ano, se) {
  d <- as.Date(paste0(ano, "-01-04")); d - as.integer(format(d, "%w")) + (se - 1) * 7
}

calc_kpis <- function(d, pop) {
  prov <- sum(d$provavel)
  conf <- sum(d$classificacao == "Confirmado")
  dsa  <- sum(d$gravidade %in% "Dengue com sinais de alarme")
  grav <- sum(d$gravidade %in% "Dengue grave")
  obit <- sum(d$obito_dengue)
  list(
    notificados = nrow(d),
    provaveis = prov,
    confirmados = conf,
    dengue = sum(d$gravidade %in% "Dengue"),
    sinais_alarme = dsa,
    grave = grav,
    descartados = sum(d$classificacao == "Descartado"),
    inconclusivos = sum(d$classificacao == "Inconclusivo"),
    investigacao = sum(d$classificacao == "Em investigação"),
    obitos = obit,
    obitos_investigacao = sum(d$obito_investigacao),
    hospitalizados = sum(d$hospitalizado & d$provavel),
    populacao = pop,
    incidencia = if (!is.na(pop) && pop > 0) round(prov / pop * 1e5, 1) else NA,
    letalidade = if (prov > 0) round(obit / prov * 100, 2) else 0,
    letalidade_graves = if ((dsa + grav) > 0) round(obit / (dsa + grav) * 100, 2) else 0
  )
}

contar <- function(x, nome) {
  if (length(x) == 0) return(data.frame(categoria = character(0), total = integer(0)))
  t <- sort(table(x), decreasing = TRUE)
  out <- data.frame(categoria = names(t), total = as.integer(t), stringsAsFactors = FALSE)
  names(out)[1] <- nome
  out
}

FAIXAS <- c("<1", "1-4", "5-9", "10-19", "20-29", "30-39", "40-49", "50-59", "60-69", "70-79", "80+")
faixa_etaria <- function(idade) {
  cut(idade, breaks = c(-Inf, 1, 5, 10, 20, 30, 40, 50, 60, 70, 80, Inf), right = FALSE, labels = FAIXAS)
}

calc_piramide <- function(d) {
  d <- d[!is.na(d$idade) & d$sexo %in% c("Feminino", "Masculino"), ]
  f <- faixa_etaria(d$idade)
  data.frame(
    faixa = FAIXAS,
    Masculino = as.integer(table(factor(f[d$sexo == "Masculino"], levels = FAIXAS))),
    Feminino  = as.integer(table(factor(f[d$sexo == "Feminino"], levels = FAIXAS))),
    stringsAsFactors = FALSE
  )
}

gerar_indicadores <- function(base, pop_tab, bairros_oficiais, cfg, data_extracao,
                              distritos = NULL, notif_estab = NULL) {
  res <- base[base$residente & !is.na(base$ano_ref), ]
  pop_de <- function(a) { p <- pop_tab$populacao[pop_tab$ano == a]; if (length(p)) p[1] else NA }

  # Ano vigente e semana de referência = última semana de notificação nos dados
  ano_vig <- as.integer(max(base$ano_not[base$dt_notific == max(base$dt_notific, na.rm = TRUE)], na.rm = TRUE))
  se_vig  <- as.integer(max(base$se_not[base$ano_not %in% ano_vig], na.rm = TRUE))
  anos <- sort(unique(res$ano_ref[res$ano_ref >= 2015 & res$ano_ref <= ano_vig]), decreasing = TRUE)

  kpis <- list(); serie <- list(); piramide <- list(); raca <- list()
  criterio <- list(); gravidade <- list(); bairros <- list(); nao_mapeados <- list()
  sexo <- list(); classificacao <- list(); evolucao <- list(); sorotipo <- list()
  distr <- list(); mensal <- list(); unidades <- list()

  for (a in anos) {
    k <- as.character(a)
    da <- res[res$ano_ref == a, ]
    pa <- da[da$provavel, ]
    kpis[[k]] <- calc_kpis(da, pop_de(a))
    kpis[[k]]$nao_residentes <- sum(!base$residente & base$ano_ref %in% a)

    max_se <- if (a == ano_vig) se_vig else semanas_no_ano(a)
    s <- data.frame(semana = seq_len(max_se))
    s$notificados <- as.integer(table(factor(da$se_ref, levels = s$semana)))
    s$provaveis   <- as.integer(table(factor(pa$se_ref, levels = s$semana)))
    s$confirmados <- as.integer(table(factor(da$se_ref[da$classificacao == "Confirmado"], levels = s$semana)))
    s$inicio <- format(data_inicio_se(a, s$semana), "%d/%m")
    serie[[k]] <- s

    piramide[[k]] <- calc_piramide(pa)
    raca[[k]] <- contar(pa$raca, "raca")
    criterio[[k]] <- contar(da$criterio[da$classificacao == "Confirmado"], "criterio")
    gravidade[[k]] <- contar(da$gravidade[!is.na(da$gravidade)], "gravidade")

    b <- bairros_oficiais[, c("bairro", "distrito", "populacao", "domicilios")]
    b$notificados <- as.integer(table(factor(da$bairro, levels = b$bairro)))
    b$provaveis   <- as.integer(table(factor(pa$bairro, levels = b$bairro)))
    b$confirmados <- as.integer(table(factor(da$bairro[da$classificacao == "Confirmado"], levels = b$bairro)))
    b$obitos      <- as.integer(table(factor(da$bairro[da$obito_dengue], levels = b$bairro)))
    b$incidencia  <- ifelse(b$populacao > 0, round(b$provaveis / b$populacao * 1e5, 1), NA)
    b$letalidade  <- ifelse(b$provaveis > 0, round(b$obitos / b$provaveis * 100, 2), 0)
    bairros[[k]] <- b[order(-b$provaveis, b$bairro), ]

    if (!is.null(distritos)) {
      dd <- distritos
      soma <- function(col) as.integer(sapply(dd$sigla, function(sg) sum(b[[col]][b$distrito %in% sg])))
      dd$notificados <- soma("notificados"); dd$provaveis <- soma("provaveis")
      dd$confirmados <- soma("confirmados"); dd$obitos <- soma("obitos")
      dd$incidencia <- ifelse(dd$populacao > 0, round(dd$provaveis / dd$populacao * 1e5, 1), NA)
      dd$letalidade <- ifelse(dd$provaveis > 0, round(dd$obitos / dd$provaveis * 100, 2), 0)
      distr[[k]] <- dd[order(-dd$provaveis), ]
    }

    sexo[[k]] <- contar(pa$sexo, "sexo")
    classificacao[[k]] <- contar(ifelse(is.na(da$gravidade), da$classificacao, da$gravidade), "classificacao")
    evolucao[[k]] <- contar(da$evolucao, "evolucao")
    sorotipo[[k]] <- contar(ifelse(is.na(pa$sorotipo), "Não realizado / sem informação", pa$sorotipo), "sorotipo")

    # Série mensal pelo mês de início dos sintomas (ou notificação, se ausente)
    dt_ref <- ifelse(is.na(da$dt_sin_pri) | !da$ref_sintomas, da$dt_notific, da$dt_sin_pri)
    mes <- as.integer(format(as.Date(dt_ref, origin = "1970-01-01"), "%m"))
    mm <- data.frame(mes = 1:12)
    mm$provaveis   <- as.integer(table(factor(mes[da$provavel], levels = 1:12)))
    mm$confirmados <- as.integer(table(factor(mes[da$classificacao == "Confirmado"], levels = 1:12)))
    mm$obitos      <- as.integer(table(factor(mes[da$obito_dengue], levels = 1:12)))
    mensal[[k]] <- mm

    # Unidades notificadoras (todas as notificações do ano de notificação, inclusive não residentes)
    du <- base[base$nu_ano %in% a, ]
    if (nrow(du) > 0 && mean(!is.na(du$unidade)) > 0.5) {
      u <- du[!is.na(du$unidade), ]
      t <- aggregate(list(total = rep(1L, nrow(u))), list(unidade = u$unidade, cnes = u$cnes), sum)
    } else if (!is.null(notif_estab) && any(notif_estab$ano == a)) {
      ne <- notif_estab[notif_estab$ano == a, ]
      t <- aggregate(list(total = ne$total), list(cnes = ne$cnes), sum)
      nm <- ne[order(-ne$total), ]; nm <- nm[!duplicated(nm$cnes), ]
      t$unidade <- nm$nome_raw[match(t$cnes, nm$cnes)]
    } else t <- data.frame(unidade = character(0), cnes = character(0), total = integer(0))
    t <- t[order(-t$total), c("unidade", "cnes", "total")]
    unidades[[k]] <- t
    nao_mapeados[[k]] <- list(notificados = sum(is.na(da$bairro)), provaveis = sum(is.na(pa$bairro)))
  }

  # Canal endêmico: casos prováveis residentes por SE de início dos sintomas
  base_canal <- res[res$provavel & res$ano_ref %in% cfg$canal_anos_base & res$se_ref <= 52, ]
  m <- sapply(cfg$canal_anos_base, function(a)
    as.integer(table(factor(base_canal$se_ref[base_canal$ano_ref == a], levels = 1:52))))
  media <- rowMeans(m); dp <- apply(m, 1, sd)
  obs <- res[res$provavel & res$ano_ref == ano_vig, ]
  observado <- as.integer(table(factor(obs$se_ref, levels = 1:52)))
  observado[seq_len(52) > se_vig] <- NA
  canal <- data.frame(
    semana = 1:52,
    media = round(media, 1),
    limite_sup = round(media + cfg$canal_multiplicador_dp * dp, 1),
    limite_inf = round(pmax(0, media - cfg$canal_multiplicador_dp * dp), 1),
    observado = observado
  )

  # Rede notificadora (todas as notificações, inclusive de não residentes)
  dv <- base[base$ano_not %in% ano_vig & !is.na(base$unidade), ]
  rk <- contar(dv$unidade, "unidade")
  rk <- head(rk, 25)

  # Qualidade da vigilância no ano vigente (residentes)
  dq <- res[res$ano_ref == ano_vig, ]
  maduro <- dq[!is.na(dq$dt_notific) & (data_extracao - dq$dt_notific) > cfg$prazo_encerramento_dias, ]
  dias_enc <- as.numeric(maduro$dt_encerra - maduro$dt_notific)
  conf_v <- dq[dq$classificacao == "Confirmado", ]
  pct <- function(a, b) if (b > 0) round(100 * a / b, 1) else NA
  qualidade <- list(
    encerramento_oportuno = pct(sum(!is.na(dias_enc) & dias_enc <= cfg$prazo_encerramento_dias), nrow(maduro)),
    bairro_nao_mapeado = pct(sum(is.na(dq$bairro)), nrow(dq)),
    confirmados_laboratorial = pct(sum(conf_v$criterio == "Laboratorial"), nrow(conf_v)),
    com_sorotipo = sum(!is.na(dq$sorotipo)),
    sorotipos = contar(dq$sorotipo[!is.na(dq$sorotipo)], "sorotipo"),
    inicio_sintomas_ausente = pct(sum(!dq$ref_sintomas), nrow(dq))
  )

  se_rev_ini <- max(1, se_vig - cfg$semanas_em_revisao + 1)
  meta <- list(
    municipio = cfg$nome_municipio,
    secretaria = "Secretaria Municipal de Saúde (SESMA)",
    setor = "Centro de Informações Estratégicas em Vigilância em Saúde (CIEVS)",
    data_atualizacao = format(Sys.time(), "%d/%m/%Y %H:%M"),
    data_extracao = format(data_extracao, "%d/%m/%Y"),
    ano_vigente = ano_vig,
    max_semana_vigente = se_vig,
    semanas_em_revisao = c(se_rev_ini, se_vig),
    total_notificacoes = sum(base$residente & base$ano_ref %in% anos),
    populacao_referencia = pop_de(ano_vig),
    fonte_populacao = pop_tab$fonte[pop_tab$ano == ano_vig][1],
    serie_historica = paste0(min(anos), "–", max(anos)),
    canal_anos_base = cfg$canal_anos_base,
    canal_multiplicador_dp = cfg$canal_multiplicador_dp,
    notas = c(
      "Dados de residentes em Belém, por semana epidemiológica de início dos sintomas.",
      "Casos prováveis = notificados exceto descartados (padrão Ministério da Saúde).",
      "Incidência = casos prováveis / população x 100 mil. Letalidade = óbitos por dengue / casos prováveis x 100.",
      "Dados preliminares, sujeitos a revisão; as semanas mais recentes ainda recebem notificações."
    )
  )

  list(
    versao_formato = 2,
    meta = meta,
    anos_disponiveis = anos,
    kpis = kpis,
    serie_semanal = serie,
    canal_endemico = canal,
    bairros = bairros,
    bairros_nao_mapeados = nao_mapeados,
    distritos = distr,
    sexo = sexo,
    classificacao = classificacao,
    evolucao = evolucao,
    sorotipo = sorotipo,
    mensal = mensal,
    unidades = unidades,
    piramide = piramide,
    raca_cor = raca,
    criterio = criterio,
    gravidade = gravidade,
    ranking_unidades = rk,
    qualidade = qualidade
  )
}
