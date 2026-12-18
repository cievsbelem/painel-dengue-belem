# ==============================================================================
# MIGRAÇÃO ÚNICA DA SÉRIE HISTÓRICA PARA A NOVA BASE POR ANO (dados/base/)
# ------------------------------------------------------------------------------
# Rodado uma única vez (dez/2026). Converte a base consolidada antiga
# (formato de 42 colunas, origem "historico_cisc") nos arquivos
# dados/base/ano_AAAA.rds, para os anos que NÃO têm DBF na pasta 'dados/'.
# Fonte usada: dados_historico_dengue.rds.bak de 21/11/2026, que é a última
# versão com todos os registros (a versão seguinte perdeu ~490 notificações
# por erro de desduplicação).
# Uso: Rscript migrar_historico.R <arquivo_legado.rds>
# ==============================================================================
args <- commandArgs(trailingOnly = TRUE)
arquivo <- if (length(args)) args[1] else "dados_historico_dengue.rds.bak"

source("config.R", encoding = "UTF-8")
source(file.path("R", "padronizacao.R"), encoding = "UTF-8")

bairros_oficiais <- carregar_bairros_oficiais("bairros_belem.geojson")
migrar_legado(arquivo, bairros_oficiais, CONFIG$pasta_base, CONFIG$cod_municipio)
