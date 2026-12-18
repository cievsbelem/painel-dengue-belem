# ==============================================================================
# SCRIPT ANTIGO (substituído em 18/12/2026)
# O JSON do site agora é gerado por 'atualizar_painel.R' (formato v2, com
# indicadores de residentes por semana de início dos sintomas).
# Rodar a versão antiga quebraria o site, por isso ela foi desativada.
# A versão anterior está no histórico do Git.
# ==============================================================================
message("exportar_dados_web.R foi substituido por atualizar_painel.R. Executando o novo fluxo...")
source("atualizar_painel.R", encoding = "UTF-8")
