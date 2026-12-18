# ==============================================================================
# CONFIGURAÇÃO DO PAINEL DA DENGUE — BELÉM / SESMA / CIEVS
# Edite apenas este arquivo para mudar parâmetros. Não é preciso mexer no código.
# ==============================================================================

CONFIG <- list(
  # Código IBGE (6 dígitos, padrão SINAN) do município de residência
  cod_municipio = "150140",
  nome_municipio = "Belém - PA",

  # Pasta onde se colocam os DBF exportados do SINAN (um arquivo por ano de notificação;
  # quando houver mais de um arquivo do mesmo ano, o mais recente é usado)
  pasta_dbf = "dados",

  # Base padronizada por ano (sem nome, endereço ou telefone). Fica dentro de 'dados/',
  # que é bloqueada pelo .gitignore e NUNCA vai para o GitHub.
  pasta_base = file.path("dados", "base"),

  # Tabela de população por ano (ano;populacao;fonte). Atualize quando sair nova estimativa.
  arquivo_populacao = file.path("config", "populacao_belem.csv"),

  # Canal endêmico: anos de referência e método (validar com a área técnica do agravo)
  canal_anos_base = c(2015, 2016, 2017, 2018, 2019, 2022, 2023),
  canal_multiplicador_dp = 1.96,

  # Quantas semanas mais recentes são marcadas como "dados sujeitos a revisão"
  semanas_em_revisao = 4,

  # Trava de segurança: interrompe se um ano novo tiver menos registros que esta
  # fração do que já existia na base (evita sobrescrever o ano com um arquivo parcial)
  limite_queda_registros = 0.90,

  # Prazo de encerramento oportuno da investigação (dias)
  prazo_encerramento_dias = 60
)
