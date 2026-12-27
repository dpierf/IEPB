# ============================================================================ #
# IEPB: Execução de pipeline completo                                          #
#                                                                              #
# Para configurar uma execução, edite config/pipeline.yml — não este arquivo.  #
# ============================================================================ #

# Chamando pacotes e YML
library(config)
library(here)

cfg <- config::get(file = here('config', 'pipeline.yml'))

# A rotina mensal do GitHub sempre coleta, seja qual for o valor no YAML
if (Sys.getenv('IEPB_RODAR_COLETA') == 'sim') cfg$rodar_coleta <- TRUE
if (Sys.getenv('IEPB_RODAR_REGIONAL') == 'sim') cfg$rodar_regional <- TRUE

# Isolando funções/constantes do orquestrador num ambiente próprio
if ('orquestrador_iepb' %in% search()) {
  detach('orquestrador_iepb', character.only = TRUE)
}

orquestrador_env <- new.env(parent = .GlobalEnv)
source(here('R', 'orquestrador', '00_orquestrador.R'), local = orquestrador_env)
attach(orquestrador_env, name = 'orquestrador_iepb', warn.conflicts = FALSE)

# Mostrando os parâmetros do YML
mostrar_configuracao(cfg)

# Executando o pipeline
executar_pipeline(cfg)
