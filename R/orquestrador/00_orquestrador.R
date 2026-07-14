# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                   Orquestrador do Pipeline: Lógica Interna                   #
#                                                                              #
# ============================================================================ #

# --- Pacotes e Configuração ---------------------------------------------------

library(here)
library(purrr)

DIR_COLETA        <- here('R', 'coleta')
DIR_PROCESSAMENTO <- here('R', 'processamento')
DIR_RAW           <- here('data', 'raw')
DIR_LOG           <- here('logs')
DIR_CACHE_RAIZ    <- here('data', 'raw', 'input')
dir.create(DIR_LOG, showWarnings = FALSE, recursive = TRUE)

ETAPAS_COLETA <- c(
  '01_credito.R', '02_inadimplencia.R', '03_beneficios.R',
  '04_saude.R', '05_trabalho.R', '06_servicos.R', '07_precos.R'
)

ETAPAS_PROCESSAMENTO <- c(
  '08_normalizacao.R', '09_indicador.R', '10_validacao.R', '11_visualizacao.R'
)

ARQUIVOS_RAW_ESPERADOS <- c(
  'raw_grupo1_credito.csv',    'raw_grupo2_inadimplencia.csv',
  'raw_grupo3_beneficios.csv', 'raw_grupo4_saude.csv',
  'raw_grupo5_trabalho.csv',   'raw_grupo6_servicos.csv',
  'raw_grupo7_custos.csv'
)

# Catalogos de entrada manual (precisam ser atualizados manualmente pelo usuario)
CONFIG_ARQUIVOS <- c(
  beps_catalogo        = here('config', 'beps_catalogo.csv'),
  indeferidos_catalogo = here('config', 'indeferidos_catalogo.csv'),
  icsap_cids           = here('config', 'icsap_cids.csv')
)


# --- Utilitários --------------------------------------------------------------

# Valida anos, descartando entradas no futuro
filtrar_anos_validos <- function(anos) {
  if (length(anos) == 0) return(integer(0))
  ano_atual <- as.integer(format(Sys.Date(), '%Y'))
  futuros   <- anos[anos > ano_atual]
  if (length(futuros) > 0) {
    warning('[ANOS_REVISAR] Ano(s) no futuro ignorado(s): ', paste(futuros, collapse = ', '))
  }
  as.integer(setdiff(anos, futuros))
}

# Alerta sobre catálogos desatualizados
verificar_configs <- function(limite_dias) {
  existentes <- CONFIG_ARQUIVOS[file.exists(CONFIG_ARQUIVOS)]
  faltando   <- setdiff(names(CONFIG_ARQUIVOS), names(existentes))
  
  if (length(faltando) > 0) {
    stop('[ERRO] Catalogo(s) de config ausente(s): ', paste(faltando, collapse = ', '))
  }
  
  info <- file.info(existentes)
  dias <- as.numeric(difftime(Sys.time(), info$mtime, units = 'days'))
  
  message('\n[CONFIG] Última modificação dos catálogos:')
  for (i in seq_along(existentes)) {
    message(
      '  ', names(existentes)[i], ': ', format(info$mtime[i], '%d/%m/%Y'),
      ' (', round(dias[i]), ' dias atrás)'
    )
  }
  
  desatualizados <- names(existentes)[dias > limite_dias]
  
  if (length(desatualizados) > 0) {
    warning(
      '[ATENCAO] Catalogo(s) sem atualizacao ha mais de ', limite_dias, ' dias: ',
      paste(desatualizados, collapse = ', '),
      '. Beneficios/indeferidos ou causas evitaveis (ICSAP) para meses recentes podem ',
      'ficar incompletos se o catalogo nao tiver entradas correspondentes.'
    )
    if (interactive()) {
      resposta <- readline('Os catálogos estão atualizados e você quer prosseguir mesmo assim? (s/n): ')
      if (!tolower(resposta) %in% c('s', 'sim', 'y', 'yes')) {
        stop('[ABORTADO] Pipeline interrompido para atualizacao manual dos catalogos em config/.')
      }
    } else {
      warning('[AVISO] Sessao nao-interativa: prosseguindo apesar do alerta. Revise os catalogos manualmente.')
    }
  }
}

# Imprime a configuração ativa no console, para conferência antes de rodar
# (útil especialmente para quem não quer abrir o YAML para confirmar valores)
mostrar_configuracao <- function(cfg, campos_lista = c('anos_revisar')) {
  message('\n### Configuração ativa (config/pipeline.yml) ###')
  for (nome in names(cfg)) {
    valor <- cfg[[nome]]
    valor_txt <- if (is.null(valor) || length(valor) == 0) {
      '[]'
    } else if (nome %in% campos_lista || length(valor) > 1) {
      paste0('[', paste(valor, collapse = ', '), ']')
    } else {
      as.character(valor)
    }
    message('  ', nome, ': ', valor_txt)
  }
  message('')
  message('Caso precise mudar os parâmetros, abra o arquivo')
  message('')
}

# Varre todas as subpastas de 'data/raw/input/' e apaga qualquer cache .rds com ano no nome
limpar_cache_revisao <- function(anos_validos) {
  if (length(anos_validos) == 0) return(invisible(NULL))
  
  subpastas <- list.dirs(DIR_CACHE_RAIZ, full.names = TRUE, recursive = FALSE)
  message('\n[ANOS_REVISAR] Limpando cache para: ', paste(anos_validos, collapse = ', '))
  
  total_geral <- 0L
  for (pasta in subpastas) {
    arquivos <- list.files(pasta, pattern = '\\.rds$', full.names = TRUE)
    if (length(arquivos) == 0) next
    
    padrao <- paste0('(^|[^0-9])(', paste(anos_validos, collapse = '|'), ')([^0-9]|$)')
    alvo   <- arquivos[grepl(padrao, basename(arquivos))]
    
    if (length(alvo) > 0) {
      file.remove(alvo)
      message('  ', basename(pasta), ': ', length(alvo), ' arquivo(s) removido(s)')
      total_geral <- total_geral + length(alvo)
    }
  }
  
  if (total_geral == 0) {
    message('  Nenhum arquivo de cache encontrado para esses anos (primeira execucao, ou ja limpo)')
  }
  invisible(NULL)
}

# Deriva o piso efetivo de data_reprocessamento a partir de anos_revisar
calcular_data_reprocessamento_efetiva <- function(data_config, anos_validos) {
  candidatos <- as.Date(character(0))
  if (!is.null(data_config) && !is.na(data_config)) candidatos <- c(candidatos, as.Date(data_config))
  if (length(anos_validos) > 0) candidatos <- c(candidatos, as.Date(paste0(min(anos_validos), '-01-01')))
  if (length(candidatos) == 0) return(NULL)
  as.character(min(candidatos))
}

# Rodando cada script (01 a 07) como subprocesso Rscript
rodar_script <- function(caminho, parar_se_falhar = TRUE) {
  inicio <- Sys.time()
  nome   <- basename(caminho)
  log_path <- file.path(DIR_LOG, paste0(tools::file_path_sans_ext(nome), '.log'))
  
  message('\n========================================')
  message('[', format(inicio, '%H:%M:%S'), '] Iniciando: ', nome)
  message('========================================')
  
  codigo <- tryCatch(
    system2(
      'Rscript', shQuote(caminho),
      stdout = log_path, stderr = log_path
    ),
    error = function(e) {
      warning('[ERRO] Falha ao invocar Rscript para ', nome, ': ', conditionMessage(e))
      1L
    }
  )
  
  duracao <- round(difftime(Sys.time(), inicio, units = 'mins'), 1)
  
  if (!identical(codigo, 0L)) {
    msg <- paste0(
      '[FALHA] ', nome, ' terminou com codigo ', codigo,
      ' (', duracao, ' min) — ver log em ', log_path
    )
    if (parar_se_falhar) stop(msg) else { warning(msg); return(FALSE) }
  }
  
  message('[OK] ', nome, ' concluido em ', duracao, ' min')
  TRUE
}


# --- Função principal ---------------------------------------------------------

executar_pipeline <- function(cfg) {
  
  ano_atual <- as.integer(format(Sys.Date(), '%Y'))

  # 0 -> ano atual; ~ e [] continuam significando "nada" (ja tratado
  # pelas funcoes existentes, sem mudanca)
  resolver_ano <- function(ano) {
    if (is.null(ano)) return(NULL)
    ano <- as.integer(ano)
    if (identical(ano, 0L)) ano_atual else ano
  }
  
  ano_reprocessamento_resolvido <- resolver_ano(cfg$ano_reprocessamento)

  anos_revisar_resolvido <- if (length(cfg$anos_revisar) == 0) {
    integer(0)
  } else {
    vapply(cfg$anos_revisar, resolver_ano, integer(1))
  }

  anos_validos <- filtrar_anos_validos(anos_revisar_resolvido)
  
  data_reprocessamento_config <- if (!is.null(ano_reprocessamento_resolvido)) {
    paste0(ano_reprocessamento_resolvido, '-01-01')
  } else {
    NULL
  }
  
  ## --- Fase 1: Coleta (01-07) — independentes, nao-bloqueante ----------------
  
  # Definindo janela móvel para criação do indicador
  Sys.setenv(IEPB_JANELA_MOVEL = as.character(cfg$janela_movel_meses %||% 30))
  
  if (isTRUE(cfg$rodar_coleta)) {
    message('\n### FASE 1: COLETA (01-07) ###')
    
    verificar_configs(cfg$limite_dias_config)
    
    limpar_cache_revisao(anos_validos)
    
    data_reprocessamento_efetiva <- calcular_data_reprocessamento_efetiva(
      data_reprocessamento_config, anos_validos
    )
    
    if (!is.null(data_reprocessamento_efetiva)) {
      if (!is.null(data_reprocessamento_config) && !is.na(data_reprocessamento_config) &&
          data_reprocessamento_efetiva != data_reprocessamento_config) {
        message(
          '[REPROCESSAMENTO] ano_reprocessamento ajustado — piso agora e ', data_reprocessamento_efetiva,
          ' (derivado de anos_revisar = ', paste(anos_validos, collapse = ', '), ')'
        )
      }
      Sys.setenv(IEPB_DATA_INICIO = data_reprocessamento_efetiva)
      message('[REPROCESSAMENTO] Periodo: a partir de ', data_reprocessamento_efetiva,
              ' (historico anterior sera preservado via merge, nos scripts que ja suportam isso)')
      
      ano_efetivo <- as.integer(format(as.Date(data_reprocessamento_efetiva), '%Y'))
      ano_atual   <- as.integer(format(Sys.Date(), '%Y'))
      if (ano_atual - ano_efetivo < 2) {
        message(
          '[LEMBRETE] Saude (SIH/SINASC/SIM) tem defasagem de 3/12/24 meses. ',
          'Se o objetivo inclui captar revisoes recentes nesses sistemas, ',
          'considere uma data de reprocessamento cobrindo pelo menos ', ano_atual - 2, '-01-01.'
        )
      }
    } else {
      Sys.unsetenv('IEPB_DATA_INICIO')
    }
    
    Sys.setenv(IEPB_DIAS_VALIDADE_CACHE = as.character(cfg$dias_validade_cache %||% 25))

    resultados_coleta <- map_lgl(
      ETAPAS_COLETA,
      ~ rodar_script(file.path(DIR_COLETA, .x), parar_se_falhar = FALSE)
    )
    names(resultados_coleta) <- ETAPAS_COLETA
    
    if (any(!resultados_coleta)) {
      falhas <- names(resultados_coleta)[!resultados_coleta]
      warning(
        '[AVISO] ', length(falhas), ' script(s) de coleta falharam (nao bloqueante): ',
        paste(falhas, collapse = ', '),
        '. Verifique os logs em ', DIR_LOG,
        '. Se o CSV correspondente ja existir de uma execucao anterior, ',
        'o pipeline pode prosseguir com o dado existente.'
      )
    }
  } else {
    message('[SKIP] Fase de coleta pulada (rodar_coleta: false) — usando CSVs existentes em data/raw/')
  }
  
  ## --- Checagem: os 7 raw CSVs precisam existir antes do 08 ------------------
  raw_faltando <- ARQUIVOS_RAW_ESPERADOS[
    !file.exists(file.path(DIR_RAW, ARQUIVOS_RAW_ESPERADOS))
  ]
  
  if (length(raw_faltando) > 0) {
    stop(
      '[ERRO] Arquivos raw ausentes em data/raw/: ', paste(raw_faltando, collapse = ', '),
      '. Rode com rodar_coleta: true, ou verifique se a coleta falhou silenciosamente.'
    )
  }
  
  ## --- Fase 2: Processamento (08-11) — sequencial, bloqueante ----------------
  message('\n### FASE 2: PROCESSAMENTO (08-11) ###')
  
  inicio_pipeline <- Sys.time()
  
  for (script in ETAPAS_PROCESSAMENTO) {
    rodar_script(file.path(DIR_PROCESSAMENTO, script), parar_se_falhar = TRUE)
  }
  
  duracao_total <- round(difftime(Sys.time(), inicio_pipeline, units = 'mins'), 1)
  
  message('\n========================================')
  message('[PIPELINE COMPLETO] Processamento (08-11) em ', duracao_total, ' min')
  message('Logs disponiveis em: ', DIR_LOG)
  message('========================================')
  
  invisible(NULL)
}