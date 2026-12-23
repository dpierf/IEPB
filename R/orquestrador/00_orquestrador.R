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

source(here('R', 'comum', 'comum.R'),     encoding = 'UTF-8', local = TRUE)
source(here('R', 'comum', 'catalogos.R'), encoding = 'UTF-8', local = TRUE)
source(here('R', 'comum', 'relatorio.R'), encoding = 'UTF-8', local = TRUE)

DIR_COLETA        <- here('R', 'coleta')
DIR_PROCESSAMENTO <- here('R', 'processamento')
DIR_RAW           <- here('data', 'raw')
DIR_PROCESSADOS   <- here('data', 'processed')
DIR_EDICOES       <- here('data', 'edicoes')
DIR_LOGS          <- here('logs')
DIR_CACHE_RAIZ    <- here('data', 'raw', 'input')
DIR_CONFIG        <- here('config')

ETAPAS_COLETA <- c(
  '01_credito.R', '02_inadimplencia.R', '03_beneficios.R',
  '04_saude.R', '05_trabalho.R', '06_servicos.R', '07_precos.R'
)

ETAPAS_PROCESSAMENTO <- c(
  '08_normalizacao.R', '09_indicador.R', '10_validacao.R', '11_visualizacao.R',
  '12_painel.R'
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

# Traduz o 0 do YAML para o(s) ano(s) corrente(s). De janeiro a junho inclui o ano anterior:
# as fontes publicam com atraso, e os últimos meses dele ainda estão chegando.
resolver_anos <- function(anos, hoje = Sys.Date()) {
  if (length(anos) == 0) return(integer(0))
  ano_atual <- as.integer(format(hoje, '%Y'))
  mes_atual <- as.integer(format(hoje, '%m'))
  correntes <- if (mes_atual <= 6L) c(ano_atual - 1L, ano_atual) else ano_atual

  anos <- as.integer(unlist(anos))
  sort(unique(c(anos[anos != 0L], if (0L %in% anos) correntes)))
}


# --- Cache --------------------------------------------------------------------

# Renomeia caches para '.rds.revisao', forçando nova busca sem perder a versão atual
separar_caches <- function(arquivos) {
  if (length(arquivos) == 0) return(invisible(0L))
  file.rename(arquivos, paste0(arquivos, '.revisao'))
  invisible(length(arquivos))
}

# Devolve ao lugar os caches separados cuja nova busca não deu certo
restaurar_cache_revisao <- function() {
  separados <- list.files(DIR_CACHE_RAIZ, pattern = '\\.rds\\.revisao$', full.names = TRUE, recursive = TRUE)
  if (length(separados) == 0) return(invisible(0L))

  originais <- sub('\\.revisao$', '', separados)
  refeitos  <- file.exists(originais)
  file.remove(separados[refeitos])
  file.rename(separados[!refeitos], originais[!refeitos])
  message('[ANOS_REVISAR] Cache: ', sum(refeitos), ' arquivo(s) atualizado(s), ',
          sum(!refeitos), ' mantido(s) da versao anterior (nova busca nao trouxe dado)')
  invisible(sum(!refeitos))
}

# Varre as subpastas de 'data/raw/input/' e separa (sem apagar) os caches .rds com ano no
# nome; 'restaurar_cache_revisao()' conclui a troca depois da coleta
limpar_cache_revisao <- function(anos_validos) {
  if (length(anos_validos) == 0) return(invisible(NULL))
  message('\n[ANOS_REVISAR] Separando cache de: ', paste(anos_validos, collapse = ', '))

  # O ano pode vir seguido do mês: '2024', '202405' e '2024_02' são todos de 2024
  padrao <- paste0('(^|[^0-9])(', paste(anos_validos, collapse = '|'), ')([0-9]{2})?([^0-9]|$)')
  total  <- 0L
  for (pasta in list.dirs(DIR_CACHE_RAIZ, full.names = TRUE, recursive = FALSE)) {
    arquivos <- list.files(pasta, pattern = '\\.rds$', full.names = TRUE)
    alvo     <- arquivos[grepl(padrao, basename(arquivos))]
    if (length(alvo) > 0) {
      separar_caches(alvo)
      message('  ', basename(pasta), ': ', length(alvo), ' arquivo(s) a refazer')
      total <- total + length(alvo)
    }
  }
  if (total == 0) message('  Nenhum arquivo de cache encontrado para esses anos')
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


# --- Execução dos scripts -----------------------------------------------------

# Roda um script como subprocesso, com o mesmo R desta sessão. Devolve OK, PARCIAL ou FALHA
rodar_script <- function(caminho, dir_log, parar_se_falhar = TRUE) {
  inicio   <- Sys.time()
  nome     <- basename(caminho)
  log_path <- file.path(dir_log, paste0(tools::file_path_sans_ext(nome), '.log'))

  message('\n========================================')
  message('[', format(inicio, '%H:%M:%S'), '] Iniciando: ', nome)
  message('========================================')

  codigo <- tryCatch(
    system2(file.path(R.home('bin'), 'Rscript'), shQuote(caminho), stdout = log_path, stderr = log_path),
    error = function(e) {
      warning('[ERRO] Falha ao invocar Rscript para ', nome, ': ', conditionMessage(e))
      1L
    }
  )

  minutos <- round(as.numeric(difftime(Sys.time(), inicio, units = 'mins')), 1)
  status  <- if (identical(codigo, 0L)) 'OK' else if (identical(codigo, STATUS_PARCIAL)) 'PARCIAL' else 'FALHA'

  if (status == 'FALHA') {
    msg <- paste0('[FALHA] ', nome, ' terminou com codigo ', codigo, ' (', minutos, ' min); ver ', log_path)
    if (parar_se_falhar) stop(msg)
    warning(msg)
  } else {
    message('[', status, '] ', nome, ' em ', minutos, ' min',
            if (status == 'PARCIAL') paste0(': ha series em atraso, ver ', log_path))
  }

  data.frame(script = nome, status = status, minutos = minutos)
}


# --- Função principal ---------------------------------------------------------

executar_pipeline <- function(cfg) {

  inicio    <- Sys.time()
  dir_log   <- file.path(DIR_LOGS, format(inicio, '%Y-%m-%d_%H%M%S'))
  dir.create(dir_log, showWarnings = FALSE, recursive = TRUE)

  etapas    <- NULL
  catalogos <- NULL

  Sys.setenv(
    IEPB_JANELA_MOVEL        = as.character(cfg$janela_movel_meses  %||% 30),
    IEPB_METODO_AREA         = cfg$metodo_area %||% 'media',
    IEPB_COBERTURA_MINIMA    = as.character(cfg$cobertura_minima    %||% 0.7),
    IEPB_DIAS_VALIDADE_CACHE = as.character(cfg$dias_validade_cache %||% 25)
  )

  ## --- Fase 1: Coleta (01-07) — independentes, nao-bloqueante ----------------

  if (isTRUE(cfg$rodar_coleta)) {
    message('\n### FASE 1: COLETA (01-07) ###')

    restaurar_cache_revisao()   # sobras de uma execucao interrompida
    on.exit(restaurar_cache_revisao(), add = TRUE)

    if (!isFALSE(cfg$atualizar_catalogos)) {
      catalogos <- atualizar_catalogos(DIR_CONFIG, separar_cache = function(prefixos) {
        alvo <- file.path(DIR_CACHE_RAIZ, '03_beneficios', paste0(prefixos, '.rds'))
        separar_caches(alvo[file.exists(alvo)])
      })
    }

    # ~ e [] significam "nada"; 0 e [0], o(s) ano(s) corrente(s)
    anos_validos <- filtrar_anos_validos(resolver_anos(cfg$anos_revisar))
    data_config  <- if (!is.null(cfg$ano_reprocessamento)) {
      paste0(min(resolver_anos(cfg$ano_reprocessamento)), '-01-01')
    }
    data_efetiva <- calcular_data_reprocessamento_efetiva(data_config, anos_validos)

    limpar_cache_revisao(anos_validos)

    if (is.null(data_efetiva)) {
      Sys.unsetenv('IEPB_DATA_INICIO')
      message('[REPROCESSAMENTO] Historico completo de cada fonte')
    } else {
      Sys.setenv(IEPB_DATA_INICIO = data_efetiva)
      message('[REPROCESSAMENTO] Periodo: a partir de ', data_efetiva, ' (o historico anterior e preservado)')
    }

    etapas <- map(ETAPAS_COLETA, ~ rodar_script(file.path(DIR_COLETA, .x), dir_log, parar_se_falhar = FALSE)) |>
      list_rbind()
    restaurar_cache_revisao()
  } else {
    message('[SKIP] Fase de coleta pulada (rodar_coleta: false) — usando CSVs existentes em data/raw/')
  }

  ## --- Checagem: os CSVs brutos precisam existir antes do 08 -----------------
  esperados <- unique(carregar_indicadores()$arquivo)
  faltando  <- esperados[!file.exists(file.path(DIR_RAW, esperados))]
  if (length(faltando) > 0) {
    stop('[ERRO] Arquivos ausentes em data/raw/: ', paste(faltando, collapse = ', '),
         '. Rode com rodar_coleta: true, ou veja os logs em ', dir_log)
  }

  ## --- Fase 2: Processamento (08-12) — sequencial, bloqueante ----------------
  message('\n### FASE 2: PROCESSAMENTO (08-12) ###')

  for (script in ETAPAS_PROCESSAMENTO) {
    etapas <- rbind(etapas, rodar_script(file.path(DIR_PROCESSAMENTO, script), dir_log, parar_se_falhar = TRUE))
  }

  ## --- Encerramento: edição guardada e relatório -----------------------------
  comparacao <- guardar_edicao(file.path(DIR_PROCESSADOS, 'iepb_final.csv'), DIR_EDICOES)
  relatorio  <- file.path(dir_log, 'relatorio.md')
  escrever_relatorio(relatorio, etapas, comparacao, catalogos, dir_raw = DIR_RAW,
                     arquivo_final = file.path(DIR_PROCESSADOS, 'iepb_final.csv'), inicio = inicio)

  message('\n========================================')
  message('[PIPELINE COMPLETO] em ', round(as.numeric(difftime(Sys.time(), inicio, units = 'mins')), 1), ' min')
  message('Relatorio e logs: ', dir_log)
  message('========================================')

  invisible(etapas)
}
