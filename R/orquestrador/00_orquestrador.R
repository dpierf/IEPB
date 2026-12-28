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
DIR_PAINEL        <- here('docs')

ETAPAS_COLETA <- c(
  '01_credito.R', '02_inadimplencia.R', '03_beneficios.R',
  '04_saude.R', '05_trabalho.R', '06_servicos.R', '07_precos.R'
)

ETAPAS_PROCESSAMENTO <- c(
  '08_normalizacao.R', '09_indicador.R', '10_validacao.R', '11_visualizacao.R',
  '12_painel.R'
)

# Índice das 9 regiões: roda depois do nacional e nunca o interrompe
COLETA_REGIONAL        <- '13_coleta_uf.R'
PROCESSAMENTO_REGIONAL <- c(
  '14_regional_agregacao.R', '15_regional_indice.R', '16_regional_validacao.R',
  '17_painel_regional.R'
)

# Complementos: cada um roda por conta própria, no fim, e nunca interrompe os índices nem os outros.
# Os que usam o regional só rodam sobre uma edição nova dele
COMPLEMENTOS <- list(
  contrastes   = list(script = '18_contrastes.R',   usa_regional = TRUE,
                      arquivos = c('data/processed/contrastes.csv', 'docs/dados_contrastes.js', 'docs/iepb_contrastes.csv')),
  contribuicao = list(script = '19_contribuicao.R', usa_regional = TRUE,
                      arquivos = c('data/processed/regional_contribuicao.csv', 'docs/dados_contribuicao.js', 'docs/iepb_contribuicao.csv')),
  catalogo     = list(script = '20_catalogo.R',     usa_regional = FALSE, arquivos = 'data/catalogo.csv')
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

# Início da janela de releitura: os últimos N meses fechados, mais o mês em curso. É móvel,
# e não por ano do calendário, para a releitura ser igual em qualquer época do ano.
inicio_janela <- function(meses, hoje = Sys.Date()) {
  if (is.null(meses) || length(meses) == 0 || is.na(meses)) return(NULL)
  if (!is.numeric(meses) || meses < 1) stop('[ERRO] meses_revisar deve ser um numero a partir de 1, ou ~')
  seq(as.Date(format(hoje, '%Y-%m-01')), length.out = 2, by = paste0('-', as.integer(meses), ' months'))[2]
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
  message('[RELEITURA] Cache: ', sum(refeitos), ' arquivo(s) atualizado(s), ',
          sum(!refeitos), ' mantido(s) da versao anterior (nova busca nao trouxe dado)')
  invisible(sum(!refeitos))
}

# Quais caches cobrem o período a reler? O nome traz o ano e, às vezes, o mês: 'beps_202607'
# entra se 07/2026 estiver na janela; 'scr_2026' e 'glp_2026_01', se o ano estiver
caches_a_reler <- function(nomes, inicio = NULL, anos = integer(0)) {
  partes  <- regmatches(nomes, regexec('(?:^|[^0-9])(20[0-9]{2})(0[1-9]|1[0-2])?(?:[^0-9]|$)', nomes, perl = TRUE))
  ano     <- vapply(partes, function(p) if (length(p) == 3) as.integer(p[2]) else NA_integer_, integer(1))
  mes     <- vapply(partes, function(p) if (length(p) == 3 && nzchar(p[3])) as.integer(p[3]) else 12L, integer(1))
  na_janela <- if (is.null(inicio)) FALSE else
    ano * 100L + mes >= as.integer(format(inicio, '%Y%m'))
  !is.na(ano) & (na_janela | ano %in% anos)
}

# Varre as subpastas de 'data/raw/input/' e separa (sem apagar) os caches .rds do período; 'restaurar_cache_revisao()' conclui a troca depois da coleta
# (os do CAGED só entram com caged_refazer: true, porque aqueles arquivos não são revisados)
limpar_cache_revisao <- function(inicio = NULL, anos = integer(0), incluir_caged = FALSE) {
  if (is.null(inicio) && length(anos) == 0) return(invisible(NULL))
  message('\n[RELEITURA] Separando cache',
          if (!is.null(inicio)) paste0(' desde ', format(inicio, '%m/%Y')),
          if (length(anos) > 0) paste0(' e dos anos ', paste(anos, collapse = ', ')))

  total  <- 0L
  for (pasta in list.dirs(DIR_CACHE_RAIZ, full.names = TRUE, recursive = FALSE)) {
    arquivos <- list.files(pasta, pattern = '\\.rds$', full.names = TRUE)
    alvo     <- arquivos[caches_a_reler(basename(arquivos), inicio, anos)]
    if (!incluir_caged) alvo <- alvo[!grepl('^caged_', basename(alvo))]
    if (length(alvo) > 0) {
      separar_caches(alvo)
      message('  ', basename(pasta), ': ', length(alvo), ' arquivo(s) a refazer')
      total <- total + length(alvo)
    }
  }
  if (total == 0) message('  Nenhum arquivo de cache encontrado para o periodo')
  invisible(NULL)
}

# Desde quando buscar: o mais antigo entre a janela de releitura e os anos pedidos no YAML.
# NULL (nada configurado) significa o histórico completo de cada fonte.
data_inicial_busca <- function(inicio, anos) {
  candidatos <- c(inicio, if (length(anos) > 0) as.Date(paste0(min(anos), '-01-01')))
  if (length(candidatos) == 0) NULL else as.character(min(candidatos))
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


# --- Índice regional e complementos -------------------------------------------

# Resultados publicados do índice regional, que voltam ao lugar se algo falhar
arquivos_regionais <- function() {
  c(file.path(DIR_PROCESSADOS, c('regional_series.csv', 'regional_iepb.csv', 'regional_areas.csv', 'regional_validacao.csv')),
    file.path(DIR_PAINEL, c('dados_regional.js', 'iepb_regional.csv')))
}

# Roda um conjunto de scripts inteiro ou nenhum: se um não terminar OK, os seguintes são pulados
# e a edição anterior é restaurada. O status 'MANTIDO' avisa sem bloquear a publicação do resto.
executar_opcional <- function(scripts, dir_log, rodar, arquivos, aviso) {
  reserva <- tempfile('reserva_')
  dir.create(reserva)
  on.exit(unlink(reserva, recursive = TRUE), add = TRUE)
  havia <- file.exists(arquivos)
  file.copy(arquivos[havia], reserva)

  etapas <- NULL
  for (script in scripts) {
    etapa  <- tryCatch(rodar(script, dir_log, parar_se_falhar = FALSE),
                       error = function(e) data.frame(script = basename(script), status = 'FALHA', minutos = 0))
    etapas <- rbind(etapas, etapa)
    if (etapa$status != 'OK') {
      etapas$status[nrow(etapas)] <- 'MANTIDO'
      unlink(arquivos[!havia])
      file.copy(file.path(reserva, basename(arquivos[havia])), arquivos[havia], overwrite = TRUE)
      warning(basename(script), ' nao terminou bem: ', aviso, call. = FALSE)
      break
    }
  }
  etapas
}

executar_regional <- function(dir_log, coletar, rodar = rodar_script, arquivos = arquivos_regionais()) {
  message('\n### FASE 3: ÍNDICE REGIONAL (13-17) ###')
  scripts <- c(if (coletar) file.path(DIR_COLETA, COLETA_REGIONAL), file.path(DIR_PROCESSAMENTO, PROCESSAMENTO_REGIONAL))
  executar_opcional(scripts, dir_log, rodar, arquivos, 'mantida a edicao regional anterior. O indice nacional nao foi afetado.')
}

# regional: etapas do regional nesta execução, ou NULL se ele não rodou. Quem depende dele fica na
# edição anterior quando ele não foi atualizado
executar_complementos <- function(dir_log, regional, rodar = rodar_script, complementos = COMPLEMENTOS, raiz = here()) {
  message('\n### FASE 4: COMPLEMENTOS (18-20) ###')
  regional_novo <- !is.null(regional) && all(regional$status == 'OK')
  etapas <- NULL
  for (k in complementos) {
    if (k$usa_regional && !regional_novo) {
      message('[SKIP] ', k$script, ': o indice regional nao foi atualizado; mantida a edicao anterior')
      next
    }
    etapas <- rbind(etapas, executar_opcional(file.path(DIR_PROCESSAMENTO, k$script), dir_log, rodar, file.path(raiz, k$arquivos),
                                              'mantida a edicao anterior. Os indices nacional e regional nao foram afetados.'))
  }
  etapas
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
    IEPB_CAGED_REFAZER       = if (isTRUE(cfg$caged_refazer)) 'sim' else '',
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

    # ~ e [] significam "nada"
    janela       <- inicio_janela(cfg$meses_revisar)
    anos_validos <- filtrar_anos_validos(as.integer(unlist(cfg$anos_revisar)))
    data_efetiva <- data_inicial_busca(janela, c(anos_validos, as.integer(unlist(cfg$ano_reprocessamento))))

    limpar_cache_revisao(janela, anos_validos, incluir_caged = isTRUE(cfg$caged_refazer))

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

  ## --- Fases 3 e 4: regional (13-17) e complementos (18-20) — não interrompem o nacional
  regional <- if (isTRUE(cfg$rodar_regional)) executar_regional(dir_log, coletar = isTRUE(cfg$rodar_coleta))
  etapas   <- rbind(etapas, regional, executar_complementos(dir_log, regional))

  ## --- Encerramento: edição guardada e relatório -----------------------------
  comparacao <- guardar_edicao(file.path(DIR_PROCESSADOS, 'iepb_final.csv'), DIR_EDICOES)
  relatorio  <- file.path(dir_log, 'relatorio.md')
  escrever_relatorio(relatorio, etapas, comparacao, catalogos, dir_raw = DIR_RAW,
                     arquivo_final = file.path(DIR_PROCESSADOS, 'iepb_final.csv'), inicio = inicio)

  readr::write_csv(etapas, file.path(dir_log, 'etapas.csv'))

  message('\n========================================')
  message('[PIPELINE COMPLETO] em ', round(as.numeric(difftime(Sys.time(), inicio, units = 'mins')), 1), ' min')
  message('Relatorio e logs: ', dir_log)
  message('========================================')

  invisible(etapas)
}
