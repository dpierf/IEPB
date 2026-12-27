# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                           Grupo 02 - Inadimplência                           #
#                                                                              #
# ============================================================================ #

# --- Pacotes e Configuração ---------------------------------------------------

library(rbcb)
library(httr2)
library(tidyr)
library(dplyr)
library(readr)
library(purrr)
library(here)
library(data.table)

source(here('R', 'comum', 'comum.R'),    encoding = 'UTF-8')
source(here('R', 'comum', 'regional.R'), encoding = 'UTF-8')   # totais por UF, para o índice regional

DATA_INICIO   <- Sys.getenv('IEPB_DATA_INICIO', unset = '2003-01-01')
DATA_FIM      <- format(Sys.Date(), '%Y-%m-%d')
ARQUIVO_SAIDA <- here('data', 'raw', 'raw_grupo2_inadimplencia.csv')
URL_SCR_BASE  <- 'https://www.bcb.gov.br/pda/desig/'
ANOS_SCR      <- seq(max(2012L, as.integer(substr(DATA_INICIO, 1, 4))), as.integer(format(Sys.Date(), '%Y')))

DIR_CACHE <- here('data', 'raw', 'input', '02_inadimplencia')
dir.create(DIR_CACHE, showWarnings = FALSE, recursive = TRUE)


# BLOCO 1: BCB/SGS =============================================================

## --- Fontes de dados ---------------------------------------------------------

# Códigos SGS em config/indicadores.csv
series_bcb <- codigos_sgs('inadimplencia')


## --- Funções -----------------------------------------------------------------

coletar_bcb <- function(nome, codigo, inicio, fim) {
  tryCatch(
    {
      repetir(\() rbcb::get_series(code = codigo, start_date = inicio, end_date = fim)) |>
        rename(valor = 2) |>
        mutate(
          serie        = nome,
          codigo_serie = as.integer(codigo),
          area         = 'inadimplencia',
          fonte        = 'BCB'
        ) |>
        select(data = date, area, fonte, serie, codigo_serie, valor)
    },
    error = function(e) {
      warning('[AVISO] BCB/SGS ', codigo, ' (', nome, '): ', conditionMessage(e))
      NULL
    }
  )
}


## --- Coleta de dados ---------------------------------------------------------

dados_bcb <- imap(series_bcb, ~ coletar_bcb(.y, .x, DATA_INICIO, DATA_FIM)) |>
  compact() |>
  bind_rows() |>
  data.table()


# BLOCO 2: BCB/SCR.data ========================================================

## --- Funções -----------------------------------------------------------------

processar_scr_ano <- function(ano) {
  cache_path <- file.path(DIR_CACHE, paste0('scr_', ano, '.rds'))
  ano_atual  <- as.integer(format(Sys.Date(), '%Y'))
  
  # O ZIP anual do BCB é cumulativo. O cache só vale como definitivo se for de um
  # ano encerrado E já contiver dezembro; senão, um cache salvo durante o ano seria
  # tratado como completo após a virada.
  cache <- if (file.exists(cache_path)) readRDS(cache_path) else NULL
  if (ano < ano_atual && !is.null(cache) &&
      max(cache$data) >= as.Date(paste0(ano, '-12-01'))) {
    message('[SCR] Cache encontrado — ', ano)
    return(cache)
  }
  
  url     <- paste0(URL_SCR_BASE, 'scrdata_', ano, '.zip')
  arq_zip <- tempfile(fileext = '.zip')
  
  ok <- tryCatch(
    {
      httr2::request(url) |>
        httr2::req_timeout(300) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_perform(path = arq_zip)
      file.size(arq_zip) > 0
    },
    error = function(e) FALSE
  )
  
  if (!ok) {
    warning('[AVISO] SCR.data: nao baixado para ', ano, if (!is.null(cache)) ' (usando cache anterior)')
    return(cache)
  }
  
  tryCatch(
    {
      dir_temp <- file.path(tempdir(), paste0('scr_', ano))
      dir.create(dir_temp, showWarnings = FALSE)
      unzip(arq_zip, exdir = dir_temp)
      
      csvs <- list.files(dir_temp, pattern = 'scrdata_\\d{6}\\.csv$', full.names = TRUE)
      if (length(csvs) == 0) stop('Nenhum CSV mensal extraido do ZIP')
      
      message('[SCR] ', ano, ' — ', length(csvs), ' meses encontrados')
      
      por_uf    <- list()
      resultado <- map(csvs, function(csv) {
        anomes   <- regmatches(csv, regexpr('\\d{6}', csv)) # extrai YYYYMM do nome do arquivo
        data_ref <- as.Date(paste0(anomes, '01'), format = '%Y%m%d')
        
        bruto <- readr::read_delim(
          csv,
          delim          = ';',
          locale         = readr::locale(encoding = 'UTF-8', decimal_mark = ','),
          show_col_types = FALSE
        )
        por_uf[[anomes]] <<- sem_travar(resumir_scr(bruto, data_ref), paste('SCR', anomes))
        
        bruto |>
          filter(
            cliente == 'PF'
          ) |>
          summarise(
            carteira_ativa       = sum(carteira_ativa,       na.rm = TRUE),
            carteira_inadimplencia = sum(carteira_inadimplencia, na.rm = TRUE),
            ativo_problematico   = sum(ativo_problematico,   na.rm = TRUE)
          ) |>
          mutate(
            data                            = data_ref,
            scr_inadimplencia_pf_ratio      = carteira_inadimplencia / carteira_ativa,
            scr_ativo_problematico_pf_ratio = ativo_problematico     / carteira_ativa
          ) |>
          select(data, scr_inadimplencia_pf_ratio, scr_ativo_problematico_pf_ratio)
      }) |>
        bind_rows()
      
      saveRDS(resultado, cache_path)
      # Só guarda o ano por UF se todos os meses deram certo
      if (length(compact(por_uf)) == length(csvs)) {
        sem_travar(saveRDS(bind_rows(por_uf), file.path(DIR_CACHE, paste0('scr_uf_', ano, '.rds'))), paste('SCR', ano))
      }
      resultado
    },
    error = function(e) {
      warning('[AVISO] SCR.data ', ano, ': ', conditionMessage(e), if (!is.null(cache)) ' (usando cache anterior)')
      cache
    }
  )
}

## --- Coleta de dados ---------------------------------------------------------

dados_scr <- map(ANOS_SCR, processar_scr_ano) |>
  compact() |>
  bind_rows(tibble(data = as.Date(character()))) |>
  filter(data >= as.Date('2012-06-01'), data <= as.Date(DATA_FIM)) |>
  pivot_longer(
    cols      = starts_with('scr_'),
    names_to  = 'serie',
    values_to = 'valor'
  ) |>
  mutate(
    area         = 'inadimplencia',
    fonte        = 'BCB/SCR',
    codigo_serie = NA_integer_
  ) |>
  select(data, area, fonte, serie, codigo_serie, valor) |>
  data.table()


# CONSOLIDAÇÃO E GRAVAÇÃO ======================================================

dados_grupo02 <- bind_rows(dados_bcb, dados_scr)

dir.create(here('data', 'raw'), showWarnings = FALSE, recursive = TRUE)
merge_e_gravar(dados_grupo02, ARQUIVO_SAIDA)
encerrar_coleta(ARQUIVO_SAIDA)
