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

DATA_INICIO   <- Sys.getenv('IEPB_DATA_INICIO', unset = '2003-01-01')
DATA_FIM      <- format(Sys.Date(), '%Y-%m-%d')
ARQUIVO_SAIDA <- here('data', 'raw', 'raw_grupo2_inadimplencia.csv')
URL_SCR_BASE  <- 'https://www.bcb.gov.br/pda/desig/'
ANOS_SCR      <- seq(2012L, as.integer(format(Sys.Date(), '%Y')))

DIR_CACHE <- here('data', 'raw', 'input', '02_inadimplencia')
dir.create(DIR_CACHE, showWarnings = FALSE, recursive = TRUE)

# Faz merge com o CSV existente por chave (data, area, serie), substituindo
# apenas o período reprocessado — preserva o histórico fora desse período.
merge_e_gravar <- function(dados_novos, arquivo_saida) {
  if (!file.exists(arquivo_saida)) {
    write_csv(dados_novos, arquivo_saida)
    message('[GRAVACAO] Arquivo novo criado: ', nrow(dados_novos), ' linhas')
    return(invisible(dados_novos))
  }
  
  dados_antigos <- read_csv(arquivo_saida, show_col_types = FALSE)
  
  chave_nova <- dados_novos |> distinct(data, area, serie)
  
  dados_antigos_filtrados <- dados_antigos |>
    anti_join(chave_nova, by = c('data', 'area', 'serie'))
  
  dados_final <- bind_rows(dados_antigos_filtrados, dados_novos) |>
    arrange(area, serie, data)
  
  write_csv(dados_final, arquivo_saida)
  message(
    '[GRAVACAO] Merge concluido: ', nrow(dados_antigos_filtrados), ' linhas preservadas + ',
    nrow(dados_novos), ' linhas novas/atualizadas = ', nrow(dados_final), ' linhas totais'
  )
  invisible(dados_final)
}


# BLOCO 1: BCB/SGS =============================================================

## --- Fontes de dados ---------------------------------------------------------

series_bcb <- list(
  inadimplencia_cartao_rotativo_pf        = 21127L,
  inadimplencia_pessoal_nao_consignado_pf = 21114L,
  inadimplencia_cheque_especial_pf        = 21113L,
  inadimplencia_total_pf                  = 21112L,
  cheques_sem_fundo_quantidade            = 21130L
)


## --- Funções -----------------------------------------------------------------

coletar_bcb <- function(nome, codigo, inicio, fim) {
  tryCatch(
    {
      rbcb::get_series(code = codigo, start_date = inicio, end_date = fim) |>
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
  
  # So cacheia permanentemente anos fechados; o ano corrente e sempre
  # rebuscado, pois o ZIP anual do BCB é cumulativo (ganha meses novos
  # ao longo do ano).
  if (ano < ano_atual && file.exists(cache_path)) {
    message('[SCR] Cache encontrado — ', ano)
    return(readRDS(cache_path))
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
    warning('[AVISO] SCR.data: nao baixado para ', ano)
    return(NULL)
  }
  
  tryCatch(
    {
      dir_temp <- file.path(tempdir(), paste0('scr_', ano))
      dir.create(dir_temp, showWarnings = FALSE)
      unzip(arq_zip, exdir = dir_temp)
      
      csvs <- list.files(dir_temp, pattern = 'scrdata_\\d{6}\\.csv$', full.names = TRUE)
      if (length(csvs) == 0) stop('Nenhum CSV mensal extraido do ZIP')
      
      message('[SCR] ', ano, ' — ', length(csvs), ' meses encontrados')
      
      resultado <- map(csvs, function(csv) {
        anomes   <- regmatches(csv, regexpr('\\d{6}', csv)) # extrai YYYYMM do nome do arquivo
        data_ref <- as.Date(paste0(anomes, '01'), format = '%Y%m%d')
        
        readr::read_delim(
          csv,
          delim          = ';',
          locale         = readr::locale(encoding = 'UTF-8', decimal_mark = ','),
          show_col_types = FALSE
        ) |>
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
      resultado
    },
    error = function(e) {
      warning('[AVISO] SCR.data ', ano, ': ', conditionMessage(e))
      NULL
    }
  )
}

## --- Coleta de dados ---------------------------------------------------------

dados_scr <- map(ANOS_SCR, processar_scr_ano) |>
  compact() |>
  bind_rows() |>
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
