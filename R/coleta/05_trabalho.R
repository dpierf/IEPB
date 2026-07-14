# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                              Grupo 05 - Trabalho                             #
#                                                                              #
# ============================================================================ #

# --- Pacotes e Configuração ---------------------------------------------------

library(httr2)
library(future)
library(rvest)
library(base64enc)
library(readr)
library(dplyr)
library(purrr)
library(furrr)
library(archive)
library(sidrar)
library(here)

DATA_INICIO   <- Sys.getenv('IEPB_DATA_INICIO', unset = '2007-01-01')
DATA_FIM      <- as.Date(format(Sys.Date(), '%Y-%m-%d'))
ARQUIVO_SAIDA <- here('data', 'raw', 'raw_grupo5_trabalho.csv')

DIR_CACHE <- here('data', 'raw', 'input', '05_trabalho')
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

FTP_CAGED_ANTIGO <- 'ftp://ftp.mtps.gov.br/pdet/microdados/CAGED/'
FTP_CAGED_NOVO   <- 'ftp://ftp.mtps.gov.br/pdet/microdados/NOVO%20CAGED/'

SJC_NOVO <- 31L
SJC_ANT  <- 4L

SIDRA_INFORMAL_PME      <- 2056L
SIDRA_VAR_INFORMAL_PME  <- 140L
SIDRA_INFORMALIDADE     <- '8513'
SIDRA_VAR_INFORMALIDADE <- '12466'
SIDRA_MASSA_REND        <- '6392'
SIDRA_VAR_MASSA_REND    <- '6293'

URL_MEI_BASE <- paste0(
  'https://www8.receita.fazenda.gov.br/SimplesNacional/Aplicacoes/ATBHE/',
  'estatisticasSinac.app/EstatisticasOptantesPorDataMunicipio.aspx',
  '?tipoConsulta=2&optanteSimei=&anoConsulta='
)


# --- Utilitários --------------------------------------------------------------

baixar_com_retry <- function(url, destino, tentativas = 3, pausa = 10) {
  for (i in seq_len(tentativas)) {
    ok <- tryCatch(
      {
        withCallingHandlers(
          download.file(url, destfile = destino, mode = 'wb',
                        quiet = TRUE, timeout = 120),
          warning = function(w) invokeRestart('muffleWarning')
        )
        file.size(destino) > 0
      },
      error = function(e) FALSE
    )
    if (isTRUE(ok)) return(TRUE)
    Sys.sleep(pausa * i)
  }
  FALSE
}


# BLOCO 1: MEI =================================================================

consultar_mei_mes <- function(ano, mes) {
  ano_b64 <- gsub('=', '%3d', base64enc::base64encode(charToRaw(as.character(ano))))
  url     <- paste0(URL_MEI_BASE, ano_b64)
  
  pagina <- httr2::request(url) |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |>
    httr2::resp_body_string() |>
    rvest::read_html()
  
  viewstate   <- pagina |> rvest::html_element('[name="__VIEWSTATE"]')          |> rvest::html_attr('value')
  eventval    <- pagina |> rvest::html_element('[name="__EVENTVALIDATION"]')    |> rvest::html_attr('value')
  vsgenerator <- pagina |> rvest::html_element('[name="__VIEWSTATEGENERATOR"]') |> rvest::html_attr('value')
  
  tabelas <- httr2::request(url) |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_body_form(
      `__EVENTTARGET`                                  = '',
      `__EVENTARGUMENT`                                = '',
      `__LASTFOCUS`                                    = '',
      `__VIEWSTATE`                                    = viewstate,
      `__VIEWSTATEGENERATOR`                           = vsgenerator,
      `__EVENTVALIDATION`                              = eventval,
      `ctl00$ctl00$Conteudo$AntesTabela$droplistOpcao` = 'Por Dia',
      `ctl00$ctl00$Conteudo$AntesTabela$droplistMes`   = as.character(mes),
      `ctl00$ctl00$Conteudo$AntesTabela$btnExibir`     = 'Exibir Dados',
      `ctl00$ctl00$Conteudo$AposTabela$hfMunicipios`   = '',
      `ctl00$ctl00$Conteudo$AposTabela$hfUF`           = '',
      `ctl00$ctl00$Conteudo$AposTabela$hfCheck`        = 'false'
    ) |>
    httr2::req_perform() |>
    httr2::resp_body_string() |>
    rvest::read_html() |>
    rvest::html_table(fill = TRUE)
  
  tabelas[[3]] |>
    filter(Dia != '', Total != '') |>
    mutate(
      data_ref = as.Date(Dia, format = '%d/%m/%Y'),
      total    = as.integer(gsub('[.,]', '', Total))  # remove ponto E vírgula
    ) |>
    filter(!is.na(data_ref), !is.na(total)) |>
    filter(data_ref == max(data_ref)) |>
    transmute(
      data         = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
      area         = 'trabalho_informalidade',
      fonte        = 'Receita Federal',
      serie        = 'mei_estoque_mensal',
      codigo_serie = NA_integer_,
      valor        = as.numeric(total)
    )
}

coletar_mei <- function() {
  datas <- seq(as.Date('2009-07-01'), DATA_FIM, by = 'month')
  
  dados <- map(datas, function(d) {
    ano <- as.integer(format(d, '%Y'))
    mes <- as.integer(format(d, '%m'))
    cache_path <- file.path(DIR_CACHE, paste0('mei_', ano, sprintf('%02d', mes), '.rds'))
    
    if (file.exists(cache_path)) return(readRDS(cache_path))
    
    resultado <- tryCatch(
      consultar_mei_mes(ano, mes),
      error = function(e) {
        warning('[AVISO] MEI: ', ano, '/', mes, ' — ', conditionMessage(e))
        NULL
      }
    )
    
    if (!is.null(resultado) && nrow(resultado) > 0) saveRDS(resultado, cache_path)
    resultado
  })
  
  bind_rows(compact(dados))
}

series_mei <- coletar_mei() |>
  arrange(data) |>
  mutate(valor = valor - lag(valor), serie = 'mei_variacao_mensal') |>
  filter(!is.na(valor))


# BLOCO 2: CAGED ===============================================================

# Problemas de extração em alguns meses - fallback usando 7z
CAMINHO_7ZA <- here('tools', '7za.exe')  # ajuste o caminho conforme onde extraiu

extrair_7z_com_fallback <- function(arq_7z, dir_temp_base) {
  dir_archive <- paste0(dir_temp_base, '_archive')
  if (dir.exists(dir_archive)) unlink(dir_archive, recursive = TRUE, force = TRUE)
  dir.create(dir_archive, showWarnings = FALSE, recursive = TRUE)
  
  ok <- tryCatch(
    { archive::archive_extract(arq_7z, dir = dir_archive); TRUE },
    error = function(e) FALSE
  )
  
  if (ok) {
    if (length(list.files(dir_archive, pattern = '\\.(txt|TXT)$')) > 0) return(dir_archive)
  }
  
  # fallback: diretório novo, nunca tocado pelo archive — evita handle travado
  if (file.exists(CAMINHO_7ZA)) {
    dir_7za <- paste0(dir_temp_base, '_7za_', sample.int(1e6, 1))
    dir.create(dir_7za, showWarnings = FALSE, recursive = TRUE)
    
    system2(
      CAMINHO_7ZA,
      c('x', shQuote(arq_7z), paste0('-o', shQuote(dir_7za)), '-y'),
      stdout = FALSE, stderr = FALSE
    )
    
    if (length(list.files(dir_7za, pattern = '\\.(txt|TXT)$')) > 0) return(dir_7za)
  }
  
  NULL
}

processar_caged_antigo_mes <- function(ano, mes) {
  anomes_inv <- paste0(sprintf('%02d', mes), ano)
  anomes     <- paste0(ano, sprintf('%02d', mes))
  cache_path <- file.path(DIR_CACHE, paste0('caged_ant_', anomes, '.rds'))
  if (file.exists(cache_path)) return(readRDS(cache_path))
  
  url_7z <- paste0(FTP_CAGED_ANTIGO, ano, '/CAGEDEST_', anomes_inv, '.7z')
  arq_7z <- tempfile(fileext = '.7z')
  ok     <- baixar_com_retry(url_7z, arq_7z)
  
  if (!ok) {
    warning('[AVISO] CAGED antigo: nao baixado para ', anomes)
    return(NULL)
  }
  
  tryCatch(
    {
      dir_temp_base <- file.path(tempdir(), paste0('caged_ant_', anomes))
      dir_resultado <- extrair_7z_com_fallback(arq_7z, dir_temp_base)
      if (is.null(dir_resultado)) stop('Falha na extracao (archive e 7za)')
      
      txts <- list.files(dir_resultado, pattern = '\\.txt$|\\.TXT$', full.names = TRUE)
      if (length(txts) == 0) stop('Nenhum TXT extraido do 7z')
      
      raw <- readr::read_delim(
        txts[1],
        delim          = ';',
        locale         = readr::locale(encoding = 'latin1', decimal_mark = ','),
        show_col_types = FALSE
      )
      
      resultado <- raw |>
        mutate(
          saldo    = as.integer(as.character(.data[['Saldo Mov']])),
          tipo_mov = as.integer(as.character(.data[['Tipo Mov Desagregado']])),
          data_ref = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-'))
        ) |>
        summarise(
          admissoes_total     = sum(saldo ==  1L, na.rm = TRUE),
          desligamentos_total = sum(saldo == -1L, na.rm = TRUE),
          demissao_sjc        = sum(tipo_mov == SJC_ANT, na.rm = TRUE),
          data                = first(data_ref)
        )
      
      saveRDS(resultado, cache_path)
      resultado
    },
    error = function(e) {
      warning('[AVISO] CAGED antigo ', anomes, ': ', conditionMessage(e))
      NULL
    }
  )
}

processar_caged_novo_mes <- function(ano, mes) {
  anomes     <- paste0(ano, sprintf('%02d', mes))
  cache_path <- file.path(DIR_CACHE, paste0('caged_nov_', anomes, '.rds'))
  if (file.exists(cache_path)) return(readRDS(cache_path))
  
  base_url <- paste0(FTP_CAGED_NOVO, ano, '/', anomes, '/')
  
  ler_caged_7z <- function(prefixo) {
    url    <- paste0(base_url, prefixo, anomes, '.7z')
    arq_7z <- tempfile(fileext = '.7z')
    ok     <- baixar_com_retry(url, arq_7z)
    if (!ok) return(NULL)
    
    dir_temp_base <- file.path(tempdir(), paste0(prefixo, '_', anomes))
    dir_resultado <- extrair_7z_com_fallback(arq_7z, dir_temp_base)
    if (is.null(dir_resultado)) return(NULL)
    
    txts <- list.files(dir_resultado, pattern = '\\.txt$|\\.TXT$', full.names = TRUE)
    if (length(txts) == 0) return(NULL)
    
    readr::read_delim(
      txts[1],
      delim          = ';',
      locale         = readr::locale(encoding = 'UTF-8', decimal_mark = ','),
      show_col_types = FALSE
    ) |>
      mutate(across(everything(), as.character))
  }
  
  tryCatch(
    {
      raw_mov <- ler_caged_7z('CAGEDMOV')
      raw_for <- ler_caged_7z('CAGEDFOR')
      raw     <- bind_rows(compact(list(raw_mov, raw_for)))
      if (nrow(raw) == 0) stop('Nenhum dado extraido')
      
      resultado <- raw |>
        mutate(
          saldo    = as.integer(as.character(.data[['saldomovimentação']])),
          tipo_mov = as.integer(as.character(.data[['tipomovimentação']])),
          data_ref = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-'))
        ) |>
        summarise(
          admissoes_total     = sum(saldo ==  1L, na.rm = TRUE),
          desligamentos_total = sum(saldo == -1L, na.rm = TRUE),
          demissao_sjc        = sum(tipo_mov == SJC_NOVO, na.rm = TRUE),
          data                = first(data_ref)
        )
      
      saveRDS(resultado, cache_path)
      resultado
    },
    error = function(e) {
      warning('[AVISO] Novo CAGED ', anomes, ': ', conditionMessage(e))
      NULL
    }
  )
}

plan(multisession, workers = 3)

datas_antigo <- if (as.Date(DATA_INICIO) <= as.Date('2019-12-01')) {
  seq(as.Date(DATA_INICIO), as.Date('2019-12-01'), by = 'month')
} else {
  as.Date(character(0))
}

datas_novo <- seq(max(as.Date('2020-01-01'), as.Date(DATA_INICIO)), DATA_FIM, by = 'month')

dados_antigo <- furrr::future_map(
  datas_antigo,
  ~ processar_caged_antigo_mes(as.integer(format(.x, '%Y')), as.integer(format(.x, '%m'))),
  .options = furrr_options(seed = NULL)
)

dados_novo <- furrr::future_map(
  datas_novo,
  ~ processar_caged_novo_mes(as.integer(format(.x, '%Y')), as.integer(format(.x, '%m'))),
  .options = furrr_options(seed = NULL)
)

plan(sequential)

dados_caged <- compact(c(dados_antigo, dados_novo)) |>
  bind_rows()

series_caged <- bind_rows(
  dados_caged |>
    transmute(data, serie = 'caged_rotatividade_ratio',
              valor = as.numeric(desligamentos_total) / as.numeric(admissoes_total)),
  dados_caged |>
    transmute(data, serie = 'caged_demissao_sjc',
              valor = as.numeric(demissao_sjc))
) |>
  mutate(area = 'trabalho_informalidade', fonte = 'CAGED', codigo_serie = NA_integer_) |>
  select(data, area, fonte, serie, codigo_serie, valor)


# BLOCO 3: Informalidade =======================================================

## Parte 1: Antiga PME ---------------------------------------------------------

dados_informal_pme <- get_sidra(
  x = SIDRA_INFORMAL_PME,
  variable = SIDRA_VAR_INFORMAL_PME,
  period = c('200301-201510'),
  geo = 'MetroRegion'
) |>
  group_by(`Mês (Código)`) |>
  summarise(
    informal = sum(
      Valor[
        !`Posição na ocupação no trabalho principal na semana de referência (Código)` %in%
          c(0, 100058, 100061, 111374)
      ],
      na.rm = TRUE
    ),
    
    total = sum(
      Valor[
        `Posição na ocupação no trabalho principal na semana de referência (Código)` == 0
      ],
      na.rm = TRUE
    ),
    
    taxa_informalidade = 100 * (informal / total) * 1.156     # fator de correção estimado PME - PNADc
  ) |>
  ungroup() |>
  mutate(
    data         = as.Date(paste0(substr(`Mês (Código)`,1,4),'-',substr(`Mês (Código)`,5,6),'-01')),
    valor        = as.numeric(taxa_informalidade),
    area         = 'trabalho_informalidade',
    fonte        = 'PME',
    serie        = 'pnad_taxa_informalidade',
    codigo_serie = NA_integer_
  ) |>
  select(data, area, fonte, serie, codigo_serie, valor)


## Parte 2: PNADc Mensal -------------------------------------------------------

coletar_pnad_mensal <- function(tabela, cod_variavel, serie_nome,
                                dias_validade_cache = as.integer(Sys.getenv('IEPB_DIAS_VALIDADE_CACHE', '25'))) {
  if (tabela == 'VERIFICAR') {
    message('[PENDENTE] PNAD-C Mensal: tabela nao configurada para ', serie_nome)
    return(tibble())
  }
  cache_path <- file.path(DIR_CACHE, paste0('pnad_m_', tabela, '_', cod_variavel, '.rds'))
  if (file.exists(cache_path)) {
    idade_dias <- as.numeric(difftime(Sys.time(), file.info(cache_path)$mtime, units = 'days'))
    if (idade_dias <= dias_validade_cache) {
      message('[PNAD-C] Cache valido (', round(idade_dias), ' dias) — tabela ', tabela, ' var ', cod_variavel)
      return(readRDS(cache_path))
    }
    message('[PNAD-C] Cache expirado (', round(idade_dias), ' dias) — tabela ', tabela,
            ' var ', cod_variavel, ', rebuscando...')
  }
  message('[PNAD-C] Baixando tabela ', tabela, ' var ', cod_variavel, '...')
  tryCatch(
    {
      dados <- sidrar::get_sidra(
        api = paste0('/t/', tabela, '/n1/all/v/', cod_variavel, '/p/all')
      )
      saveRDS(dados, cache_path)
      dados
    },
    error = function(e) {
      warning('[AVISO] SIDRA tabela ', tabela, ': ', conditionMessage(e))
      tibble()
    }
  )
}

agregar_pnad_mensal <- function(dados, serie_nome) {
  if (nrow(dados) == 0) return(tibble())
  
  col_periodo <- names(dados)[
    grepl('trimestre.*c.digo|m.s.*c.digo|per.odo.*c.digo',
          names(dados), ignore.case = TRUE)
  ][1]
  
  if (is.na(col_periodo)) {
    col_periodo <- names(dados)[
      sapply(dados, function(x) any(grepl('^\\d{6}$', as.character(x)), na.rm = TRUE))
    ][1]
  }
  
  if (is.na(col_periodo)) {
    warning('[AVISO] PNAD-C: coluna de periodo nao encontrada para ', serie_nome)
    message('Colunas: ', paste(names(dados), collapse = ', '))
    return(tibble())
  }
  
  dados |>
    filter(!is.na(Valor), !Valor %in% c('...', '-', 'X', 'C')) |>
    mutate(
      periodo_str = as.character(.data[[col_periodo]]),
      ano_fim     = as.integer(substr(periodo_str, 1, 4)),
      mes_fim     = as.integer(substr(periodo_str, 5, 6)),
      mes         = if_else(mes_fim == 1L, 12L,          mes_fim - 1L),
      ano         = if_else(mes_fim == 1L, ano_fim - 1L, ano_fim),
      data        = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
      valor       = as.numeric(gsub(',', '\\.', as.character(Valor)))
    ) |>
    filter(!is.na(data), !is.na(valor),
           data >= as.Date(DATA_INICIO), data <= DATA_FIM) |>
    mutate(
      area         = 'trabalho_informalidade',
      fonte        = 'PNAD-C Mensal',
      serie        = serie_nome,
      codigo_serie = NA_integer_
    ) |>
    select(data, area, fonte, serie, codigo_serie, valor)
}

dados_informalidade <- coletar_pnad_mensal(
  SIDRA_INFORMALIDADE, SIDRA_VAR_INFORMALIDADE, 'pnad_taxa_informalidade'
)

dados_massa_rend <- coletar_pnad_mensal(
  SIDRA_MASSA_REND, SIDRA_VAR_MASSA_REND, 'pnad_massa_rendimento_real'
)

series_pnad <- bind_rows(
  dados_informal_pme,
  agregar_pnad_mensal(dados_informalidade, 'pnad_taxa_informalidade'),
  agregar_pnad_mensal(dados_massa_rend,    'pnad_massa_rendimento_real')
)


# CONSOLIDAÇÃO E GRAVAÇÃO ======================================================

dados_grupo05 <- bind_rows(
  series_mei,
  series_caged,
  series_pnad
)

dir.create(here('data', 'raw'), showWarnings = FALSE, recursive = TRUE)
merge_e_gravar(dados_grupo05, ARQUIVO_SAIDA)
