# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                              Grupo 06 - Serviços                             #
#                                                                              #
# ============================================================================ #

# --- Pacotes e Configuração ---------------------------------------------------

library(httr2)
library(readr)
library(dplyr)
library(purrr)
library(here)
library(readxl)

DATA_INICIO   <- Sys.getenv('IEPB_DATA_INICIO', unset = '2003-01-01')
DATA_FIM      <- as.Date(format(Sys.Date(), '%Y-%m-%d'))
ARQUIVO_SAIDA <- here('data', 'raw', 'raw_grupo6_servicos.csv')

DIR_CACHE <- here('data', 'raw', 'input', '06_servicos')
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

AREA_NOME <- 'energia_combustiveis'

# URL ANEEL — já validado anteriormente
URL_ANEEL_INADIMP <- paste0(
  'https://dadosabertos.aneel.gov.br/dataset/',
  'af2cc4e5-5a31-4b39-98d5-d759abaf1b9e/resource/',
  '0bb73b5d-b2e1-417d-9873-6de6b2d397d1/download/inadimplencia.csv'
)

# Bases ANP GLP P13
BASE_GLP_SEMESTRAL <- paste0(
  'https://www.gov.br/anp/pt-br/centrais-de-conteudo/dados-abertos/',
  'arquivos/shpc/dsas/glp/'
)

BASE_GLP_MENSAL <- paste0(
  'https://www.gov.br/anp/pt-br/centrais-de-conteudo/dados-abertos/',
  'arquivos/shpc/dsan/'
)


# --- Utilitários Gerais -------------------------------------------------------

ler_csv_latin1 <- function(url) {
  readr::read_delim(
    url,
    delim          = ';',
    locale         = readr::locale(encoding = 'latin1', decimal_mark = ','),
    show_col_types = FALSE
  )
}

url_existe <- function(url) {
  resp <- tryCatch(
    httr2::request(url) |>
      httr2::req_method('GET') |>
      httr2::req_timeout(15) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform(),
    error = function(e) NULL
  )
  if (is.null(resp)) return(FALSE)
  httr2::resp_status(resp) == 200L
}


# BLOCO 1: ANEEL ===============================================================

CODIGO_INADIMPLENCIA <- 'IResBR1'
CODIGO_SUSPENSOES    <- 'IResBRCrt'

carregar_aneel_inadimp <- function(dias_validade_cache = as.integer(Sys.getenv('IEPB_DIAS_VALIDADE_CACHE', '25'))) {
  cache_path <- file.path(DIR_CACHE, 'aneel_inadimplencia.rds')
  if (file.exists(cache_path)) {
    idade_dias <- as.numeric(difftime(Sys.time(), file.info(cache_path)$mtime, units = 'days'))
    if (idade_dias <= dias_validade_cache) {
      message('[ANEEL] Cache valido (', round(idade_dias), ' dias)')
      return(readRDS(cache_path))
    }
    message('[ANEEL] Cache expirado (', round(idade_dias), ' dias) — rebuscando...')
  }
  message('[ANEEL] Baixando...')
  tryCatch(
    {
      dados <- ler_csv_latin1(URL_ANEEL_INADIMP)
      saveRDS(dados, cache_path)
      dados
    },
    error = function(e) {
      warning('[AVISO] ANEEL inadimplencia: ', conditionMessage(e))
      NULL
    }
  )
}

agregar_aneel <- function(dados) {
  if (is.null(dados) || nrow(dados) == 0) return(tibble())
  
  dados_prep <- dados |>
    mutate(
      ano   = as.integer(AnoIndice),
      mes   = as.integer(NumPeriodoIndice),
      data  = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
      valor = as.numeric(VlrIndiceEnviado)
    ) |>
    filter(!is.na(data), data >= as.Date(DATA_INICIO), data <= DATA_FIM)
  
  bind_rows(
    dados_prep |>
      filter(SigIndicador == CODIGO_INADIMPLENCIA) |>
      group_by(data) |>
      summarise(valor = mean(valor, na.rm = TRUE), .groups = 'drop') |>
      mutate(serie = 'energia_inadimplencia_pct'),
    dados_prep |>
      filter(SigIndicador == CODIGO_SUSPENSOES) |>
      group_by(data) |>
      summarise(valor = sum(valor, na.rm = TRUE), .groups = 'drop') |>
      mutate(serie = 'energia_suspensoes')
  ) |>
    mutate(area = AREA_NOME, fonte = 'ANEEL', codigo_serie = NA_integer_) |>
    select(data, area, fonte, serie, codigo_serie, valor)
}

dados_aneel  <- carregar_aneel_inadimp()
series_aneel <- agregar_aneel(dados_aneel)


# BLOCO 2: ANP (GLP) ===========================================================

## --- Semestral ---------------------------------------------------------------

PADROES_GLP_SEMESTRAL <- c(
  'glp-{ANO}-{SEM}.csv',
  'precos-semestrais-glp{ANO}-{SEM}.csv',
  'precos-semestrais-glp-{ANO}-{SEM}.csv'
)

extrair_precos_glp <- function(dados) {
  dados |>
    filter(`Unidade de Medida` == 'R$ / 13 kg') |>
    mutate(
      data_coleta = as.Date(`Data da Coleta`, format = '%d/%m/%Y'),
      ano   = as.integer(format(data_coleta, '%Y')),
      mes   = as.integer(format(data_coleta, '%m')),
      preco = as.numeric(gsub(',', '.', as.character(`Valor de Venda`)))
    ) |>
    filter(!is.na(data_coleta), !is.na(preco)) |>
    select(ano, mes, preco)
}

processar_glp_semestre <- function(ano, sem) {
  cache_path <- file.path(DIR_CACHE, paste0('glp_', ano, '_', sem, '.rds'))
  
  ano_atual <- as.integer(format(Sys.Date(), '%Y'))
  sem_atual <- if (as.integer(format(Sys.Date(), '%m')) <= 6L) '01' else '02'
  eh_semestre_corrente <- (ano == ano_atual && sem == sem_atual)
  
  # So cacheia permanentemente semestres fechados; o corrente e sempre
  # rebuscado, pois o arquivo semestral do ANP e atualizado progressivamente.
  if (!eh_semestre_corrente && file.exists(cache_path)) return(readRDS(cache_path))
  
  for (padrao in PADROES_GLP_SEMESTRAL) {
    nome_arq <- gsub('\\{ANO\\}', ano, padrao)
    nome_arq <- gsub('\\{SEM\\}', sem, nome_arq)
    url      <- paste0(BASE_GLP_SEMESTRAL, nome_arq)
    
    resultado <- tryCatch(
      extrair_precos_glp(ler_csv_latin1(url)),
      error = function(e) NULL
    )
    
    if (!is.null(resultado) && nrow(resultado) > 0) {
      saveRDS(resultado, cache_path)
      return(resultado)
    }
  }
  
  warning('[AVISO] GLP semestral: nenhum padrao funcionou para ', ano, '-', sem)
  NULL
}

descobrir_e_processar_glp_semestral <- function() {
  anos      <- 2004:as.integer(format(Sys.Date(), '%Y'))
  semestres <- c('01', '02')
  
  combinacoes <- expand.grid(ano = anos, sem = semestres, stringsAsFactors = FALSE)
  
  resultados <- purrr::map2(combinacoes$ano, combinacoes$sem, processar_glp_semestre)
  bind_rows(compact(resultados))
}


## --- Mensal (ano corrente) ---------------------------------------------------

descobrir_urls_glp_mensal <- function() {
  ano_atual <- as.integer(format(Sys.Date(), '%Y'))
  mes_atual <- as.integer(format(Sys.Date(), '%m'))
  
  candidatos <- unlist(map(1:mes_atual, function(m) {
    c(
      paste0(BASE_GLP_MENSAL, ano_atual, '/', sprintf('%02d', m), '-dados-abertos-precos-glp.csv'),
      paste0(BASE_GLP_MENSAL, ano_atual, '/', m, '-dados-abertos-precos-glp.csv'),
      paste0(BASE_GLP_MENSAL, ano_atual, '/', sprintf('%02d', m), '-dados-abertos-precos-glp.xlsx'),
      paste0(BASE_GLP_MENSAL, ano_atual, '/', m, '-dados-abertos-precos-glp.xlsx')
    )
  }))
  
  urls_validas <- Filter(url_existe, unique(candidatos))
  message('[GLP] ', length(urls_validas), ' arquivos mensais (ano corrente) encontrados')
  urls_validas
}

parse_data_coleta <- function(x) {
  if (inherits(x, 'Date'))    return(x)
  if (inherits(x, 'POSIXct')) return(as.Date(x))
  as.Date(as.character(x), format = '%d/%m/%Y')
}

extrair_precos_glp <- function(dados) {
  dados |>
    filter(`Unidade de Medida` == 'R$ / 13 kg') |>
    mutate(
      data_coleta = parse_data_coleta(`Data da Coleta`),
      ano   = as.integer(format(data_coleta, '%Y')),
      mes   = as.integer(format(data_coleta, '%m')),
      preco = as.numeric(gsub(',', '.', as.character(`Valor de Venda`)))
    ) |>
    filter(!is.na(data_coleta), !is.na(preco)) |>
    select(ano, mes, preco)
}

ler_xlsx_glp <- function(arq) {
  raw <- readxl::read_excel(arq, col_names = FALSE)
  
  linhas <- purrr::pmap_chr(raw, function(...) {
    vals <- c(...)
    paste0(ifelse(is.na(vals), '', as.character(vals)), collapse = '')
  })
  
  dados <- readr::read_delim(
    I(paste(linhas, collapse = '\n')),
    delim          = ';',
    locale         = readr::locale(encoding = 'latin1', decimal_mark = ','),
    show_col_types = FALSE
  )
  
  # .xlsx codifica Valor de Venda em centavos; .csv usa reais com vírgula
  dados |>
    mutate(`Valor de Venda` = `Valor de Venda` / 100)
}

processar_csv_glp <- function(url, usar_cache = TRUE) {
  cache_path <- file.path(DIR_CACHE, paste0('glp_', gsub('[^A-Za-z0-9]', '_', url), '.rds'))
  if (usar_cache && file.exists(cache_path)) return(readRDS(cache_path))
  
  ext <- tolower(tools::file_ext(url))
  
  resultado <- tryCatch(
    {
      dados <- if (ext == 'xlsx') {
        arq <- tempfile(fileext = '.xlsx')
        httr2::request(url) |>
          httr2::req_timeout(60) |>
          httr2::req_perform(path = arq)
        ler_xlsx_glp(arq)
      } else {
        ler_csv_latin1(url)
      }
      extrair_precos_glp(dados)
    },
    error = function(e) {
      warning('[AVISO] GLP CSV/XLSX: ', url, ' — ', conditionMessage(e))
      NULL
    }
  )
  
  if (usar_cache && !is.null(resultado)) saveRDS(resultado, cache_path)
  resultado
}


## --- Consolidação ------------------------------------------------------------

coletar_glp <- function() {
  message('[GLP] Processando arquivos semestrais (2004-presente)...')
  dados_sem <- descobrir_e_processar_glp_semestral()
  
  urls_men  <- descobrir_urls_glp_mensal()
  dados_men <- bind_rows(compact(map(urls_men, processar_csv_glp, usar_cache = FALSE)))
  
  dados_raw <- bind_rows(dados_sem, dados_men)
  if (nrow(dados_raw) == 0) return(tibble())
  
  dados_raw |>
    group_by(ano, mes) |>
    summarise(valor = mean(preco, na.rm = TRUE), .groups = 'drop') |>
    mutate(data = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-'))) |>
    filter(data >= as.Date(DATA_INICIO), data <= DATA_FIM) |>
    select(data, valor)
}

dados_glp <- coletar_glp() 

series_glp <- dados_glp |>
  mutate(
    area         = AREA_NOME,
    fonte        = 'ANP',
    serie        = 'glp_p13_preco_medio',
    codigo_serie = NA_integer_
  ) |>
  select(data, area, fonte, serie, codigo_serie, valor)


# CONSOLIDAÇÃO E GRAVAÇÃO ======================================================

dados_grupo06 <- bind_rows(series_aneel, series_glp)

dir.create(here('data', 'raw'), showWarnings = FALSE, recursive = TRUE)
merge_e_gravar(dados_grupo06, ARQUIVO_SAIDA)
