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

source(here('R', 'comum', 'comum.R'), encoding = 'UTF-8')

DATA_INICIO   <- Sys.getenv('IEPB_DATA_INICIO', unset = '2003-01-01')
DATA_FIM      <- as.Date(format(Sys.Date(), '%Y-%m-%d'))
ARQUIVO_SAIDA <- here('data', 'raw', 'raw_grupo6_servicos.csv')

DIR_CACHE <- here('data', 'raw', 'input', '06_servicos')
dir.create(DIR_CACHE, showWarnings = FALSE, recursive = TRUE)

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
  arquivo <- url
  if (grepl('^https?://', url)) {
    arquivo <- tempfile(fileext = '.csv')
    on.exit(unlink(arquivo), add = TRUE)
    httr2::request(url) |>
      httr2::req_timeout(300) |>
      insistir() |>
      httr2::req_perform(path = arquivo)
  }
  
  readr::read_delim(
    arquivo,
    lazy           = FALSE,
    delim          = ';',
    locale         = readr::locale(encoding = 'latin1', decimal_mark = ','),
    show_col_types = FALSE
  )
}

# BLOCO 1: ANEEL ===============================================================

CODIGO_INADIMPLENCIA <- 'IResBR1'
CODIGO_SUSPENSOES    <- 'IResBRCrt'

carregar_aneel_inadimp <- function(dias_validade_cache = as.integer(Sys.getenv('IEPB_DIAS_VALIDADE_CACHE', '25'))) {
  buscar_com_cache(
    file.path(DIR_CACHE, 'aneel_inadimplencia.rds'),
    buscar        = function() ler_csv_latin1(URL_ANEEL_INADIMP),
    dias_validade = dias_validade_cache,
    etapa         = 'ANEEL inadimplencia'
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
    filter(!is.na(data), SigIndicador %in% c(CODIGO_INADIMPLENCIA, CODIGO_SUSPENSOES))

  # As distribuidoras enviam com atraso: mês final com poucas delas pareceria uma queda
  por_mes     <- dados_prep |> group_by(data) |> summarise(n = n_distinct(NumCNPJ), .groups = 'drop')
  incompletos <- meses_finais_incompletos(por_mes$data, por_mes$n)
  if (length(incompletos) > 0) {
    message('[ANEEL] Meses ainda incompletos, fora da serie: ', paste(format(incompletos, '%m/%Y'), collapse = ', '))
  }
  dados_prep <- dados_prep |> filter(!data %in% incompletos, data <= DATA_FIM)

  # O número de distribuidoras que informam varia muito (12 em 2013, 95 em 2014), então as duas
  # séries são encadeadas entre as mesmas empresas. Nas suspensões, os meses da proibição de cortes na
  # pandemia, listados em config/excecoes_dados.csv, não servem de base.
  excecoes <- readr::read_csv(here('config', 'excecoes_dados.csv'), show_col_types = FALSE) |>
    filter(serie == 'energia_suspensoes')
  excluir  <- do.call(c, c(list(as.Date(character())), map2(
    excecoes$data_inicio, excecoes$data_fim, ~ seq(as.Date(.x), as.Date(.y), by = 'month')
  )))
  # Inadimplência acima de 100% é erro da fonte (Celesc em 2020-06: 990,93)
  inadimplencia <- dados_prep |>
    filter(SigIndicador == CODIGO_INADIMPLENCIA, valor <= 100) |>
    group_by(informante = as.character(NumCNPJ), data) |>
    summarise(valor = mean(valor), .groups = 'drop') |>
    encadear_mesmos_informantes(ano_base = 2014L, modo = 'media')

  suspensoes <- dados_prep |>
    filter(SigIndicador == CODIGO_SUSPENSOES) |>
    group_by(informante = as.character(NumCNPJ), data) |>
    summarise(valor = sum(valor, na.rm = TRUE), .groups = 'drop') |>
    encadear_mesmos_informantes(ano_base = 2014L, excluir = excluir)
  
  bind_rows(
    # Vão inteiras, e não só a partir de DATA_INICIO, porque são encadeadas
    inadimplencia |> mutate(serie = 'energia_inadimplencia_pct'),
    suspensoes |> mutate(serie = 'energia_suspensoes')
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

processar_glp_semestre <- function(ano, sem) {
  cache_path <- file.path(DIR_CACHE, paste0('glp_', ano, '_', sem, '.rds'))
  
  ano_atual <- as.integer(format(Sys.Date(), '%Y'))
  sem_atual <- if (as.integer(format(Sys.Date(), '%m')) <= 6L) '01' else '02'
  eh_semestre_corrente <- (ano == ano_atual && sem == sem_atual)
  
  # O arquivo semestral da ANP é atualizado progressivamente. O cache só vale como
  # definitivo se o semestre acabou E o último mês dele já está no arquivo.
  cache      <- if (file.exists(cache_path)) readRDS(cache_path) else NULL
  ultimo_mes <- if (sem == '01') 6L else 12L
  if (!eh_semestre_corrente && !is.null(cache) && ultimo_mes %in% cache$mes) return(cache)
  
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
  
  warning('[AVISO] GLP semestral: nenhum padrao funcionou para ', ano, '-', sem,
          if (!is.null(cache)) ' (usando cache anterior)')
  cache
}

descobrir_e_processar_glp_semestral <- function() {
  # O que é anterior a DATA_INICIO já está no CSV
  anos      <- max(2004L, as.integer(substr(DATA_INICIO, 1, 4))):as.integer(format(Sys.Date(), '%Y'))
  semestres <- c('01', '02')
  
  combinacoes <- expand.grid(ano = anos, sem = semestres, stringsAsFactors = FALSE)
  
  resultados <- purrr::map2(combinacoes$ano, combinacoes$sem, processar_glp_semestre)
  bind_rows(compact(resultados))
}


## --- Mensal (meses ainda sem arquivo semestral) ------------------------------

PAGINA_ANP <- paste0(
  'https://www.gov.br/anp/pt-br/centrais-de-conteudo/dados-abertos/',
  'serie-historica-de-precos-de-combustiveis'
)

# O nome dos arquivos mensais varia ('11-glp.csv', '08-dados-abertos-precos-2026-08-glp.csv'),
# então os links são lidos da página da ANP em vez de adivinhados.
extrair_links_glp_mensal <- function(links, ano_minimo) {
  links  <- unique(links[!is.na(links)])
  partes <- regmatches(links, regexec('/dsan/(20[0-9]{2})/([0-9]{1,2})-[^/]*glp[^/]*$', links, ignore.case = TRUE))
  ok     <- lengths(partes) == 3
  tibble(
    ano = as.integer(vapply(partes[ok], `[`, '', 2)),
    mes = as.integer(vapply(partes[ok], `[`, '', 3)),
    url = links[ok]
  ) |>
    filter(ano >= ano_minimo) |>
    distinct(ano, mes, .keep_all = TRUE) |>
    arrange(ano, mes)
}

descobrir_glp_mensal <- function(ano_minimo) {
  tentar({
    httr2::request(PAGINA_ANP) |>
      httr2::req_timeout(60) |>
      insistir() |>
      httr2::req_perform() |>
      httr2::resp_body_html() |>
      rvest::html_elements('a') |>
      rvest::html_attr('href') |>
      extrair_links_glp_mensal(ano_minimo)
  }, 'Pagina da ANP', extrair_links_glp_mensal(character(), ano_minimo))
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

processar_glp_mensal <- function(url) {
  tentar({
    arq <- tempfile()
    on.exit(unlink(arq), add = TRUE)
    httr2::request(url) |>
      httr2::req_timeout(120) |>
      insistir() |>
      httr2::req_perform(path = arq)

    # A extensão nem sempre está no link; planilhas .xlsx começam com 'PK'
    eh_xlsx <- identical(readBin(arq, 'raw', 2), charToRaw('PK'))
    extrair_precos_glp(if (eh_xlsx) ler_xlsx_glp(arq) else ler_csv_latin1(arq))
  }, paste('GLP mensal', basename(url)))
}


## --- Consolidação ------------------------------------------------------------

coletar_glp <- function() {
  message('[GLP] Processando arquivos semestrais...')
  dados_sem <- descobrir_e_processar_glp_semestral()
  
  # Os mensais só completam o que o semestral ainda não traz, para não contar preços em dobro
  ja_tem    <- distinct(bind_rows(tibble(ano = integer(), mes = integer()), dados_sem), ano, mes)
  mensais   <- descobrir_glp_mensal(max(as.integer(format(Sys.Date(), '%Y')) - 1L, as.integer(substr(DATA_INICIO, 1, 4)))) |>
    anti_join(ja_tem, by = c('ano', 'mes'))
  message('[GLP] ', nrow(mensais), ' arquivo(s) mensal(is) a mais: ',
          paste(sprintf('%02d/%d', mensais$mes, mensais$ano), collapse = ', '))
  dados_men <- bind_rows(compact(map(mensais$url, processar_glp_mensal)))
  
  dados_raw <- bind_rows(dados_sem, dados_men)
  if (nrow(dados_raw) == 0) return(tibble(data = as.Date(character()), valor = double()))
  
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
encerrar_coleta(ARQUIVO_SAIDA)
