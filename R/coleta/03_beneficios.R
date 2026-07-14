# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                             Grupo 03 - Benefícios                            #
#                                                                              #
# ============================================================================ #

# --- Pacotes e Configuração ---------------------------------------------------

library(httr2)
library(readxl)
library(pdftools)
library(readr)
library(dplyr)
library(tidyr)
library(future)
library(purrr)
library(here)
library(lubridate)

DATA_INICIO          <- Sys.getenv('IEPB_DATA_INICIO', unset = '2005-01-01')
DATA_FIM             <- seq(as.Date(format(Sys.Date(), '%Y-%m-01')), length = 2, by = '-1 month')[2]
ARQUIVO_SAIDA        <- here('data', 'raw', 'raw_grupo3_beneficios.csv')
CATALOGO_BEPS        <- here('config', 'beps_catalogo.csv')
CATALOGO_INDEFERIDOS <- here('config', 'indeferidos_catalogo.csv')

ANO_INICIO <- as.integer(format(as.Date(DATA_INICIO), '%Y'))
ANO_FIM    <- as.integer(format(as.Date(DATA_FIM), '%Y'))

DIR_CACHE <- here('data', 'raw', 'input', '03_beneficios')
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


# --- Utilitários Gerais -------------------------------------------------------

USER_AGENT_NAVEGADOR <- paste0(
  'Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 ',
  '(KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36'
)

REFERER_PREVIDENCIA <- paste0(
  'https://www.gov.br/previdencia/pt-br/assuntos/previdencia-social/',
  'Dados-estatisticos-previdencia-social-e-inss/boletins-da-previdencia-social'
)

# Cookie jar compartilhado: alguns sites gov.br exigem um cookie de sessao
# setado numa visita anterior à pagina indice, que um request isolado nao tem.
COOKIE_JAR <- tempfile(fileext = '.txt')

aquecer_sessao_previdencia <- function() {
  tryCatch(
    {
      httr2::request(REFERER_PREVIDENCIA) |>
        httr2::req_user_agent(USER_AGENT_NAVEGADOR) |>
        httr2::req_options(cookiejar = COOKIE_JAR) |>
        httr2::req_timeout(30) |>
        httr2::req_perform()
      message('[SESSAO] Cookie jar inicializado a partir da pagina indice')
    },
    error = function(e) message('[AVISO] Falha ao aquecer sessao: ', conditionMessage(e))
  )
}

aquecer_sessao_previdencia()

baixar_arquivo <- function(url, extensao) {
  destino <- tempfile(fileext = paste0('.', tolower(extensao)))
  httr2::request(url) |>
    httr2::req_user_agent(USER_AGENT_NAVEGADOR) |>
    httr2::req_headers(
      Referer           = REFERER_PREVIDENCIA,
      Accept            = 'text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,*/*;q=0.8',
      `Accept-Language` = 'pt-BR,pt;q=0.9,en-US;q=0.8,en;q=0.7',
      `Accept-Encoding` = 'gzip, deflate, br',
      `Sec-Fetch-Dest`  = 'document',
      `Sec-Fetch-Mode`  = 'navigate',
      `Sec-Fetch-Site`  = 'same-origin',
      `Sec-Fetch-User`  = '?1'
    ) |>
    httr2::req_options(cookiefile = COOKIE_JAR, cookiejar = COOKIE_JAR) |>
    httr2::req_timeout(120) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform(path = destino)
  destino
}

baixar_csv_url <- function(url) {
  resp <- httr2::request(url) |>
    httr2::req_user_agent(USER_AGENT_NAVEGADOR) |>
    httr2::req_headers(
      Referer           = REFERER_PREVIDENCIA,
      Accept            = 'text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,*/*;q=0.8',
      `Accept-Language` = 'pt-BR,pt;q=0.9,en-US;q=0.8,en;q=0.7',
      `Accept-Encoding` = 'gzip, deflate, br',
      `Sec-Fetch-Dest`  = 'document',
      `Sec-Fetch-Mode`  = 'navigate',
      `Sec-Fetch-Site`  = 'same-origin',
      `Sec-Fetch-User`  = '?1'
    ) |>
    httr2::req_options(cookiefile = COOKIE_JAR, cookiejar = COOKIE_JAR) |>
    httr2::req_timeout(120) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  readr::read_csv(I(httr2::resp_body_string(resp)), show_col_types = FALSE)
}

anomes_para_data <- function(anomes) {
  as.Date(paste0(
    substr(as.character(anomes), 1, 4), '-',
    substr(as.character(anomes), 5, 6), '-01'
  ))
}


# BLOCO 1: Auxílio-Doença ======================================================

## --- Localização da aba/arquivo correto --------------------------------------

encontrar_aba_doenca <- function(arquivo) {
  abas <- readxl::excel_sheets(arquivo)
  
  for (aba in abas) {
    dados <- tryCatch(
      readxl::read_excel(arquivo, sheet = aba, col_names = FALSE, n_max = 50),
      error = function(e) NULL
    )
    if (is.null(dados)) next
    
    textos <- unlist(dados) |> as.character() |> toupper()
    
    if (any(grepl('GRUPOS DE ESP', textos)) &&
        any(grepl('DOEN',          textos)) &&
        any(grepl('CONCEDIDOS',    textos))) {
      return(aba)
    }
  }
  
  warning('[AVISO] BEPS: aba nao encontrada em ', arquivo)
  NULL
}

encontrar_arquivo_doenca_zip <- function(zip_path) {
  dir_temp <- file.path(tempdir(), paste0('beps_', tools::file_path_sans_ext(basename(zip_path))))
  dir.create(dir_temp, showWarnings = FALSE)
  
  # archive::archive_extract lida melhor com nomes de arquivo em Latin-1/CP850
  # (comum em ZIPs antigos do governo) do que o unzip() base do R, que pode
  # falhar com erro de "string multibyte invalida".
  extraido_ok <- tryCatch(
    { archive::archive_extract(zip_path, dir = dir_temp); TRUE },
    error = function(e) FALSE
  )
  if (!extraido_ok) {
    extraido_ok <- tryCatch(
      { unzip(zip_path, exdir = dir_temp); TRUE },
      error = function(e) FALSE
    )
  }
  if (!extraido_ok) {
    warning('[AVISO] BEPS ZIP: falha ao extrair (archive e unzip) — ', zip_path)
    return(NULL)
  }
  
  # recursive = TRUE: alguns ZIPs preservam uma subpasta em vez de soltar
  # os arquivos na raiz.
  arquivos <- list.files(dir_temp, pattern = '\\.(xls|xlsx)$',
                         full.names = TRUE, ignore.case = TRUE, recursive = TRUE)
  
  for (arquivo in sort(arquivos)) {
    abas <- tryCatch(readxl::excel_sheets(arquivo), error = function(e) NULL)
    if (is.null(abas)) next
    
    for (aba in abas) {
      dados <- tryCatch(
        readxl::read_excel(arquivo, sheet = aba, col_names = FALSE, n_max = 50),
        error = function(e) NULL
      )
      if (is.null(dados)) next
      
      textos <- unlist(dados) |> as.character() |> toupper()
      
      if (any(grepl('GRUPOS DE ESP', textos)) &&
          any(grepl('DOEN',          textos)) &&
          any(grepl('CONCEDIDOS',    textos))) {
        return(list(arquivo = arquivo, aba = aba))
      }
    }
  }
  
  warning('[AVISO] BEPS ZIP: concessoes de auxilio-doenca nao encontradas em ', zip_path)
  NULL
}

localizar_doenca <- function(caminho) {
  if (grepl('\\.zip$', caminho, ignore.case = TRUE)) {
    encontrar_arquivo_doenca_zip(caminho)
  } else {
    list(arquivo = caminho, aba = encontrar_aba_doenca(caminho))
  }
}


## --- Extração dos valores ----------------------------------------------------

extrair_valor_doenca <- function(arquivo, aba) {
  dados <- tryCatch(
    readxl::read_excel(arquivo, sheet = aba, col_names = FALSE),
    error = function(e) NULL
  )
  if (is.null(dados)) return(NA_real_)
  
  col1         <- as.character(dados[[1]])
  linha_doenca <- which(grepl('doen', col1, ignore.case = TRUE))[1]
  
  if (is.na(linha_doenca)) {
    warning('[AVISO] BEPS: linha "Doenca" nao encontrada em ', arquivo, ' aba ', aba)
    return(NA_real_)
  }
  
  linha   <- suppressWarnings(as.numeric(as.character(unlist(dados[linha_doenca, ]))))
  # Total QUANTIDADE — primeiro valor > 1000 descarta % e variações
  validos <- linha[!is.na(linha) & linha > 1000]
  
  if (length(validos) == 0) return(NA_real_)
  validos[1]
}


## --- Coleta por entrada do catálogo ------------------------------------------

coletar_beps_entrada <- function(ano, mes, link, formato) {
  anomes     <- paste0(ano, sprintf('%02d', mes))
  cache_path <- file.path(DIR_CACHE, paste0('beps_', anomes, '.rds'))
  
  if (file.exists(cache_path)) return(readRDS(cache_path))
  
  ext     <- tolower(formato)
  arquivo <- tryCatch(
    baixar_arquivo(link, ext),
    error = function(e) {
      warning('[AVISO] BEPS: falha ao baixar ', anomes, ' — ', conditionMessage(e))
      NULL
    }
  )
  
  if (is.null(arquivo)) {
    warning('[AVISO] BEPS: download falhou para ', anomes)
    return(NULL)
  }
  
  local <- tryCatch(localizar_doenca(arquivo), error = function(e) NULL)
  
  if (is.null(local) || is.null(local$aba)) return(NULL)
  
  valor <- extrair_valor_doenca(local$arquivo, local$aba)
  
  if (is.na(valor)) return(NULL)
  
  resultado <- tibble(
    data         = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
    area         = 'beneficios_sociais',
    fonte        = 'BEPS',
    serie        = 'auxilio_doenca_concedidos',
    codigo_serie = NA_integer_,
    valor        = valor
  )
  
  saveRDS(resultado, cache_path)
  resultado
}


## --- Execução ----------------------------------------------------------------

catalogo_beps <- readr::read_delim(CATALOGO_BEPS, delim = ';', show_col_types = FALSE) |>
  filter(
    !is.na(link),
    as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')) >= as.Date(DATA_INICIO),
    as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')) <= DATA_FIM
  )

message('[BEPS] ', nrow(catalogo_beps), ' entradas no catalogo')

dados_beps <- pmap(
  list(catalogo_beps$ano, catalogo_beps$mes, catalogo_beps$link, catalogo_beps$formato),
  coletar_beps_entrada
) |>
  compact() |>
  bind_rows()

message('[BEPS] ', nrow(dados_beps), '/', nrow(catalogo_beps), ' meses coletados')


# BLOCO 2: Bolsa-Família =======================================================

## Etapa 1: Bolsa Família (até out/2021 e a partir de mar/2023) ----------------

URL_BF <- paste0(
  'https://aplicacoes.mds.gov.br/sagi/servicos/misocial?',
  'fq=anomes_s:ANO*&fq=tipo_s:mes_mu&wt=csv&q=*',
  '&fl=ibge:codigo_ibge,anomes:anomes_s,',
  'qtd_familias_beneficiarias_bolsa_familia,',
  'valor_repassado_bolsa_familia',
  '&rows=10000000&sort=anomes_s%20asc,%20codigo_ibge%20asc'
)

coletar_bf_ano <- function(ano) {
  tryCatch(
    {
      dados <- baixar_csv_url(gsub('ANO', ano, URL_BF))
      if (nrow(dados) == 0) return(NULL)
      
      dados |>
        group_by(anomes) |>
        summarise(
          familias = sum(qtd_familias_beneficiarias_bolsa_familia, na.rm = TRUE),
          valor    = sum(valor_repassado_bolsa_familia, na.rm = TRUE),
          .groups  = 'drop'
        ) |>
        mutate(data = anomes_para_data(anomes)) |>
        filter(data >= as.Date(DATA_INICIO), data <= DATA_FIM) |>
        pivot_longer(
          cols      = c(familias, valor),
          names_to  = 'sufixo',
          values_to = 'valor'
        ) |>
        mutate(
          area         = 'beneficios_sociais',
          fonte        = 'MDS',
          serie        = paste0('bolsa_familia_', sufixo),
          codigo_serie = NA_integer_
        ) |>
        select(data, area, fonte, serie, codigo_serie, valor)
    },
    error = function(e) {
      warning('[AVISO] Bolsa Familia falhou para ', ano, ': ', conditionMessage(e))
      NULL
    }
  )
}

plan(multisession, workers = 4)

dados_bf <- furrr::future_map(
  seq(ANO_INICIO, ANO_FIM),
  coletar_bf_ano,
  .options = furrr::furrr_options(seed = NULL)
) |>
  compact() |>
  bind_rows()

plan(sequential)


## Etapa 2: Auxílio Brasil (nov/2021 a fev/2023) -------------------------------

URL_AB <- paste0(
  'https://aplicacoes.mds.gov.br/sagi/servicos/misocial?',
  'fq=anomes_s:ANO*&fq=tipo_s:mes_mu&wt=csv&q=*',
  '&fl=ibge:codigo_ibge,anomes:anomes_s,',
  'pab_qtd_fam_benef_i,',
  'pab_valor_pago_d',
  '&rows=10000000&sort=anomes_s%20asc,%20codigo_ibge%20asc'
)

coletar_ab_ano <- function(ano) {
  tryCatch(
    {
      dados <- baixar_csv_url(gsub('ANO', ano, URL_AB))
      if (nrow(dados) == 0) return(NULL)
      
      dados |>
        group_by(anomes) |>
        summarise(
          familias = sum(pab_qtd_fam_benef_i, na.rm = TRUE),
          valor    = sum(pab_valor_pago_d,    na.rm = TRUE),
          .groups  = 'drop'
        ) |>
        mutate(data = anomes_para_data(anomes)) |>
        filter(data >= as.Date(DATA_INICIO), data <= DATA_FIM) |>
        pivot_longer(
          cols      = c(familias, valor),
          names_to  = 'sufixo',
          values_to = 'valor'
        ) |>
        mutate(
          area         = 'beneficios_sociais',
          fonte        = 'MDS',
          serie        = paste0('bolsa_familia_', sufixo),  # mesmo nome do BF — ver nota abaixo
          codigo_serie = NA_integer_
        ) |>
        select(data, area, fonte, serie, codigo_serie, valor)
    },
    error = function(e) {
      warning('[AVISO] Auxilio Brasil falhou para ', ano, ': ', conditionMessage(e))
      NULL
    }
  )
}

ANOS_AB <- 2021:2023

dados_ab <- furrr::future_map(
  ANOS_AB,
  coletar_ab_ano,
  .options = furrr::furrr_options(seed = NULL)
) |>
  compact() |>
  bind_rows() |>
  filter(valor > 0)


## Etapa 3: Junção de bases ----------------------------------------------------

dados_pbf <- dados_bf |>
  anti_join(dados_ab, by = c('data', 'serie')) |>
  bind_rows(dados_ab) |>
  arrange(serie, data)


# BLOCO 3: BPC =================================================================

coletar_bpc <- function() {
  cache_path <- file.path(DIR_CACHE, 'bpc.rds')
  if (file.exists(cache_path)) {
    cache_dados <- readRDS(cache_path)
    # O cache so e confiavel se ja cobrir ate o mes esperado (DATA_FIM);
    # como a fonte e uma tabela HTML com a serie inteira (nao por mes),
    # um cache "parado" no tempo esconderia todos os meses novos.
    if (nrow(cache_dados) > 0 && max(cache_dados$data, na.rm = TRUE) >= as.Date(DATA_FIM)) {
      message('[BPC] Cache atualizado (cobre ate ', max(cache_dados$data), ')')
      return(cache_dados)
    }
    message('[BPC] Cache desatualizado (ate ', max(cache_dados$data, na.rm = TRUE),
            '; esperado ate ', DATA_FIM, ') — rebuscando...')
  }
  
  message('[BPC] Coletando série histórica...')
  
  pagina <- httr2::request('https://aplicacoes.cidadania.gov.br/vis/data3/v.php?vsc=z0jbCH') |>
    httr2::req_user_agent(USER_AGENT_NAVEGADOR) |>
    httr2::req_headers(
      Accept            = 'text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,*/*;q=0.8',
      `Accept-Language` = 'pt-BR,pt;q=0.9,en-US;q=0.8,en;q=0.7',
      `Accept-Encoding` = 'gzip, deflate, br',
      `Sec-Fetch-Dest`  = 'document',
      `Sec-Fetch-Mode`  = 'navigate',
      `Sec-Fetch-Site`  = 'same-origin',
      `Sec-Fetch-User`  = '?1'
    ) |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform() |>
    httr2::resp_body_string() |>
    rvest::read_html()
  
  tabela <- pagina |>
    rvest::html_table(fill = TRUE) |>
    purrr::keep(~ 'Referência' %in% names(.x)) |>
    purrr::pluck(1) |>
    setNames(c('referencia', 'pcd', 'idosos'))
  
  resultado <- tabela |>
    filter(grepl('^\\d{2}/\\d{4}$', referencia)) |>
    mutate(
      mes    = as.integer(substr(referencia, 1, 2)),
      ano    = as.integer(substr(referencia, 4, 7)),
      data   = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
      pcd    = as.numeric(gsub('\\.', '', pcd)),
      idosos = as.numeric(gsub('\\.', '', idosos))
    ) |>
    select(data, pcd, idosos) |>
    pivot_longer(
      cols      = c(pcd, idosos),
      names_to  = 'serie',
      values_to = 'valor'
    ) |>
    mutate(
      serie        = if_else(serie == 'pcd', 'bpc_pcd', 'bpc_idosos'),
      area         = 'beneficios_sociais',
      fonte        = 'MDS/SAGI',
      codigo_serie = NA_integer_
    ) |>
    filter(data >= as.Date(DATA_INICIO), data <= DATA_FIM) |>
    select(data, area, fonte, serie, codigo_serie, valor)
  
  saveRDS(resultado, cache_path)
  resultado
}

dados_bpc <- coletar_bpc()


# BLOCO 4: Cadastro Único ======================================================

URL_CADU <- paste0(
  'https://aplicacoes.mds.gov.br/sagi/servicos/misocial/?',
  'fl=codigo_ibge%2Canomes_s%20',
  'qtd_fam_pob:cadun_qtd_familias_cadastradas_pobreza_pbf_i%20',
  'qtd_fam_baixa_renda:cadun_qtd_familias_cadastradas_baixa_renda_i%20',
  'qtd_fam_acima_meio_sm:cadun_qtd_familias_cadastradas_rfpc_acima_meio_sm_i',
  '&fq=cadun_qtd_familias_cadastradas_baixa_renda_i%3A*',
  '&q=*%3A*&rows=100000',
  '&sort=anomes_s%20desc%2C%20codigo_ibge%20asc',
  '&wt=csv&fq=anomes_s:ANO*'
)

coletar_cadu_ano <- function(ano) {
  tryCatch(
    {
      dados <- baixar_csv_url(gsub('ANO', ano, URL_CADU))
      if (nrow(dados) == 0) return(NULL)
      
      dados |>
        group_by(anomes_s) |>
        summarise(
          cadunico_familias_pobreza_pbf     = sum(qtd_fam_pob,           na.rm = TRUE),
          cadunico_familias_baixa_renda     = sum(qtd_fam_baixa_renda,   na.rm = TRUE),
          cadunico_familias_acima_meio_sm   = sum(qtd_fam_acima_meio_sm, na.rm = TRUE),
          .groups = 'drop'
        ) |>
        mutate(data = anomes_para_data(anomes_s)) |>
        filter(data >= as.Date(DATA_INICIO), data <= DATA_FIM) |>
        pivot_longer(
          cols      = starts_with('cadunico_'),
          names_to  = 'serie',
          values_to = 'valor'
        ) |>
        mutate(area = 'beneficios_sociais', fonte = 'MDS', codigo_serie = NA_integer_) |>
        select(data, area, fonte, serie, codigo_serie, valor)
    },
    error = function(e) {
      warning('[AVISO] CadUnico falhou para ', ano, ': ', conditionMessage(e))
      NULL
    }
  )
}

dados_cadu <- map(seq(ANO_INICIO, ANO_FIM), coletar_cadu_ano) |>
  compact() |> 
  bind_rows()


# BLOCO 5: Requerimentos Pendentes (INSS) ======================================

## --- Helpers -----------------------------------------------------------------

BASE_S3      <- 'https://armazenamento-dadosabertos.s3.sa-east-1.amazonaws.com'
CAMINHO_S3   <- paste0(
  'Grupos_de_dados/',
  'Dados+quantitativos+de+requerimentos+administrativos+',
  'pendentes+de+an%C3%A1lise'
)

PREFIXOS_PDA <- c('PDA_2025_2027', 'PDA_2023_2025')
MIDDLES_PDA <- c('_', '_AC_', '_V2_')

coletar_represados_mes <- function(data_ref) {
  formatos_data <- c(
    format(data_ref, '%Y%m'),  # YYYYMM
    format(data_ref, '%m%Y')   # MMYYYY
  )
  
  for (prefixo in PREFIXOS_PDA) {
    for (ext in c('xlsx', 'csv')) {
      for (middle in MIDDLES_PDA) {
        for (anomes in formatos_data) {
          url <- paste(
            BASE_S3, prefixo, CAMINHO_S3,
            paste0('PDA_ITEM_10_PEND', middle, anomes, '.', ext),
            sep = '/'
          )
          resultado <- tryCatch(
            {
              arquivo  <- baixar_arquivo(url, ext)
              n_linhas <- if (ext == 'csv') {
                nrow(readr::read_csv(arquivo, show_col_types = FALSE))
              } else {
                nrow(readxl::read_excel(arquivo))
              }
              tibble(
                data         = data_ref,
                area         = 'beneficios_sociais',
                fonte        = 'INSS',
                serie        = 'requerimentos_pendentes_contagem',
                codigo_serie = NA_integer_,
                valor        = as.numeric(n_linhas)
              )
            },
            error = function(e) NULL
          )
          if (!is.null(resultado)) return(resultado)
        }
      }
    }
  }
  
  warning('[AVISO] Represados INSS: nao encontrado para ', format(data_ref, '%Y/%m'))
  NULL
}

datas_represados <- seq(max(as.Date('2023-01-01'), as.Date(DATA_INICIO)), DATA_FIM, by = 'month')
dados_represados <- map(datas_represados, coletar_represados_mes) |>
  compact() |>
  bind_rows()


# BLOCO 6: Benefícios Indeferidos (INSS) =======================================

## --- Helpers -----------------------------------------------------------------

CATALOGO_IND  <- here('config', 'indeferidos_catalogo.csv')
DIR_IND_HIST  <- file.path(DIR_CACHE, 'indeferidos_hist')

BASE_IND_HIST <- paste0(
  'https://armazenamento-dadosabertos.s3.sa-east-1.amazonaws.com/',
  'PDA_2023_2025/Grupos_de_dados/',
  'Benef%C3%ADcios+indeferidos+entre+dezembro+de+2012+a+novembro+de+2018/'
)

ZIP_HIST_INFO <- list(
  list(nome = 'Indeferidos+2012+e+2013.zip',        anos = 2012:2013),
  list(nome = 'Indeferidos+2014+e+2015.zip',        anos = 2014:2015),
  list(nome = 'Indeferidos+2016+-+2017+e+2018.zip', anos = 2016:2018)
)

montar_tibble_indeferidos <- function(data_ref, n_linhas) {
  tibble(
    data         = data_ref,
    area         = 'beneficios_sociais',
    fonte        = 'INSS',
    serie        = 'beneficios_indeferidos_contagem',
    codigo_serie = NA_integer_,
    valor        = as.numeric(n_linhas)
  )
}


## --- Grupo 0: ZIPs multianuais (2012 a 2018) ---------------------------------

processar_zip_hist_indeferidos <- function(zip_nome, anos_cobertos) {
  dir_zip  <- file.path(DIR_IND_HIST, gsub('[^A-Za-z0-9]', '_', zip_nome))
  sentinel <- file.path(DIR_CACHE, paste0('.ind_hist_', gsub('[^A-Za-z0-9]', '_', zip_nome)))
  
  if (file.exists(sentinel)) return(invisible(NULL))
  
  dir.create(dir_zip, showWarnings = FALSE, recursive = TRUE)
  
  if (length(list.files(dir_zip, pattern = '\\.(txt|TXT)$')) == 0) {
    url     <- paste0(BASE_IND_HIST, zip_nome)
    arq_zip <- tempfile(fileext = '.zip')
    message('[Indeferidos hist] Baixando ', zip_nome, '...')
    ok <- tryCatch(
      {
        httr2::request(paste0(BASE_IND_HIST, zip_nome)) |>
          httr2::req_user_agent(USER_AGENT_NAVEGADOR) |>
          httr2::req_headers(
            Accept            = 'text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,*/*;q=0.8',
            `Accept-Language` = 'pt-BR,pt;q=0.9,en-US;q=0.8,en;q=0.7',
            `Accept-Encoding` = 'gzip, deflate, br'
          ) |>
          httr2::req_timeout(600) |>
          httr2::req_retry(max_tries = 3) |>
          httr2::req_perform(path = arq_zip)
        file.size(arq_zip) > 0
      },
      error = function(e) FALSE
    )
    if (!isTRUE(ok)) {
      warning('[AVISO] Falha ao baixar ', zip_nome)
      return(invisible(NULL))
    }
    extraido_ok <- tryCatch(
      { archive::archive_extract(arq_zip, dir = dir_zip); TRUE },
      error = function(e) FALSE
    )
    if (!extraido_ok) {
      extraido_ok <- tryCatch(
        { unzip(arq_zip, exdir = dir_zip); TRUE },
        error = function(e) FALSE
      )
    }
    if (!extraido_ok) {
      warning('[AVISO] Falha ao extrair (archive e unzip) ', zip_nome)
      return(invisible(NULL))
    }
  }
  
  txt <- list.files(dir_zip, pattern = '\\.(txt|TXT)$', full.names = TRUE, recursive = TRUE)[1]
  if (is.na(txt)) {
    warning('[AVISO] Nenhum TXT em ', zip_nome)
    return(invisible(NULL))
  }
  
  message('[Indeferidos hist] Lendo ', basename(txt), '...')
  raw <- readr::read_delim(
    txt,
    delim          = ';',
    show_col_types = FALSE,
    locale         = readr::locale(encoding = 'latin1')
  )
  
  message('[Indeferidos hist] Colunas: ', paste(names(raw), collapse = ', '))
  
  col_data <- 'Competência indeferimento'
  
  MESES_PT_LOWER <- c(
    'janeiro'  = 1, 'fevereiro' = 2,  'março'    = 3,  'abril'    = 4,
    'maio'     = 5, 'junho'     = 6,  'julho'    = 7,  'agosto'   = 8,
    'setembro' = 9, 'outubro'   = 10, 'novembro' = 11, 'dezembro' = 12
  )
  
  raw |>
    mutate(
      comp     = tolower(trimws(as.character(.data[[col_data]]))),
      mes_nome = gsub('/.*', '', comp),
      ano_g    = gsub('.*/([0-9]{4}).*', '\\1', comp),
      mes_num  = MESES_PT_LOWER[mes_nome],
      mes_g    = sprintf('%02d', as.integer(mes_num))
    ) |>
    filter(!is.na(mes_num), !is.na(ano_g), nchar(ano_g) == 4) |>
    group_by(ano_g, mes_g) |>
    summarise(n = n(), .groups = 'drop') |>
    pwalk(function(ano_g, mes_g, n) {
      cache_path <- file.path(DIR_CACHE,
                              paste0('indeferidos_', ano_g, mes_g, '.rds'))
      if (!file.exists(cache_path)) {
        saveRDS(
          montar_tibble_indeferidos(
            as.Date(paste(ano_g, mes_g, '01', sep = '-')), n
          ),
          cache_path
        )
      }
    })
  
  
  file.create(sentinel)
  message('[Indeferidos hist] Meses cacheados para anos: ',
          paste(anos_cobertos, collapse = ', '))
}

coletar_ind_grupo0 <- function(ano, mes) {
  cache_path <- file.path(DIR_CACHE,
                          paste0('indeferidos_', ano, sprintf('%02d', mes), '.rds'))
  if (file.exists(cache_path)) return(readRDS(cache_path))
  
  info <- keep(ZIP_HIST_INFO, ~ ano %in% .x$anos)
  if (length(info) == 0) {
    warning('[AVISO] Indeferidos hist: ano ', ano, ' fora do intervalo')
    return(NULL)
  }
  
  sentinel <- file.path(DIR_CACHE,
                        paste0('.ind_hist_', gsub('[^A-Za-z0-9]', '_', info[[1]]$nome)))
  
  if (!file.exists(sentinel))
    processar_zip_hist_indeferidos(info[[1]]$nome, info[[1]]$anos)
  
  if (file.exists(cache_path)) readRDS(cache_path)
  else { warning('[AVISO] Indeferidos hist: sem dados para ', ano, '/', mes); NULL }
}


## --- Grupo 1: catálogo (dez/2018 em diante) ----------------------------------

coletar_ind_catalogo <- function(data_ref, catalogo) {
  ano <- as.integer(format(data_ref, '%Y'))
  mes <- as.integer(format(data_ref, '%m'))
  
  entrada <- catalogo |> filter(ano == !!ano, mes == !!mes)
  
  if (nrow(entrada) == 0) {
    warning('[AVISO] Indeferidos catálogo: sem entrada para ', ano, '/', mes)
    return(NULL)
  }
  
  ext <- tolower(entrada$formato[1])
  url <- entrada$link[1]
  
  tryCatch(
    {
      arq <- baixar_arquivo(url, ext)
      
      n <- if (ext == 'zip') {
        dir_temp <- file.path(tempdir(), paste0('ind_', ano, sprintf('%02d', mes)))
        dir.create(dir_temp, showWarnings = FALSE)
        extraido_ok <- tryCatch(
          { archive::archive_extract(arq, dir = dir_temp); TRUE },
          error = function(e) FALSE
        )
        if (!extraido_ok) unzip(arq, exdir = dir_temp)
        arqs_int <- list.files(dir_temp,
                               pattern = '\\.(txt|csv|TXT|CSV|xls|xlsx)$',
                               full.names = TRUE, recursive = TRUE)
        if (length(arqs_int) == 0) stop('Nenhum arquivo extraido do ZIP')
        ext_int <- tolower(tools::file_ext(arqs_int[1]))
        if (ext_int %in% c('txt', 'csv')) {
          nrow(readr::read_delim(arqs_int[1], delim = ';', show_col_types = FALSE,
                                 locale = readr::locale(encoding = 'latin1')))
        } else {
          nrow(readxl::read_excel(arqs_int[1]))
        }
      } else if (ext == 'csv') {
        nrow(readr::read_csv(arq, show_col_types = FALSE))
      } else {
        nrow(readxl::read_excel(arq))
      }
      
      montar_tibble_indeferidos(data_ref, n)
    },
    error = function(e) {
      warning('[AVISO] Indeferidos catálogo ', ano, '/', mes, ': ', conditionMessage(e))
      NULL
    }
  )
}


## --- Execução ----------------------------------------------------------------

catalogo_ind <- readr::read_delim(
  CATALOGO_IND,
  delim          = ';',
  show_col_types = FALSE
) |> filter(!is.na(link))

datas_indeferidos <- seq(max(as.Date('2012-01-01'), as.Date(DATA_INICIO)), DATA_FIM, by = 'month')

dados_indeferidos <- map(datas_indeferidos, function(data_ref) {
  ano    <- as.integer(format(data_ref, '%Y'))
  anomes <- format(data_ref, '%Y%m')
  
  cache_path <- file.path(DIR_CACHE, paste0('indeferidos_', anomes, '.rds'))
  if (file.exists(cache_path)) return(readRDS(cache_path))
  
  resultado <- if (ano <= 2018) {
    coletar_ind_grupo0(ano, as.integer(format(data_ref, '%m')))
  } else {
    coletar_ind_catalogo(data_ref, catalogo_ind)
  }
  
  if (!is.null(resultado)) saveRDS(resultado, cache_path)
  resultado
}) |>
  compact() |>
  bind_rows()


# CONSOLIDAÇÃO E GRAVAÇÃO ======================================================

dados_grupo03 <- bind_rows(
  dados_beps,
  dados_pbf,
  dados_bpc,
  dados_cadu,
  dados_represados,
  dados_indeferidos
)

dir.create(here('data', 'raw'), showWarnings = FALSE, recursive = TRUE)
merge_e_gravar(dados_grupo03, ARQUIVO_SAIDA)
