# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                         Grupo 07 - Custo de Vida                             #
#                                                                              #
# ============================================================================ #

# --- Pacotes e Configuração ---------------------------------------------------

library(httr2)
library(rvest)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(sidrar)
library(here)

DATA_INICIO   <- Sys.getenv('IEPB_DATA_INICIO', unset = '2003-01-01')
DATA_FIM      <- as.Date(format(Sys.Date(), '%Y-%m-%d'))
ARQUIVO_SAIDA <- here('data', 'raw', 'raw_grupo7_custos.csv')

DIR_CACHE <- here('data', 'raw', 'input', '07_custos')
dir.create(DIR_CACHE, showWarnings = FALSE, recursive = TRUE)

AREA_NOME <- 'custo_vida'

# Idade máxima (dias) para reaproveitar um cache de fonte cumulativa
DIAS_VALIDADE_CACHE <- as.integer(Sys.getenv('IEPB_DIAS_VALIDADE_CACHE', '25'))

limpar_valor_br <- function(x) {
  x <- gsub('[^0-9,]', '', x)
  x <- gsub(',', '.', x)
  as.numeric(x)
}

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

# Reaproveita um cache .rds só se ainda estiver dentro da validade (idade);
# caso contrário, retorna NULL para forçar nova busca.
ler_cache_se_valido <- function(cache_path, dias_validade = DIAS_VALIDADE_CACHE) {
  if (!file.exists(cache_path)) return(NULL)
  idade_dias <- as.numeric(difftime(Sys.time(), file.info(cache_path)$mtime, units = 'days'))
  if (idade_dias <= dias_validade) return(readRDS(cache_path))
  NULL
}


# BLOCO 1: DIEESE ==============================================================

## --- Cesta Básica ------------------------------------------------------------

URL_DIEESE_CESTA <- 'https://www.dieese.org.br/cesta/cidade'

CODIGOS_CIDADES_DIEESE <- c(
  'Aracaju' = 16, 'Belem' = 13, 'Belo Horizonte' = 2, 'Boa Vista' = 22,
  'Brasilia' = 9, 'Campo Grande' = 19, 'Cuiaba' = 25, 'Curitiba' = 4,
  'Florianopolis' = 1, 'Fortaleza' = 11, 'Goiania' = 10, 'Joao Pessoa' = 3,
  'Macapa' = 21, 'Maceio' = 28, 'Manaus' = 17, 'Natal' = 15,
  'Palmas' = 26, 'Porto Alegre' = 5, 'Porto Velho' = 23, 'Recife' = 12,
  'Rio Branco' = 20, 'Rio de Janeiro' = 6, 'Salvador' = 7, 'Sao Luis' = 27,
  'Sao Paulo' = 8, 'Teresina' = 24, 'Vitoria' = 14
)

consultar_dieese_cesta <- function(codigo_cidade, data_inicial, data_final) {
  resp <- httr2::request(URL_DIEESE_CESTA) |>
    httr2::req_user_agent(paste0(
      'Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 ',
      '(KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36'
    )) |>
    httr2::req_retry(
      max_tries    = 5,
      backoff      = \(tentativa) 5 * tentativa,   # 5s, 10s, 15s, 20s...
      is_transient = \(resp) httr2::resp_status(resp) %in% c(403, 429, 500, 502, 503, 504)
    ) |>
    httr2::req_body_form(
      farinha     = 'true',
      cidades     = as.character(codigo_cidade),
      tipoDado    = '4',
      produtos    = '1',
      dataInicial = data_inicial,
      dataFinal   = data_final
    ) |>
    httr2::req_timeout(60) |>
    httr2::req_perform()
  
  resp |>
    httr2::resp_body_html() |>
    rvest::html_element('table#dados') |>
    rvest::html_table()
}

processar_tabela_dieese <- function(tabela, nome_cidade) {
  names(tabela) <- c('periodo', 'valor')
  
  tabela |>
    filter(grepl('^\\d{2}-\\d{4}$', periodo)) |>
    mutate(
      mes    = as.integer(substr(periodo, 1, 2)),
      ano    = as.integer(substr(periodo, 4, 7)),
      data   = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
      valor  = limpar_valor_br(valor),
      cidade = nome_cidade
    ) |>
    select(data, cidade, valor)
}

coletar_cesta_basica <- function() {
  data_inicial_fmt <- format(as.Date(DATA_INICIO), '%m%Y')
  data_final_fmt   <- format(DATA_FIM, '%m%Y')
  
  resultados <- purrr::imap(CODIGOS_CIDADES_DIEESE, function(codigo, cidade) {
    cache_path <- file.path(DIR_CACHE, paste0('dieese_cesta_', codigo, '.rds'))
    cache_valido <- ler_cache_se_valido(cache_path)
    if (!is.null(cache_valido)) return(cache_valido)
    
    message('[DIEESE] Cesta básica — ', cidade, '...')
    Sys.sleep(1)  # espacamento preventivo entre cidades (mesmo dominio, 26 requisicoes seguidas)
    
    resultado <- tryCatch(
      {
        tabela <- consultar_dieese_cesta(codigo, data_inicial_fmt, data_final_fmt)
        processar_tabela_dieese(tabela, cidade)
      },
      error = function(e) {
        warning('[AVISO] DIEESE cesta — ', cidade, ': ', conditionMessage(e))
        NULL
      }
    )
    
    if (!is.null(resultado)) saveRDS(resultado, cache_path)
    resultado
  })
  
  bind_rows(compact(resultados))
}

dados_cesta <- coletar_cesta_basica() |>
  group_by(data) |>
  summarise(
    cesta_media  = mean(valor, na.rm = TRUE),
    cesta_desvio = sd(valor,   na.rm = TRUE),
    n_cidades    = n(),
    .groups = 'drop'
  )


## --- Salário Mínimo ----------------------------------------------------------

URL_DIEESE_SM <- 'https://www.dieese.org.br/analisecestabasica/salarioMinimo.html'

MESES_PT <- c(
  'Janeiro' = 1, 'Fevereiro' = 2, 'Março' = 3, 'Abril' = 4,
  'Maio' = 5, 'Junho' = 6, 'Julho' = 7, 'Agosto' = 8,
  'Setembro' = 9, 'Outubro' = 10, 'Novembro' = 11, 'Dezembro' = 12
)

coletar_salario_minimo <- function() {
  cache_path <- file.path(DIR_CACHE, 'dieese_salario_minimo.rds')
  cache_valido <- ler_cache_se_valido(cache_path)
  if (!is.null(cache_valido)) {
    message('[DIEESE] Salário mínimo: cache válido')
    return(cache_valido)
  }
  
  message('[DIEESE] Salário mínimo: baixando...')
  
  # Pequena pausa: essa chamada vem logo apos 26 requisicoes seguidas ao
  # mesmo dominio (cesta basica por cidade), o que pode acionar rate
  # limiting do lado do DIEESE.
  Sys.sleep(3)
  
  tabela_raw <- httr2::request(URL_DIEESE_SM) |>
    httr2::req_user_agent(paste0(
      'Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 ',
      '(KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36'
    )) |>
    httr2::req_retry(
      max_tries    = 5,
      backoff      = \(tentativa) 5 * tentativa,   # 5s, 10s, 15s, 20s...
      is_transient = \(resp) httr2::resp_status(resp) %in% c(403, 429, 500, 502, 503, 504)
    ) |>
    httr2::req_timeout(60) |>
    httr2::req_perform() |>
    httr2::resp_body_html() |>
    rvest::html_element('table') |>
    rvest::html_table()
  
  names(tabela_raw) <- c('periodo', 'sm_nominal', 'sm_necessario')
  
  resultado <- tabela_raw |>
    mutate(ano = if_else(grepl('^\\d{4}$', periodo), periodo, NA_character_)) |>
    fill(ano, .direction = 'down') |>
    filter(periodo %in% names(MESES_PT)) |>
    mutate(
      mes           = MESES_PT[periodo],
      data          = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
      sm_nominal    = limpar_valor_br(sm_nominal),
      sm_necessario = limpar_valor_br(sm_necessario)
    ) |>
    select(data, sm_nominal, sm_necessario) |>
    arrange(data)
  
  saveRDS(resultado, cache_path)
  resultado
}

dados_sm <- coletar_salario_minimo()


# BLOCO 2: INPC/IBGE ===========================================================

VAR_ALUGUEL <- 44
CAT_ALUGUEL <- 7448

TABELAS_INPC_ALUGUEL <- list(
  list(tabela = 653,  periodo = '200301-200606'),
  list(tabela = 2951, periodo = '200607-201112'),
  list(tabela = 1100, periodo = '201201-201912'),
  list(tabela = 7063, periodo = paste0('202001-', format(DATA_FIM, '%Y%m')))
)

coletar_aluguel_inpc <- function() {
  resultados <- map(TABELAS_INPC_ALUGUEL, function(info) {
    cache_path <- file.path(DIR_CACHE, paste0('inpc_aluguel_', info$tabela, '.rds'))
    
    # Tabela 7063 e a unica com periodo em aberto (202001-DATA_FIM); as
    # demais cobrem periodos historicos fechados e nunca mudam.
    eh_periodo_aberto <- info$tabela == 7063
    if (!eh_periodo_aberto && file.exists(cache_path)) return(readRDS(cache_path))
    
    message('[INPC] Aluguel — tabela ', info$tabela, '...')
    
    resultado <- tryCatch(
      {
        dados <- sidrar::get_sidra(
          x        = info$tabela,
          variable = VAR_ALUGUEL,
          period   = info$periodo,
          category = list(CAT_ALUGUEL),
          geo      = 'Brazil'
        )
        saveRDS(dados, cache_path)
        dados
      },
      error = function(e) {
        warning('[AVISO] INPC aluguel tabela ', info$tabela, ': ', conditionMessage(e))
        NULL
      }
    )
    resultado
  })
  
  bind_rows(compact(resultados))
}

series_aluguel <- coletar_aluguel_inpc() |>
  transmute(
    data  = as.Date(paste0(`Mês (Código)`, '01'), format = '%Y%m%d'),
    valor = as.numeric(Valor)
  ) |>
  filter(!is.na(data)) |>
  distinct(data, .keep_all = TRUE) |>
  arrange(data) |>
  mutate(
    area       = AREA_NOME,
    fonte      = 'IBGE/INPC',
    serie      = 'aluguel_residencial_var',
    codigo_serie = NA_integer_
  ) |>
  select(data, area, fonte, serie, codigo_serie, valor)


# CONSOLIDAÇÃO E GRAVAÇÃO ======================================================

## --- Indicadores 1 e 2: cesta básica × salário mínimo ------------------------
agregado_cesta <- dados_cesta |>
  inner_join(dados_sm, by = 'data') |>
  mutate(
    cesta_basica_sm_ratio  = cesta_media  / sm_nominal,
    cesta_basica_desvio_sm = cesta_desvio / sm_nominal
  )

series_cesta <- bind_rows(
  agregado_cesta |>
    transmute(data, valor = cesta_basica_sm_ratio,  serie = 'cesta_basica_sm_ratio'),
  agregado_cesta |>
    transmute(data, valor = cesta_basica_desvio_sm, serie = 'cesta_basica_desvio_sm')
) |>
  mutate(area = AREA_NOME, fonte = 'DIEESE', codigo_serie = NA_integer_) |>
  select(data, area, fonte, serie, codigo_serie, valor)


## --- Indicador 3: salário mínimo necessário ----------------------------------
series_sm <- dados_sm |>
  transmute(
    data,
    valor      = sm_necessario / sm_nominal,
    area       = AREA_NOME,
    fonte      = 'DIEESE',
    serie      = 'sm_necessario_ratio',
    codigo_serie = NA_integer_
  ) |>
  select(data, area, fonte, serie, codigo_serie, valor)


dados_grupo07 <- bind_rows(
  series_cesta, 
  series_sm, 
  series_aluguel
) |>
  filter(data >= as.Date(DATA_INICIO), data <= DATA_FIM)

dir.create(here('data', 'raw'), showWarnings = FALSE, recursive = TRUE)
merge_e_gravar(dados_grupo07, ARQUIVO_SAIDA)
