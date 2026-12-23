# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                       Validação Externa dos Resultados                       #
#                                                                              #
# ============================================================================ #


# --- Pacotes e Configuração ---------------------------------------------------

library(rbcb)
library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(here)

source(here('R', 'comum', 'comum.R'), encoding = 'UTF-8')

DIR_SAIDA <- here('data', 'processed')
DIR_CACHE <- here('data', 'raw', 'input', '10_validacao')
dir.create(DIR_CACHE, showWarnings = FALSE, recursive = TRUE)


# --- Carregando os dados ------------------------------------------------------

iepb <- read_csv(here('data', 'processed', 'iepb_final.csv'),
                 show_col_types = FALSE) |>
  select(
    data,
    iepb     = iepb_peso_arb,     iepb_mm3 = iepb_peso_arb_mm3,
    iepb_zm  = iepb_peso_arb_zm
  )

message('[IEPB] ', nrow(iepb), ' meses | ', min(iepb$data), ' a ', max(iepb$data))


# --- Preparo dos comparadores -------------------------------------------------

# Coleta de dados
# (se o BCB estiver fora do ar, usa a última coleta guardada)
coletar_bcb <- function(serie, nome, data_ini = '2005-01-01') {
  dados <- buscar_com_cache(
    file.path(DIR_CACHE, paste0('sgs_', serie, '.rds')),
    buscar = function() {
      rbcb::get_series(serie, start_date = data_ini) |>
        rename(data = date, valor = !!as.character(serie)) |>
        filter(!is.na(valor)) |>
        mutate(data = as.Date(format(data, '%Y-%m-01')))
    },
    dias_validade = -1,
    etapa         = paste0('BCB ', nome, ' (', serie, ')')
  )
  if (is.null(dados)) stop('[ERRO] ', nome, ' (BCB ', serie, ') indisponivel e sem coleta anterior guardada')
  message('[BCB] ', nome, ' (', serie, '): ', nrow(dados), ' obs | ', min(dados$data), ' a ', max(dados$data))
  dados
}

# ICC: Índice de Confiança do Consumidor (Fecomercio-SP, via BCB)
# Polaridade INVERTIDA: icc_estresse = max(icc) - icc (maior = mais estresse)
dados_icc <- coletar_bcb(4393, 'ICC (Fecomercio-SP)')

# IBC-Br: proxy mensal de atividade econômica (BCB)
# Sem inversão de polaridade — comparação direta
dados_ibcbr <- coletar_bcb(24363, 'IBC-Br')

# Transformação das polaridades
icc <- dados_icc |>
  mutate(icc_estresse = max(valor, na.rm = TRUE) - valor) |>
  select(data, icc_raw = valor, icc_estresse)

ibcbr <- dados_ibcbr |>
  rename(ibcbr = valor)

painel <- iepb |>
  left_join(icc,   by = 'data') |>
  left_join(ibcbr, by = 'data') |>
  filter(!is.na(iepb))

gravar_resultado(painel, file.path(DIR_SAIDA, 'iepb_validacao_mensal.csv'))

message('\n[Painel mensal] ', nrow(painel), ' meses | ',
        sum(!is.na(painel$iepb_zm)),    ' obs IEPB (zm) | ',
        sum(!is.na(painel$icc_estresse)), ' obs ICC | ',
        sum(!is.na(painel$ibcbr)), ' obs IBC-Br')


# --- Correlações e CCF --------------------------------------------------------

message('\n[Correlações contemporâneas]')
cor_matrix <- painel |>
  select(iepb, iepb_zm, icc_estresse, ibcbr) |>
  drop_na() |>
  cor(use = 'pairwise.complete.obs')
print(round(cor_matrix, 3))

# CCF: verifica se IEPB antecipa/é antecipado pelos comparadores (lags -12 a +12 meses)
ccf_result <- function(x_nome, y_nome, lag_max = 12) {
  df <- painel |>
    select(all_of(c(x_nome, y_nome))) |>
    drop_na()
  
  if (nrow(df) < 24) {
    message('[CCF] dados insuficientes para ', x_nome, ' x ', y_nome)
    return(NULL)
  }
  
  res <- ccf(df[[x_nome]], df[[y_nome]], lag.max = lag_max, plot = FALSE)
  
  tibble(
    lag        = as.integer(res$lag[, 1, 1]),
    correlacao = round(res$acf[, 1, 1], 3),
    par        = paste(x_nome, 'vs', y_nome)
  )
}

message('\n[CCF — IEPB vs ICC_estresse e IBC-Br, lags -12 a +12 meses]')
ccf_icc      <- ccf_result('iepb',    'icc_estresse')
ccf_ibcbr    <- ccf_result('iepb',    'ibcbr')
ccf_icc_zm   <- ccf_result('iepb_zm', 'icc_estresse')
ccf_ibcbr_zm <- ccf_result('iepb_zm', 'ibcbr')

if (!is.null(ccf_icc)) {
  message('IEPB (histórico) vs ICC (estresse):')
  print(ccf_icc |> filter(abs(lag) <= 6))
}

if (!is.null(ccf_ibcbr)) {
  message('IEPB (histórico) vs IBC-Br:')
  print(ccf_ibcbr |> filter(abs(lag) <= 6))
}

if (!is.null(ccf_icc_zm)) {
  message('IEPB (janela móvel) vs ICC (estresse):')
  print(ccf_icc_zm |> filter(abs(lag) <= 6))
}

if (!is.null(ccf_ibcbr_zm)) {
  message('IEPB (janela móvel) vs IBC-Br:')
  print(ccf_ibcbr_zm |> filter(abs(lag) <= 6))
}

message('\n[OK] ', file.path(DIR_SAIDA, 'iepb_validacao_mensal.csv'), ' — painel mensal salvo')
