# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                          Normalização de indicadores                         #
#                                                                              #
# ============================================================================ #


# --- Pacotes e Configuração ---------------------------------------------------

library(readr)
library(dplyr)
library(purrr)
library(forecast)
library(lubridate)
library(here)

ARQUIVO_SAIDA <- here('data', 'processed', 'indicadores_normalizados.csv')
dir.create(here('data', 'processed'), showWarnings = FALSE, recursive = TRUE)

ARQUIVOS_RAW <- c(
  'raw_grupo1_credito.csv',    'raw_grupo2_inadimplencia.csv',
  'raw_grupo3_beneficios.csv', 'raw_grupo4_saude.csv',
  'raw_grupo5_trabalho.csv',   'raw_grupo6_servicos.csv',
  'raw_grupo7_custos.csv'
)

SERIES_VARIACAO_ANUAL <- c(
  'rotativo_cartao_saldo', 'concessoes_pessoal_nao_consignado',
  'consignado_inss_concessoes', 'cheque_especial_saldo',
  'auxilio_doenca_concedidos', 'bolsa_familia_familias', 'bolsa_familia_valor',
  'bpc_pcd', 'bpc_idosos', 'cadunico_familias_extrema_pobreza',
  'cadunico_familias_baixa_renda', 'cadunico_familias_acima_meio_sm',
  'requerimentos_pendentes_contagem', 'beneficios_indeferidos_contagem',
  'internacoes_desnutricao', 'internacoes_causas_evitageis', 'internacoes_alcool',
  'nascimentos_maes_adolescentes', 'obitos_causas_externas', 'suicidio',
  'mortalidade_infantil_evitageis',
  'caged_demissao_sjc', 'pnad_massa_rendimento_real',
  'energia_suspensoes', 'glp_p13_preco_medio'
)

SERIES_POLARIDADE_INVERTIDA <- c('pnad_massa_rendimento_real')


# --- Utilitários --------------------------------------------------------------

calcular_variacao_anual <- function(valor) {
  base <- dplyr::lag(valor, 12)
  dplyr::if_else(is.na(base) | base == 0, NA_real_, (valor / base - 1) * 100)
}

calcular_zscore <- function(valor) {
  (valor - mean(valor, na.rm = TRUE)) / sd(valor, na.rm = TRUE)
}

# Preenche uma série até data_fim via forecast (SARIMA, com fallback ETS)
preencher_serie <- function(df, chave, data_fim) {
  df <- arrange(df, data)
  data_max_atual <- max(df$data)
  
  if (data_max_atual >= data_fim) {
    return(df |> mutate(estimado = FALSE))
  }
  
  ano_ini <- as.integer(format(min(df$data), '%Y'))
  mes_ini <- as.integer(format(min(df$data), '%m'))
  serie_ts <- ts(df$valor, start = c(ano_ini, mes_ini), frequency = 12)
  
  h <- interval(data_max_atual, data_fim) %/% months(1)
  
  modelo <- tryCatch(forecast::auto.arima(serie_ts), error = function(e) NULL)
  if (is.null(modelo)) modelo <- tryCatch(forecast::ets(serie_ts), error = function(e) NULL)
  
  if (is.null(modelo)) {
    warning('[AVISO] Preenchimento falhou: ', chave$area, '/', chave$serie)
    return(df |> mutate(estimado = FALSE))
  }
  
  previsao    <- forecast::forecast(modelo, h = h)
  datas_novas <- seq(data_max_atual, by = '1 month', length.out = h + 1)[-1]
  
  novas <- tibble(
    data  = datas_novas,
    valor = as.numeric(previsao$mean)
  )
  
  bind_rows(df |> mutate(estimado = FALSE), novas |> mutate(estimado = TRUE))
}


# --- Etaap 1: Consolidação ----------------------------------------------------

dados_raw <- map_dfr(ARQUIVOS_RAW, function(arq) {
  read_csv(here('data', 'raw', arq), show_col_types = FALSE) |>
    select(data, area, serie, valor)
})

DATA_FIM_IEPB <- floor_date(Sys.Date() %m-% months(1), 'month')

dados_raw <- dados_raw |> filter(data <= DATA_FIM_IEPB)

message('[OK] Consolidado: ', nrow(dados_raw), ' linhas, ',
        n_distinct(dados_raw$serie), ' series | meta: ', DATA_FIM_IEPB)

# Estas safras contêm exlcusões de CNPJs MEI muito altas, devidas a expurgos
DATAS_MEI_OUTLIER <- as.Date(c(
  '2018-02-01',
  '2024-01-01',
  '2025-01-01',
  '2026-01-01'
))

dados_raw <- dados_raw |>
  mutate(valor = if_else(
    serie == 'mei_variacao_mensal' & data %in% DATAS_MEI_OUTLIER,
    NA_real_,
    valor
  ))

# Estas safras têm volumetrias não-esperadas para este indicador
DATAS_DEMISSAO_OUTLIER <- as.Date(c(
  '2014-01-01',  
  '2015-12-01'   
))

dados_raw <- dados_raw |>
  mutate(valor = if_else(
    serie == 'caged_demissao_sjc' & data %in% DATAS_DEMISSAO_OUTLIER,
    NA_real_,
    valor
  ))


# --- Etapa 2: Preenchiemnto (SARIMA) ------------------------------------------

dados_preenchido <- dados_raw |>
  group_by(area, serie) |>
  group_modify(~ preencher_serie(.x, .y, DATA_FIM_IEPB)) |>
  ungroup()

n_estimados <- dados_preenchido |> 
  filter(estimado) |> 
  count(area, serie, name = 'meses_estimados')

if (nrow(n_estimados) > 0) {
  message('[PREENCHIMENTO] Series com meses estimados:')
  print(n_estimados, n = Inf)
}


# --- Etapa 3: Transformações --------------------------------------------------

dados_transformado <- dados_preenchido |>
  arrange(area, serie, data) |>
  group_by(area, serie) |>
  mutate(
    valor_transf = if (unique(serie) %in% SERIES_VARIACAO_ANUAL) {
      calcular_variacao_anual(valor)
    } else {
      valor
    },
    tipo_transf = if (unique(serie) %in% SERIES_VARIACAO_ANUAL) 'variacao_anual' else 'nivel'
  ) |>
  ungroup()


# --- Etapa 4: Polarização e Z-Score -------------------------------------------

dados_normalizados <- dados_transformado |>
  mutate(
    polaridade  = if_else(serie %in% SERIES_POLARIDADE_INVERTIDA, -1, 1),
    valor_polar = valor_transf * polaridade
  ) |>
  group_by(area, serie) |>
  mutate(valor_z = calcular_zscore(valor_polar)) |>
  ungroup()


# --- Etapa 5: Diagnóstico -----------------------------------------------------

diagnostico <- dados_normalizados |>
  filter(!is.na(valor_z)) |>
  group_by(area, serie, tipo_transf) |>
  summarise(
    n          = n(),
    n_estimado = sum(estimado),
    data_min   = min(data),
    data_max   = max(data),
    .groups    = 'drop'
  ) |>
  arrange(area, serie)

print(diagnostico, n = Inf)


# --- Etapa 6: Gravação de Base ------------------------------------------------

saida <- dados_normalizados |>
  select(data, area, serie, valor = valor_z, estimado)

write_csv(saida, ARQUIVO_SAIDA)

message('[OK] indicadores_normalizados.csv gravado | ', nrow(saida), ' linhas')
