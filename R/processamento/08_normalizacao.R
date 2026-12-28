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

source(here('R', 'comum', 'comum.R'), encoding = 'UTF-8')

ARQUIVO_SAIDA    <- here('data', 'processed', 'indicadores_normalizados.csv')
ARQUIVO_EXCECOES <- here('config', 'excecoes_dados.csv')

# Fração mínima de séries com dado observado para um mês ser o último do índice
COBERTURA_MINIMA <- as.numeric(Sys.getenv('IEPB_COBERTURA_MINIMA', unset = '0.7'))

dir.create(here('data', 'processed'), showWarnings = FALSE, recursive = TRUE)

# Transformação e polaridade de cada série vêm do cadastro
INDICADORES  <- carregar_indicadores()
ARQUIVOS_RAW <- unique(INDICADORES$arquivo)

SERIES_VARIACAO_ANUAL       <- INDICADORES$serie[INDICADORES$transformacao == 'variacao_anual']
SERIES_POLARIDADE_INVERTIDA <- INDICADORES$serie[INDICADORES$polaridade == -1]



# --- Utilitários --------------------------------------------------------------

calcular_zscore <- function(valor) {
  (valor - mean(valor, na.rm = TRUE)) / sd(valor, na.rm = TRUE)
}

# Preenche uma série até data_fim via forecast (SARIMA, com fallback ETS)
preencher_serie <- function(df, chave, data_fim) {
  df <- completar_calendario(df)
  data_max_atual <- max(df$data)
  
  if (data_max_atual >= data_fim) {
    return(df)
  }

  ano_ini <- as.integer(format(min(df$data), '%Y'))
  mes_ini <- as.integer(format(min(df$data), '%m'))
  serie_ts <- ts(df$valor, start = c(ano_ini, mes_ini), frequency = 12)
  
  h <- interval(data_max_atual, data_fim) %/% months(1)
  
  modelo <- tryCatch(forecast::auto.arima(serie_ts), error = function(e) NULL)
  if (is.null(modelo)) modelo <- tryCatch(forecast::ets(serie_ts), error = function(e) NULL)
  
  if (is.null(modelo)) {
    warning('[AVISO] Preenchimento falhou: ', chave$area, '/', chave$serie)
    return(df)
  }
  
  previsao    <- forecast::forecast(modelo, h = h)
  datas_novas <- seq(data_max_atual, by = '1 month', length.out = h + 1)[-1]
  
  novas <- tibble(
    data  = datas_novas,
    valor = as.numeric(previsao$mean)
  )
  
  bind_rows(df, novas |> mutate(estimado = TRUE))
}


# --- Etapa 1: Consolidação ----------------------------------------------------

dados_raw <- map_dfr(ARQUIVOS_RAW, function(arq) {
  read_csv(here('data', 'raw', arq), show_col_types = FALSE) |>
    select(data, area, serie, valor)
}) |>
  somar_covid()   # os CSVs brutos guardam as internações evitáveis sem a Covid-19

# Uma chave repetida contaria o mesmo mês duas vezes
duplicadas <- dados_raw |> count(area, serie, data) |> filter(n > 1)
if (nrow(duplicadas) > 0) {
  stop('[ERRO] Meses duplicados nos CSVs brutos: ', paste(unique(duplicadas$serie), collapse = ', '))
}

# Cadastro e dados precisam ter exatamente as mesmas séries
sem_dado     <- setdiff(INDICADORES$serie, dados_raw$serie)
sem_cadastro <- setdiff(dados_raw$serie, INDICADORES$serie)
if (length(c(sem_dado, sem_cadastro)) > 0) {
  stop('[ERRO] config/indicadores.csv e dados brutos nao batem. Sem dado: ',
       paste(sem_dado, collapse = ', '), ' | sem cadastro: ', paste(sem_cadastro, collapse = ', '))
}

# Último mês do índice: o mais recente com cobertura observada suficiente. Sem isso, dados
# brutos antigos fariam o índice ser projetado até o mês passado quase só com estimativas.
fim_por_serie <- dados_raw |>
  filter(!is.na(valor)) |>
  group_by(area, serie) |>
  summarise(fim = max(data), .groups = 'drop')

meses_candidatos <- seq(min(fim_por_serie$fim), floor_date(Sys.Date() %m-% months(1), 'month'), by = 'month')
cobertura        <- map_dbl(meses_candidatos, ~ mean(fim_por_serie$fim >= .x))
if (!any(cobertura >= COBERTURA_MINIMA)) stop('[ERRO] Nenhum mes atinge a cobertura minima de dados.')
DATA_FIM_IEPB    <- max(meses_candidatos[cobertura >= COBERTURA_MINIMA])

dados_raw <- dados_raw |> filter(data <= DATA_FIM_IEPB)

message('[OK] Consolidado: ', nrow(dados_raw), ' linhas, ',
        n_distinct(dados_raw$serie), ' series | meta: ', DATA_FIM_IEPB)

# Meses com problema conhecido na fonte: viram faltantes e são interpolados na Etapa 2
excecoes <- read_csv(ARQUIVO_EXCECOES, show_col_types = FALSE)

if (length(setdiff(excecoes$serie, dados_raw$serie)) > 0) {
  stop('[ERRO] config/excecoes_dados.csv cita series inexistentes: ',
       paste(setdiff(excecoes$serie, dados_raw$serie), collapse = ', '))
}

for (k in seq_len(nrow(excecoes))) {
  alvo <- dados_raw$serie == excecoes$serie[k] &
    dados_raw$data >= excecoes$data_inicio[k] & dados_raw$data <= excecoes$data_fim[k]
  dados_raw$valor[alvo] <- NA_real_
}


# --- Etapa 2: Preenchimento (interpolação e SARIMA) ------------------------------------------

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

gravar_resultado(saida, ARQUIVO_SAIDA)

message('[OK] indicadores_normalizados.csv gravado | ', nrow(saida), ' linhas')
