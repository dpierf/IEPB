# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                              Grupo 01 - Crédito                              #
#                                                                              #
# ============================================================================ #

# --- Pacotes e Configuração ---------------------------------------------------

library(rbcb)
library(dplyr)
library(readr)
library(purrr)
library(here)
library(data.table)

source(here('R', 'comum', 'comum.R'), encoding = 'UTF-8')

# DATA_INICIO pode ser sobreposta pelo orquestrador (reprocessamento parcial)
# via variável de ambiente IEPB_DATA_INICIO; sem ela, roda a série completa.
DATA_INICIO   <- Sys.getenv('IEPB_DATA_INICIO', unset = '2003-01-01')
DATA_FIM      <- format(Sys.Date(), '%Y-%m-%d')
ARQUIVO_SAIDA <- here('data', 'raw', 'raw_grupo1_credito.csv')


# --- Fontes de dados ----------------------------------------------------------

# Códigos SGS em config/indicadores.csv
series_credito <- codigos_sgs('credito')


# --- Funções ------------------------------------------------------------------

coletar_serie <- function(nome, codigo, inicio, fim) {
  tryCatch(
    {
      dado <- repetir(\() rbcb::get_series(
        code       = codigo,
        start_date = inicio,
        end_date   = fim
      ))
      dado |>
        rename(valor = 2) |>
        mutate(
          serie        = nome,
          codigo_serie = as.integer(codigo),
          area         = 'credito'
        ) |>
        select(data = date, area, serie, codigo_serie, valor)
    },
    error = function(e) {
      warning(
        '[AVISO] Serie indisponivel: ', nome,
        ' (BCB ', codigo, '). Erro: ', conditionMessage(e)
      )
      NULL
    }
  )
}


# --- Coleta e Salvamento ------------------------------------------------------

dados_grupo01 <- imap(series_credito, ~ coletar_serie(.y, .x, DATA_INICIO, DATA_FIM)) |>
  compact() |>
  bind_rows() |>
  data.table()

dir.create(here('data', 'raw'), showWarnings = FALSE, recursive = TRUE)
merge_e_gravar(dados_grupo01, ARQUIVO_SAIDA)
encerrar_coleta(ARQUIVO_SAIDA)
