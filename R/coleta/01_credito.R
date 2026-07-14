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

# DATA_INICIO pode ser sobreposta pelo orquestrador (reprocessamento parcial)
# via variável de ambiente IEPB_DATA_INICIO; sem ela, roda a série completa.
DATA_INICIO   <- Sys.getenv('IEPB_DATA_INICIO', unset = '2003-01-01')
DATA_FIM      <- format(Sys.Date(), '%Y-%m-%d')
ARQUIVO_SAIDA <- here('data', 'raw', 'raw_grupo1_credito.csv')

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


# --- Fontes de dados ----------------------------------------------------------

series_credito <- list(
  rotativo_cartao_saldo              = 20587, # Saldo de crédito rotativo: cartão de crédito
  concessoes_pessoal_nao_consignado  = 20666, # Concessões de crédito pessoal: não consignado 
  juros_cartao_rotativo              = 22019, # Taxa média de juros do cartão rotativo
  comprometimento_renda_familias     = 29035, # Comprometimento de renda com serviço da dívida
  consignado_inss_concessoes         = 20578, # Volume de operações consignadas para INSS  
  cheque_especial_saldo              = 20573  # Saldo de cheque especial utilizado
)


# --- Funções ------------------------------------------------------------------

coletar_serie <- function(nome, codigo, inicio, fim) {
  tryCatch(
    {
      dado <- rbcb::get_series(
        code       = codigo,
        start_date = inicio,
        end_date   = fim
      )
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
