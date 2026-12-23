# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                        Dados do Painel (GitHub Pages)                        #
#                                                                              #
# ============================================================================ #

# Gera docs/dados.js e docs/iepb_final.csv, lidos por docs/index.html. A página não
# precisa ser refeita a cada mês: basta atualizar estes dois arquivos.


# --- Pacotes e Configuração ---------------------------------------------------

library(readr)
library(dplyr)
library(here)

source(here('R', 'comum', 'comum.R'), encoding = 'UTF-8')

DIR_DADOS  <- here('data', 'processed')
DIR_PAINEL <- here('docs')
dir.create(DIR_PAINEL, showWarnings = FALSE)


# --- Leitura ------------------------------------------------------------------

final <- read_csv(file.path(DIR_DADOS, 'iepb_final.csv'), show_col_types = FALSE)
areas <- carregar_areas()

# Scores de área nos mesmos meses do índice
ler_areas <- function(arquivo) {
  scores <- read_csv(file.path(DIR_DADOS, arquivo), show_col_types = FALSE) |>
    semi_join(final, by = 'data') |>
    arrange(data)
  if (!identical(scores$data, final$data)) stop('[ERRO] ', arquivo, ' nao cobre os meses de iepb_final.csv')
  scores
}

areas_hist  <- ler_areas('iepb_series_janela_completa.csv')
areas_movel <- ler_areas('iepb_series_janela_30meses.csv')


# --- Gravação -----------------------------------------------------------------

arredondar <- function(df, colunas) as.list(lapply(df[colunas], round, digits = 3))

painel <- list(
  edicao    = format(file.mtime(file.path(DIR_DADOS, 'iepb_final.csv')), '%Y-%m-%d'),
  janela    = as.integer(Sys.getenv('IEPB_JANELA_MOVEL', unset = '30')),
  datas     = format(final$data, '%Y-%m'),
  estimado  = final$pct_estimado,
  historico = c(
    list(indice = round(final$iepb_peso_arb, 3), p = round(final$iepb_p, 3), r = round(final$iepb_r, 3),
         faixa = final$iepb_faixa),
    list(areas = arredondar(areas_hist, areas$area))
  ),
  movel     = c(
    list(indice = round(final$iepb_peso_arb_zm, 3), p = round(final$iepb_p_zm, 3), r = round(final$iepb_r_zm, 3),
         faixa = final$iepb_faixa_zm),
    list(areas = arredondar(areas_movel, areas$area))
  ),
  pesos     = as.list(setNames(areas$peso, areas$area)),
  blocos    = as.list(setNames(areas$bloco, areas$area))
)

json <- jsonlite::toJSON(painel, auto_unbox = TRUE, na = 'null', digits = NA)
writeLines(enc2utf8(paste0('window.IEPB = ', json, ';')), file.path(DIR_PAINEL, 'dados.js'), useBytes = TRUE)
file.copy(file.path(DIR_DADOS, 'iepb_final.csv'), file.path(DIR_PAINEL, 'iepb_final.csv'), overwrite = TRUE)

message('[OK] Painel: ', nrow(final), ' meses, ate ', format(max(final$data), '%m/%Y'))
