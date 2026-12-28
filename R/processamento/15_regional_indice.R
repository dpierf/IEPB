# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                        Índice regional: cálculo do IEPB                      #
#                                                                              #
# ============================================================================ #

# Mesmo método do 09_indicador.R, com a média de 3 meses aplicada antes da padronização.
# Cada região é comparada com o próprio histórico: um valor alto quer dizer "acima do normal
# desta região", e não "pior que as outras". As funções estão em R/comum/regional.R.

library(dplyr)
library(readr)
library(here)

source(here('R', 'comum', 'comum.R'),    encoding = 'UTF-8')
source(here('R', 'comum', 'regional.R'), encoding = 'UTF-8')

JANELA    <- as.integer(Sys.getenv('IEPB_JANELA_MOVEL', unset = '30'))
COBERTURA <- as.numeric(Sys.getenv('IEPB_COBERTURA_MINIMA', unset = '0.7'))

series <- read_csv(here('data', 'processed', 'regional_series.csv'), show_col_types = FALSE)
fim    <- ultimo_mes_regional(series, COBERTURA)
message('[PERIODO] ', INICIO_REGIONAL, ' a ', fim)

# Uma fonte que perdeu dados faria a série terminar antes do que já foi publicado
arquivo <- here('data', 'processed', 'regional_iepb.csv')
if (file.exists(arquivo)) {
  publicado <- max(read_csv(arquivo, show_col_types = FALSE)$data)
  if (fim < publicado) stop('[ERRO] O indice regional terminaria em ', fim, ', antes do ja publicado (', publicado, ')')
}

future::plan(future::multisession, workers = 4)
resultado <- calcular_regional(series, fim, JANELA)
future::plan(future::sequential)

exigir_meses_consecutivos(unique(resultado$indice$data), 'Indice regional')
gravar_resultado(resultado$indice, here('data', 'processed', 'regional_iepb.csv'))
gravar_resultado(resultado$areas,  here('data', 'processed', 'regional_areas.csv'))

# Indicadores já transformados, em cache, para o 19 dividir o índice sem refazer a conta
cache <- here('data', 'raw', 'input', '13_uf', 'regional_indicadores.rds')
dir.create(dirname(cache), showWarnings = FALSE, recursive = TRUE)
saveRDS(select(resultado$indicadores, unidade, serie, area, data, x), cache)

message('[OK] regional_iepb.csv: ',n_distinct(resultado$indice$unidade), ' unidades, ', n_distinct(resultado$indice$data), ' meses')
print(as.data.frame(resultado$indice |> filter(data == fim) |>
  transmute(unidade, historico = round(iepb, 2), faixa, movel = round(iepb_zm, 2), faixa_zm, pct_estimado)))
