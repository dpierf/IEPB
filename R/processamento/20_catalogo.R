# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                        Catálogo das séries de entrada                        #
#                                                                              #
# ============================================================================ #

# Grava data/catalogo.csv: uma linha por série de entrada, com fonte, código, licença, link e período.

library(dplyr)
library(readr)
library(here)

source(here('R', 'comum', 'catalogo_series.R'), encoding = 'UTF-8')

catalogo <- montar_catalogo(carregar_cadastro_series(), here())
write_csv(catalogo, here('data', 'catalogo.csv'), na = '')
message('[OK] data/catalogo.csv: ', nrow(catalogo), ' series, ', n_distinct(catalogo$arquivo), ' arquivos')
