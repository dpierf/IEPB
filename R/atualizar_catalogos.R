# ============================================================================ #
# IEPB: atualiza só os links do BEPS e do INSS (config/*_catalogo.csv)         #
#                                                                              #
# O portal do INSS recusa a máquina do GitHub, mas responde no seu computador. #
# Rode este arquivo antes do dia 23 e envie as mudanças pelo GitHub Desktop.   #
# ============================================================================ #

library(here)
source(here('R', 'comum', 'comum.R'),     encoding = 'UTF-8')
source(here('R', 'comum', 'catalogos.R'), encoding = 'UTF-8')

atualizar_catalogos(here('config'))