# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                 Índice regional: comparação com o índice nacional            #
#                                                                              #
# ============================================================================ #

# O "Brasil espelho" usa as regras e os substitutos regionais. Aqui ele é comparado aos
# indicadores nacionais oficiais, tratados com a mesma janela de 3 meses. Se os dois se
# afastarem demais, o script falha e a edição regional anterior é mantida.

library(dplyr)
library(readr)
library(here)

source(here('R', 'comum', 'comum.R'),    encoding = 'UTF-8')
source(here('R', 'comum', 'regional.R'), encoding = 'UTF-8')

CORRELACAO_MINIMA <- 0.85   # em 12/2026: 0,96 no histórico e 0,94 na janela móvel
JANELA <- as.integer(Sys.getenv('IEPB_JANELA_MOVEL', unset = '30'))

regional <- read_csv(here('data', 'processed', 'regional_iepb.csv'), show_col_types = FALSE)
fim      <- max(regional$data)
espelho  <- read_csv(here('data', 'processed', 'regional_series.csv'), show_col_types = FALSE) |> filter(unidade == ESPELHO)

indicadores <- carregar_indicadores() |> filter(usar_pca == 'sim')
oficial <- bind_rows(lapply(unique(indicadores$arquivo), function(a) read_csv(here('data', 'raw', a), show_col_types = FALSE)[, COLUNAS_RAW])) |>
  filter(serie %in% indicadores$serie, data >= as.Date('2012-01-01')) |>
  transmute(unidade = 'oficial', serie, data, valor) |>
  somar_covid()   # como no 08

future::plan(future::multisession, workers = 4)
r <- calcular_regional(bind_rows(espelho, oficial), fim, JANELA)
future::plan(future::sequential)

# Correlação entre espelho e oficial, nas duas leituras
comparar <- function(d, nome, historico, movel) {
  d <- d |> rename(nome = all_of(nome), historico = all_of(historico), movel = all_of(movel)) |> select(unidade, nome, data, historico, movel)
  inner_join(filter(d, unidade == ESPELHO), filter(d, unidade == 'oficial'), by = c('nome', 'data'), suffix = c('', '_o')) |>
    group_by(nome) |>
    summarise(cor_historico = cor(historico, historico_o), cor_movel = cor(movel, movel_o), .groups = 'drop')
}
validacao <- bind_rows(
  comparar(mutate(r$indice, nome_ = 'IEPB'), 'nome_', 'iepb', 'iepb_zm') |> mutate(nivel = 'indice'),
  comparar(r$areas, 'area', 'historico', 'movel')                        |> mutate(nivel = 'area'),
  comparar(r$indicadores, 'indicador', 'z', 'zm')                        |> mutate(nivel = 'indicador')
) |> select(nivel, nome, cor_historico, cor_movel)

gravar_resultado(validacao, here('data', 'processed', 'regional_validacao.csv'))
print(as.data.frame(mutate(validacao, across(starts_with('cor'), ~ round(.x, 2)))))

indice <- filter(validacao, nivel == 'indice')
if (min(indice$cor_historico, indice$cor_movel) < CORRELACAO_MINIMA) {
  stop('[ERRO] O espelho se afastou do indice oficial: correlacao de ', round(indice$cor_historico, 2), ' e ', round(indice$cor_movel, 2))
}
message('[OK] Espelho x oficial: ', round(indice$cor_historico, 3), ' (historico) e ', round(indice$cor_movel, 3), ' (janela movel)')
