# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#              Contrastes entre as regiões: cálculo e dados da página          #
#                                                                              #
# ============================================================================ #

# Lê regional_series.csv, os denominadores por UF e config/contrastes.csv. Grava contrastes.csv e,
# em docs/, dados_contrastes.js e iepb_contrastes.csv. As funções estão em R/comum/contrastes.R.

library(dplyr)
library(readr)
library(here)

source(here('R', 'comum', 'comum.R'),      encoding = 'UTF-8')
source(here('R', 'comum', 'regional.R'),   encoding = 'UTF-8')
source(here('R', 'comum', 'contrastes.R'), encoding = 'UTF-8')

set.seed(2026)   # os mesmos pesos sorteados em toda execução
ATRASO_MAXIMO <- 12L   # meses que um denominador trimestral pode ficar para trás
DIR_DADOS  <- here('data', 'processed')
DIR_PAINEL <- here('docs')
ler_uf <- function(nome) read_csv(here('data', 'raw', paste0('uf_', nome, '.csv')), show_col_types = FALSE)

regioes  <- carregar_regioes()
areas    <- carregar_areas()
cadastro <- carregar_contrastes()
series   <- read_csv(file.path(DIR_DADOS, 'regional_series.csv'), show_col_types = FALSE)
meses    <- sort(unique(read_csv(file.path(DIR_DADOS, 'regional_iepb.csv'), show_col_types = FALSE)$data))   # os do índice regional


# --- Denominadores ------------------------------------------------------------

meio_do_ano <- function(ano) as.Date(paste0(ano, '-07-01'))
ibge <- ler_uf('denominadores')
trimestral <- function(nome) ibge |> filter(serie == nome) |> transmute(data = mes_central(periodo), uf, valor)
denominadores <- list(
  populacao     = ler_uf('populacao') |> transmute(data = meio_do_ano(ano), uf, valor = populacao),
  massa         = ler_uf('pnad') |> filter(serie == 'massa_nominal') |> transmute(data = mes_central(trimestre), uf, valor),
  carteira      = trimestral('empregados_carteira'),
  contribuintes = trimestral('contribuintes_previdencia'),
  aposentadoria = ibge |> filter(serie == 'renda_aposentadoria') |> transmute(data = meio_do_ano(periodo), uf, valor),
  consumidores  = ler_uf('distribuidoras') |> group_by(uf) |> summarise(valor = sum(consumidores)) |> mutate(data = meio_do_ano(2020))   # fixo
) |> lapply(denominador_regional)

for (nome in c('massa', 'carteira', 'contribuintes')) {
  ultimo <- max(denominadores[[nome]]$data)
  if (meses_entre(ultimo, max(meses)) > ATRASO_MAXIMO) stop('[ERRO] Denominador atrasado demais: ', nome, ' termina em ', ultimo)
}


# --- Cálculo e gravação -------------------------------------------------------

r <- calcular_contrastes(series, denominadores, cadastro, areas, meses)
gravar_resultado(r$total, file.path(DIR_DADOS, 'contrastes.csv'))
gravar_resultado(r$total, file.path(DIR_PAINEL, 'iepb_contrastes.csv'))


# --- Dados da página ----------------------------------------------------------

nomes <- unique(regioes$regiao)
em_ordem <- function(d, coluna, casas = 4) {
  d <- arrange(d, data)
  if (!identical(d$data, meses)) stop('[ERRO] Meses faltando em ', coluna)
  round(d[[coluna]], casas)
}
por_regiao <- function(d, coluna, casas = 4) lapply(setNames(nomes, nomes), function(u) em_ordem(filter(d, unidade == u), coluna, casas))

painel <- list(
  edicao  = format(Sys.Date(), '%Y-%m-%d'),
  datas   = format(meses, '%Y-%m'),
  regioes = lapply(nomes, function(u) list(nome = u, ufs = paste(sort(regioes$uf[regioes$regiao == u]), collapse = ', '))),
  estimado = r$taxas |> filter(unidade == ESPELHO) |> group_by(data) |> summarise(p = round(100 * mean(repetido), 1)) |> arrange(data) |> pull(p),
  pesos   = as.list(setNames(areas$peso, areas$area)),
  total   = por_regiao(r$total, 'contraste'), min = por_regiao(r$total, 'minimo'), max = por_regiao(r$total, 'maximo'),
  areas   = lapply(setNames(areas$area, areas$area), function(a) por_regiao(r$total, a)),
  indicadores = lapply(seq_len(nrow(cadastro)), function(i) {
    k <- cadastro[i, ]; d <- filter(r$taxas, serie == k$serie)
    list(nome = k$nome, un = k$unidade, area = k$area, pol = k$sentido, casas = k$casas,
         dp = signif(r$desvios$desvio[r$desvios$serie == k$serie], 6), ate = format(max(d$data[!d$repetido]), '%Y-%m'),
         brasil = em_ordem(filter(d, unidade == ESPELHO), 'taxa', k$casas + 2), v = por_regiao(d, 'taxa', k$casas + 2))
  })
)
json <- jsonlite::toJSON(painel, auto_unbox = TRUE, na = 'null', digits = NA)
writeLines(enc2utf8(paste0('window.IEPB_CONTRASTES = ', json, ';')), file.path(DIR_PAINEL, 'dados_contrastes.js'), useBytes = TRUE)

message('[OK] Contrastes: ', length(nomes), ' regioes, ', nrow(cadastro), ' indicadores, ate ', format(max(meses), '%m/%Y'))
print(as.data.frame(r$total |> filter(data == max(meses)) |> arrange(-contraste) |> transmute(unidade, contraste = round(contraste, 2), minimo = round(minimo, 2), maximo = round(maximo, 2), grupo)))
