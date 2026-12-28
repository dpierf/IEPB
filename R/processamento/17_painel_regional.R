# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#               Índice regional: dados da página (GitHub Pages)                #
#                                                                              #
# ============================================================================ #

# Gera docs/dados_regional.js e docs/iepb_regional.csv, lidos por docs/regional.html.

library(readr)
library(dplyr)
library(here)

source(here('R', 'comum', 'comum.R'),    encoding = 'UTF-8')
source(here('R', 'comum', 'regional.R'), encoding = 'UTF-8')

DIR_DADOS  <- here('data', 'processed')
DIR_PAINEL <- here('docs')
ler <- function(arquivo) read_csv(file.path(DIR_DADOS, arquivo), show_col_types = FALSE)

regioes  <- carregar_regioes()
areas    <- carregar_areas()
indice   <- ler('regional_iepb.csv')
por_area <- ler('regional_areas.csv')

# O nacional publicado (mensal, sem a média de 3 meses), nos mesmos meses
nacional   <- ler('iepb_final.csv')
area_hist  <- ler('iepb_series_janela_completa.csv')
area_movel <- ler('iepb_series_janela_30meses.csv')
meses <- sort(unique(indice$data))
if (length(setdiff(as.character(meses), as.character(nacional$data))) > 0) stop('[ERRO] O indice nacional nao cobre os meses do regional')

tres <- function(x) round(x, 3)
leitura <- function(d, a, sufixo, coluna) {
  d <- arrange(d, data)
  c(list(indice = tres(d[[paste0('iepb', sufixo)]]), p = tres(d[[paste0('iepb_p', sufixo)]]), r = tres(d[[paste0('iepb_r', sufixo)]]),
         faixa = d[[paste0('faixa', sufixo)]]),
    list(areas = lapply(setNames(areas$area, areas$area), function(k) {
      x <- arrange(filter(a, area == k), data)
      if (!identical(x$data, d$data)) stop('[ERRO] Meses diferentes na area ', k)
      tres(x[[coluna]])
    })))
}
da_unidade <- function(u) {
  d <- filter(indice, unidade == u); a <- filter(por_area, unidade == u)
  if (!identical(sort(d$data), meses)) stop('[ERRO] Meses faltando em ', u)
  list(estimado = arrange(d, data)$pct_estimado, historico = leitura(d, a, '', 'historico'), movel = leitura(d, a, '_zm', 'movel'))
}

n  <- nacional |> filter(data %in% meses) |> arrange(data)
do_nacional <- function(a) lapply(setNames(areas$area, areas$area), function(k) tres(arrange(filter(a, data %in% meses), data)[[k]]))
brasil <- list(
  estimado  = n$pct_estimado,
  historico = list(indice = tres(n$iepb_peso_arb), p = tres(n$iepb_p), r = tres(n$iepb_r), faixa = n$iepb_faixa, areas = do_nacional(area_hist)),
  movel     = list(indice = tres(n$iepb_peso_arb_zm), p = tres(n$iepb_p_zm), r = tres(n$iepb_r_zm), faixa = n$iepb_faixa_zm, areas = do_nacional(area_movel))
)

nomes  <- unique(regioes$regiao)
painel <- list(
  edicao  = format(file.mtime(file.path(DIR_DADOS, 'regional_iepb.csv')), '%Y-%m-%d'),
  janela  = as.integer(Sys.getenv('IEPB_JANELA_MOVEL', unset = '30')),
  datas   = format(meses, '%Y-%m'),
  regioes = lapply(nomes, function(u) list(nome = u, ufs = paste(sort(regioes$uf[regioes$regiao == u]), collapse = ', '))),
  dados   = c(setNames(lapply(nomes, da_unidade), nomes), list(Brasil = brasil)),
  # Linha do gráfico de difusão: o país com as mesmas regras das regiões
  espelho = with(arrange(filter(indice, unidade == ESPELHO), data), list(historico = tres(iepb), movel = tres(iepb_zm)))
)

json <- jsonlite::toJSON(painel, auto_unbox = TRUE, na = 'null', digits = NA)
writeLines(enc2utf8(paste0('window.IEPB_REGIONAL = ', json, ';')), file.path(DIR_PAINEL, 'dados_regional.js'), useBytes = TRUE)
gravar_resultado(filter(indice, unidade != ESPELHO), file.path(DIR_PAINEL, 'iepb_regional.csv'))

message('[OK] Painel regional: ', length(nomes), ' regioes, ', length(meses), ' meses, ate ', format(max(meses), '%m/%Y'))
