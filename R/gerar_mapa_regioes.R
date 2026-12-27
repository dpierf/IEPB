# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                 Mapa das nove regiões para a página Contrastes               #
#                                                                              #
# ============================================================================ #

# Uso ocasional: rode só se config/regioes.csv mudar. A rotina mensal não usa este script.
# Junta os estados da malha simplificada do IBGE (~30 KB) e grava docs/mapa_regioes.js.

library(dplyr)
library(here)

source(here('R', 'comum', 'comum.R'),    encoding = 'UTF-8')
source(here('R', 'comum', 'regional.R'), encoding = 'UTF-8')

regioes <- carregar_regioes()
malha   <- jsonlite::fromJSON('https://servicodados.ibge.gov.br/api/v3/malhas/paises/BR?formato=application/json&qualidade=minima&intrarregiao=UF',
                              simplifyVector = FALSE)

# Graus -> pontos do desenho, com a longitude encurtada na latitude média. A página usa a mesma conta nos rótulos
LARGURA <- 460; OESTE <- -74.1; LESTE <- -34.6; NORTE <- 5.4; ENCURTA <- cos(14.5 * pi / 180)
ESCALA  <- LARGURA / ((LESTE - OESTE) * ENCURTA)
arcos <- lapply(malha$arcs, function(a) {
  p <- apply(matrix(unlist(a), ncol = 2, byrow = TRUE), 2, cumsum)
  lon <- malha$transform$translate[[1]] + p[, 1] * malha$transform$scale[[1]]
  lat <- malha$transform$translate[[2]] + p[, 2] * malha$transform$scale[[2]]
  cbind((lon - OESTE) * ENCURTA * ESCALA, (NORTE - lat) * ESCALA)
})

# Cada arco é uma linha de fronteira. O índice negativo indica o mesmo arco, percorrido ao contrário
usos <- bind_rows(lapply(malha$objects[[1]]$geometries, function(g)
  tibble(arco = unlist(g$arcs), regiao = regioes$regiao[match(g$properties$codarea, regioes$codigo_ibge)]))) |>
  mutate(id = if_else(arco >= 0, arco, -arco - 1L))
if (anyNA(usos$regiao)) stop('[ERRO] Estado da malha fora de config/regioes.csv')
trecho <- function(a) { p <- arcos[[if (a >= 0) a + 1L else -a]]; if (a >= 0) p else p[rev(seq_len(nrow(p))), , drop = FALSE] }
linha  <- function(p) paste0('M', paste(sprintf('%.1f %.1f', p[, 1], p[, 2]), collapse = 'L'))
ponta  <- function(p, i) paste(round(p[i, ], 6), collapse = ' ')

# Contorno da região: só os arcos que não separam dois estados dela, emendados até fechar cada anel
contorno <- function(r) {
  livres <- usos |> filter(regiao == r) |> add_count(id) |> filter(n == 1) |> pull(arco) |> lapply(trecho)
  inicio <- vapply(livres, function(p) ponta(p, 1), '')
  aneis  <- character()
  while (length(livres) > 0) {
    anel <- NULL; i <- 1L; origem <- inicio[1]
    repeat {
      p <- livres[[i]]; livres <- livres[-i]; inicio <- inicio[-i]
      anel <- rbind(anel, p[-nrow(p), , drop = FALSE]); fim <- ponta(p, nrow(p))
      if (fim == origem) break
      i <- match(fim, inicio)
      if (is.na(i)) stop('[ERRO] Contorno aberto em ', r)
    }
    seguinte <- c(2:nrow(anel), 1L)
    area <- abs(sum(anel[, 1] * anel[seguinte, 2] - anel[seguinte, 1] * anel[, 2])) / 2
    if (area > 1.5) aneis <- c(aneis, paste0(linha(anel), 'Z'))   # ilhas minúsculas ficam fora
  }
  paste(aneis, collapse = '')
}

nomes    <- unique(regioes$regiao)
internas <- usos |> add_count(id, regiao) |> filter(n == 2) |> distinct(id) |> pull(id)   # divisas entre estados da mesma região
todos    <- do.call(rbind, arcos)
caixa    <- c(floor(min(todos[, 1])) - 2, floor(min(todos[, 2])) - 2, ceiling(diff(range(todos[, 1]))) + 5, ceiling(diff(range(todos[, 2]))) + 5)
mapa <- list(
  composicao = lapply(setNames(nomes, nomes), function(r) paste(sort(regioes$uf[regioes$regiao == r]), collapse = ', ')),
  regioes    = lapply(setNames(nomes, nomes), contorno),
  ufs        = paste(vapply(internas, function(i) linha(arcos[[i + 1L]]), ''), collapse = ''),
  caixa      = caixa, oeste = OESTE, norte = NORTE, px_lon = round(ENCURTA * ESCALA, 4), px_lat = round(ESCALA, 4))
writeLines(enc2utf8(paste0('// Gerado por R/gerar_mapa_regioes.R a partir da malha de estados do IBGE\nwindow.IEPB_MAPA = ',
                           jsonlite::toJSON(mapa, auto_unbox = TRUE, digits = NA), ';')), here('docs', 'mapa_regioes.js'), useBytes = TRUE)
message('[OK] docs/mapa_regioes.js: ', length(nomes), ' regioes, ', length(internas), ' divisas internas')
