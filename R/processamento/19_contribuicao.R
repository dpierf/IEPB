# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#        Contribuição das regiões: cálculo e dados da página Regiões           #
#                                                                              #
# ============================================================================ #

# Grava regional_contribuicao.csv e, em docs/, dados_contribuicao.js e iepb_contribuicao.csv.
# Usa os indicadores transformados que o 15 deixou em cache; sem eles, refaz a conta.

library(dplyr)
library(readr)
library(here)

source(here('R', 'comum', 'comum.R'),        encoding = 'UTF-8')
source(here('R', 'comum', 'regional.R'),     encoding = 'UTF-8')
source(here('R', 'comum', 'contribuicao.R'), encoding = 'UTF-8')

AJUSTE_MAXIMO <- 0.10   # ajuste médio aceito, como fração do tamanho médio das contribuições
DIR_DADOS  <- here('data', 'processed')
DIR_PAINEL <- here('docs')
ler_uf <- function(nome) read_csv(here('data', 'raw', paste0('uf_', nome, '.csv')), show_col_types = FALSE)

regioes     <- carregar_regioes()
nomes       <- unique(regioes$regiao)
areas       <- carregar_areas()
indicadores <- carregar_indicadores()
indice      <- read_csv(file.path(DIR_DADOS, 'regional_iepb.csv'), show_col_types = FALSE)
meses       <- sort(unique(indice$data))
series      <- read_csv(file.path(DIR_DADOS, 'regional_series.csv'), show_col_types = FALSE)
excecoes    <- read_csv(here('config', 'excecoes_dados.csv'), show_col_types = FALSE)


# --- Indicadores transformados ------------------------------------------------

confere <- function(partes) {
  soma <- partes |> group_by(data) |> summarise(soma = sum(contribuicao)) |> inner_join(filter(indice, unidade == ESPELHO), by = 'data')
  nrow(soma) == length(meses) && max(abs(soma$soma - soma$iepb)) < 1e-4
}


# --- Peso de cada região em cada indicador ------------------------------------

por_regiao <- function(d, coluna) d |> inner_join(regioes, by = 'uf') |> group_by(unidade = regiao, data) |> summarise(valor = sum(.data[[coluna]]), .groups = 'drop')
anos      <- 2011:as.integer(format(max(meses), '%Y'))
populacao <- ler_uf('populacao') |> group_by(uf) |> reframe(p = approx(ano, populacao, anos, rule = 2)$y, data = as.Date(paste0(anos, '-07-01'))) |> por_regiao('p')
pop_mes   <- function(m) bind_rows(lapply(nomes, function(u) tibble(unidade = u, data = m, pop = peso_nos_meses(filter(populacao, unidade == u), m))))
scr       <- ler_uf('scr')
carteira  <- function(filtro) por_regiao(scr[filtro, ], 'ativa')
pnad      <- ler_uf('pnad') |> tidyr::pivot_wider(names_from = serie, values_from = valor) |> mutate(data = mes_central(trimestre))
ocupados  <- por_regiao(pnad, 'ocupados')
massa     <- por_regiao(pnad, 'massa_nominal')
renda_pop <- inner_join(massa, rename(ocupados, o = valor), by = c('unidade', 'data')) |> left_join(pop_mes(unique(massa$data)), by = c('unidade', 'data')) |>
  transmute(unidade, data, valor = pop * valor / o)   # cesta / renda: o denominador é a renda por ocupado, e a cesta é ponderada pela população
consumidores <- ler_uf('distribuidoras') |> mutate(data = as.Date('2020-01-01')) |> por_regiao('consumidores')

denominador <- list(   # indicadores de nível: o que está embaixo da fração
  inadimplencia_total_pf                  = carteira(scr$livre == 1),
  inadimplencia_cheque_especial_pf        = carteira(scr$tipo == 'cheque'),
  inadimplencia_cartao_rotativo_pf        = carteira(scr$tipo == 'rotativo'),
  inadimplencia_pessoal_nao_consignado_pf = carteira(scr$tipo == 'pessoal'),
  inadimplencia_desconto_cheques_pf       = carteira(scr$tipo == 'desconto'),
  scr_inadimplencia_pf_ratio              = carteira(rep(TRUE, nrow(scr))),
  scr_ativo_problematico_pf_ratio         = carteira(rep(TRUE, nrow(scr))),
  caged_rotatividade_ratio                = por_regiao(ler_uf('caged'), 'admissoes'),
  pnad_taxa_informalidade                 = ocupados,
  pnad_taxa_subutilizacao                 = por_regiao(filter(pnad, !is.na(forca_ampliada)), 'forca_ampliada'),
  proxy_comprometimento                   = massa,
  proxy_juros_exposicao                   = massa,
  energia_inadimplencia_pct               = consumidores,
  cesta_basica_sm_ratio                   = populacao,
  proxy_cesta_renda                       = renda_pop,
  aluguel_residencial_var                 = populacao,
  proxy_alimentos_12m                     = populacao
)

for (k in seq_len(nrow(excecoes))) {   # os meses que o índice também ignora
  series <- filter(series, !(serie == excecoes$serie[k] & data >= excecoes$data_inicio[k] & data <= excecoes$data_fim[k]))
}
em_variacao <- indicadores$serie[indicadores$usar_pca == 'sim' & indicadores$transformacao == 'variacao_anual']
usadas      <- unique(series$serie[coalesce(unname(SUBSTITUTOS[series$serie]), series$serie) %in% indicadores$serie[indicadores$usar_pca == 'sim']])
sem_peso    <- setdiff(usadas, c(em_variacao, names(denominador)))
if (length(sem_peso) > 0) stop('[ERRO] Indicador sem peso regional definido: ', paste(sem_peso, collapse = ', '))

pesos <- bind_rows(lapply(usadas, function(s) {
  if (s %in% names(denominador)) return(pesos_de_nivel(denominador[[s]], meses) |> mutate(serie = s))
  d <- filter(series, serie == s)
  if (s == 'glp_p13_preco_medio') {   # preço médio: o "total" é preço x população
    d <- d |> filter(unidade != ESPELHO) |> left_join(pop_mes(unique(d$data)), by = c('unidade', 'data')) |> mutate(valor = valor * pop)
  }
  pesos_de_variacao(d, meses, suavizar = !s %in% SERIES_TRIMESTRAIS, total_do_espelho = s == 'beneficios_indeferidos_contagem') |> mutate(serie = s)
}))


# --- Cálculo e conferência ----------------------------------------------------

cache  <- here('data', 'raw', 'input', '13_uf', 'regional_indicadores.rds')
partes <- if (file.exists(cache)) tryCatch(dividir_indice(readRDS(cache), pesos, areas), error = function(e) NULL)
if (is.null(partes) || !confere(partes)) {
  message('[CONTRIBUICAO] Cache do 15 ausente ou de outra edicao: refazendo os indicadores')
  future::plan(future::multisession, workers = 4)
  prontas <- calcular_regional(read_csv(file.path(DIR_DADOS, 'regional_series.csv'), show_col_types = FALSE), max(meses),
                               as.integer(Sys.getenv('IEPB_JANELA_MOVEL', unset = '30')))$indicadores
  future::plan(future::sequential)
  partes <- dividir_indice(prontas, pesos, areas)
}
if (!confere(partes)) stop('[ERRO] A soma das regioes nao fecha com o Brasil espelho')

resultado <- variar_contribuicao(partes)
total     <- filter(resultado, area == 'total', !is.na(variacao))
ajuste    <- mean(abs(total$ajuste)) / mean(abs(total$variacao))
message('[AJUSTE] ', round(100 * ajuste, 1), '% do tamanho medio das contribuicoes; maior: ', round(max(abs(total$ajuste)), 3))
if (ajuste > AJUSTE_MAXIMO) stop('[ERRO] Ajuste grande demais: os pesos nao explicam o indice do pais')

# Quanto caberia a cada região só pela população
esperado <- total |> left_join(pop_mes(sort(unique(total$data))), by = c('unidade', 'data')) |> group_by(data) |>
  mutate(populacao = pop / sum(pop)) |> ungroup() |> select(unidade, data, populacao)
final <- resultado |> transmute(unidade, data, area, contribuicao, variacao_12m = variacao) |> arrange(unidade, area, data)
gravar_resultado(final, file.path(DIR_DADOS, 'regional_contribuicao.csv'))
gravar_resultado(final, file.path(DIR_PAINEL, 'iepb_contribuicao.csv'))


# --- Dados da página ----------------------------------------------------------

datas <- sort(unique(total$data))
em_lista <- function(d, coluna, casas = 4) lapply(setNames(nomes, nomes), function(u) {
  x <- arrange(filter(d, unidade == u), data)
  if (!identical(x$data, datas)) stop('[ERRO] Meses faltando em ', u)
  round(x[[coluna]], casas)
})
painel <- list(
  edicao    = format(Sys.Date(), '%Y-%m-%d'),
  datas     = format(datas, '%Y-%m'),
  populacao = em_lista(esperado, 'populacao'),
  variacao  = lapply(setNames(c('total', areas$area), c('total', areas$area)), function(a) em_lista(filter(resultado, area == a, !is.na(variacao)), 'variacao'))
)
json <- jsonlite::toJSON(painel, auto_unbox = TRUE, na = 'null', digits = NA)
writeLines(enc2utf8(paste0('window.IEPB_CONTRIBUICAO = ', json, ';')), file.path(DIR_PAINEL, 'dados_contribuicao.js'), useBytes = TRUE)

message('[OK] Contribuicao: ', length(nomes), ' regioes, ', length(datas), ' meses, ate ', format(max(datas), '%m/%Y'))
print(as.data.frame(total |> filter(data == max(datas)) |> arrange(-variacao) |> transmute(unidade, variacao = round(variacao, 3), ajuste = round(ajuste, 4))))
