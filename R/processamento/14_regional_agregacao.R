# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                    Índice regional: das UFs para as regiões                  #
#                                                                              #
# ============================================================================ #

# Lê data/raw/uf_*.csv e grava data/processed/regional_series.csv, com as 9 regiões e o
# "Brasil espelho" (as 27 UFs juntas). Regras:
#   contagens e valores    somam
#   razões e percentuais   soma dos numeradores / soma dos denominadores
#   preços                 média das UFs ponderada pela população
# Nunca a média simples das taxas das UFs.

# --- Pacotes e Configuração ---------------------------------------------------

library(dplyr)
library(readr)
library(tidyr)
library(here)

source(here('R', 'comum', 'comum.R'),    encoding = 'UTF-8')
source(here('R', 'comum', 'regional.R'), encoding = 'UTF-8')

INICIO   <- as.Date('2012-01-01')
UNIDADES <- unidades_regionais()
ler_uf   <- function(nome) read_csv(here('data', 'raw', paste0('uf_', nome, '.csv')), show_col_types = FALSE)

series <- list()
guardar <- function(nome, conta) {
  series[[nome]] <<- por_unidade(UNIDADES, conta) |> transmute(unidade, serie = nome, data, valor)
}


# --- População (peso das médias) ----------------------------------------------

anos      <- 2011:as.integer(format(Sys.Date(), '%Y'))
populacao <- ler_uf('populacao') |>
  group_by(uf) |>
  reframe(peso = approx(ano, populacao, anos, rule = 2)$y, ano = anos)   # completa anos sem estimativa e repete o último

com_peso    <- function(d) d |> mutate(ano = as.integer(format(data, '%Y'))) |> inner_join(populacao, by = c('uf', 'ano'))
media_peso  <- function(d) d |> group_by(data) |> summarise(valor = weighted.mean(valor, peso), .groups = 'drop')
soma_por_uf <- function(d, coluna) function(ufs) {
  d |> filter(uf %in% ufs) |> group_by(data) |> summarise(valor = sum(.data[[coluna]]), .groups = 'drop')
}


# --- Saúde, benefícios e INSS -------------------------------------------------

saude <- somar_covid(ler_uf('saude'))   # Covid-19 somada às internações evitáveis, como no 08
for (s in unique(saude$serie)) {
  d     <- filter(saude, serie == s)
  meses <- tibble(data = seq(INICIO, max(d$data), by = 'month'))   # UF sem caso no mês conta como zero
  guardar(s, function(ufs) left_join(meses, soma_por_uf(d, 'valor')(ufs), by = 'data') |> mutate(valor = coalesce(valor, 0)))
}

beneficios <- ler_uf('beneficios') |>
  group_by(data) |>
  mutate(auxilio_brasil = sum(ab_familias, na.rm = TRUE) > 0) |>   # 11/2021 a 02/2023
  ungroup() |>
  transmute(data, uf,
            bolsa_familia_familias          = if_else(auxilio_brasil, ab_familias, bf_familias),
            bolsa_familia_valor             = if_else(auxilio_brasil, ab_valor, bf_valor),
            cadunico_familias_baixa_renda   = cad_baixa_renda,
            cadunico_familias_acima_meio_sm = cad_acima_meio_sm,
            bpc_idosos, bpc_pcd) |>
  pivot_longer(-c(data, uf), names_to = 'serie', values_to = 'valor') |>
  group_by(serie, data) |>
  filter(sum(valor, na.rm = TRUE) > 0) |>   # mês ainda não publicado
  ungroup() |>
  mutate(valor = coalesce(valor, 0))
for (s in unique(beneficios$serie)) guardar(s, soma_por_uf(filter(beneficios, serie == s), 'valor'))

inss <- ler_uf('inss')
for (s in unique(inss$serie)) {
  soma <- soma_por_uf(filter(inss, serie == s), 'valor')
  guardar(s, if (s == 'beneficios_indeferidos_contagem') function(ufs) soma(ufs_indeferidos(ufs)) else soma)
}


# --- Trabalho: CAGED e PNAD ---------------------------------------------------

caged <- ler_uf('caged')
guardar('caged_demissao_sjc', soma_por_uf(caged, 'sjc'))
guardar('caged_rotatividade_ratio', function(ufs) caged |> filter(uf %in% ufs) |> group_by(data) |>
          summarise(valor = sum(desligamentos) / sum(admissoes), .groups = 'drop'))

pnad <- ler_uf('pnad') |> pivot_wider(names_from = serie, values_from = valor) |> mutate(data = mes_central(trimestre))
pnad_regional <- function(ufs) {
  pnad |> filter(uf %in% ufs) |> group_by(data) |>
    summarise(oficial    = 100 * sum(informalidade_pct / 100 * ocupados) / sum(ocupados),
              aproximada = 100 * sum(informais_aprox) / sum(ocupados),
              subutilizacao = sum(subutilizacao_pct * forca_ampliada) / sum(forca_ampliada),
              massa_real = sum(massa_real), massa_nominal = sum(massa_nominal),
              renda      = 1000 * sum(massa_nominal) / sum(ocupados), .groups = 'drop') |>   # R$ por ocupado
    arrange(data)
}
mensal <- function(coluna) function(ufs) pnad_regional(ufs) |> transmute(data, valor = .data[[coluna]]) |> mensalizar()

# Antes do 4T/2015 não há taxa de informalidade por UF: usa a parcela sem carteira, por conta própria
# e de auxiliares familiares, ajustada ao nível do primeiro ano com taxa oficial
guardar('pnad_taxa_informalidade', function(ufs) {
  d <- pnad_regional(ufs)
  k <- !is.na(d$oficial)
  d |> transmute(data, valor = if_else(k, oficial, aproximada * mean((d$oficial / d$aproximada)[k][1:4]))) |> mensalizar()
})
guardar('pnad_taxa_subutilizacao', mensal('subutilizacao'))
guardar('pnad_massa_rendimento_real', mensal('massa_real'))


# --- Crédito e inadimplência (SCR, pessoa física) -----------------------------

scr <- ler_uf('scr')
taxa <- function(filtro, coluna = 'inadimplente', escala = 100) {
  d <- scr[filtro, ]
  function(ufs) d |> filter(uf %in% ufs) |> group_by(data) |> summarise(valor = escala * sum(.data[[coluna]]) / sum(ativa), .groups = 'drop')
}
milhoes <- function(filtro, coluna = 'ativa') {
  d <- scr[filtro, ]
  function(ufs) soma_por_uf(d, coluna)(ufs) |> mutate(valor = valor / 1e6)
}
todos <- rep(TRUE, nrow(scr))

guardar('inadimplencia_total_pf',                  taxa(scr$livre == 1))
guardar('inadimplencia_cheque_especial_pf',        taxa(scr$tipo == 'cheque'))
guardar('inadimplencia_cartao_rotativo_pf',        taxa(scr$tipo == 'rotativo'))
guardar('inadimplencia_pessoal_nao_consignado_pf', taxa(scr$tipo == 'pessoal'))
guardar('inadimplencia_desconto_cheques_pf',       taxa(scr$tipo == 'desconto'))
guardar('scr_inadimplencia_pf_ratio',              taxa(todos, escala = 1))
guardar('scr_ativo_problematico_pf_ratio',         taxa(todos, 'problematica', 1))
guardar('cheque_especial_saldo',                   milhoes(scr$tipo == 'cheque'))
guardar('rotativo_cartao_saldo',                   milhoes(scr$tipo == 'rotativo'))
guardar('concessoes_pessoal_nao_consignado',       milhoes(scr$tipo == 'pessoal'))                           # saldo: o SCR não tem concessões
guardar('consignado_inss_saldo',                   milhoes(scr$tipo == 'consignado' & scr$aposentado == 1))  # pela ocupação declarada

# Substitutos (ver SUBSTITUTOS em R/comum/regional.R)
massa <- mensal('massa_nominal')
guardar('proxy_comprometimento', function(ufs) {   # parcelas a vencer em 90 dias, por mês, sobre a massa de rendimento
  inner_join(milhoes(scr$divida == 1, 'vence_90d')(ufs), rename(massa(ufs), massa = valor), by = 'data') |>
    transmute(data, valor = 100 * valor / 3 / massa)
})
juros <- read_csv(here('data', 'raw', 'raw_grupo1_credito.csv'), show_col_types = FALSE) |>
  filter(serie == 'juros_cartao_rotativo') |> select(data, juro = valor)
guardar('proxy_juros_exposicao', function(ufs) {   # juro nacional x peso do rotativo sobre a renda da região
  milhoes(scr$tipo == 'rotativo')(ufs) |>
    inner_join(rename(massa(ufs), massa = valor), by = 'data') |>
    inner_join(juros, by = 'data') |>
    transmute(data, valor = juro * valor / massa)
})


# --- Custo de vida ------------------------------------------------------------

# Cesta por capital: cache local, não versionado. São as 17 de CAPITAIS_CESTA (R/comum/comum.R); o filtro
# abaixo confere se a série continua longa, porque a entrada ou a saída de uma cidade pareceria variação de
# preço. Fonte: DIEESE
arquivo_cesta <- here('data', 'raw', 'input', '13_uf', 'cesta_cidade.rds')
if (!file.exists(arquivo_cesta)) stop('[ERRO] Cesta por capital ausente. Rode R/coleta/13_coleta_uf.R')
cesta <- readRDS(arquivo_cesta) |> mutate(data = as.Date(data)) |> filter(data >= as.Date('2012-10-01'))
esperados <- length(seq(as.Date('2013-01-01'), max(cesta$data), by = 'month')) - 3
cesta <- cesta |>
  group_by(cidade) |> filter(sum(data >= as.Date('2013-01-01')) >= esperados) |>
  group_by(cidade, uf) |> group_modify(~ completar_calendario(select(.x, data, valor))) |>
  ungroup()
message('[CESTA] ', n_distinct(cesta$cidade), ' capitais com serie longa')
cesta_regional <- function(ufs) media_peso(com_peso(filter(cesta, uf %in% ufs)))

minimo <- ler_uf('salario_minimo') |> rename(minimo = valor)
guardar('cesta_basica_sm_ratio', function(ufs) inner_join(cesta_regional(ufs), minimo, by = 'data') |> transmute(data, valor = valor / minimo))
guardar('proxy_cesta_renda', function(ufs) inner_join(cesta_regional(ufs), rename(mensal('renda')(ufs), renda = valor), by = 'data') |>
          transmute(data, valor = valor / renda))

inpc <- com_peso(ler_uf('inpc'))
guardar('aluguel_residencial_var', function(ufs) media_peso(filter(inpc, item == 'aluguel', uf %in% ufs)))
guardar('proxy_alimentos_12m', function(ufs) media_peso(filter(inpc, item == 'alimentos_domicilio', uf %in% ufs)) |>
          arrange(data) |>
          mutate(valor = 100 * (exp(as.numeric(stats::filter(log1p(valor / 100), rep(1, 12), sides = 1))) - 1)) |>
          filter(!is.na(valor)))


# --- Energia e gás ------------------------------------------------------------

distribuidoras <- ler_uf('distribuidoras') |> group_by(cnpj) |> mutate(parte = consumidores / sum(consumidores)) |> ungroup()
excecoes <- read_csv(here('config', 'excecoes_dados.csv'), show_col_types = FALSE) |> filter(serie == 'energia_suspensoes')
energia  <- ler_uf('energia')
sem_corte <- Reduce(`|`, lapply(seq_len(nrow(excecoes)), function(k) between(energia$data, excecoes$data_inicio[k], excecoes$data_fim[k])),
                    rep(FALSE, nrow(energia)))   # cortes proibidos na pandemia: não servem de base

da_regiao <- function(dados, ufs) {
  peso <- distribuidoras |> filter(uf %in% ufs) |> group_by(cnpj) |> summarise(consumidores = sum(consumidores), parte = sum(parte))
  inner_join(dados, peso, by = 'cnpj')
}
guardar('energia_inadimplencia_pct', function(ufs) encadear_regiao(da_regiao(filter(energia, indicador == 'IResBR1'), ufs), 'media'))
guardar('energia_suspensoes', function(ufs) da_regiao(energia[energia$indicador == 'IResBRCrt' & !sem_corte, ], ufs) |>
          mutate(valor = valor * parte) |>   # distribuidora em duas regiões é repartida pelos consumidores
          encadear_regiao('soma'))

guardar('glp_p13_preco_medio', function(ufs) media_peso(com_peso(filter(ler_uf('glp'), uf %in% ufs))))


# --- Gravação -----------------------------------------------------------------

regional <- bind_rows(series) |> filter(is.finite(valor), data >= INICIO) |> arrange(unidade, serie, data)
if (anyDuplicated(regional[c('unidade', 'serie', 'data')])) stop('[ERRO] Meses repetidos nas series regionais')

previstas <- carregar_indicadores() |> filter(usar_pca == 'sim') |> pull(serie)
obtidas   <- coalesce(unname(SUBSTITUTOS[unique(regional$serie)]), unique(regional$serie))
if (!setequal(previstas, obtidas)) stop('[ERRO] Series regionais diferentes do cadastro: ', paste(c(setdiff(previstas, obtidas), setdiff(obtidas, previstas)), collapse = ', '))

gravar_resultado(regional, here('data', 'processed', 'regional_series.csv'))
message('[OK] regional_series.csv: ', nrow(regional), ' linhas, ', n_distinct(regional$serie), ' series, ', length(UNIDADES), ' unidades')
