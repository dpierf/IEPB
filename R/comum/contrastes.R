# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#            Contrastes: cada região diante do Brasil, no mesmo mês            #
#                                                                              #
# ============================================================================ #

# Usadas pelo 18_contrastes.R. Dependem de R/comum/comum.R e de R/comum/regional.R.
# O índice regional compara cada região com o próprio passado; aqui, ela é comparada com o país.

MESES_TAXA <- 12L      # média que tira o efeito da época do ano
SORTEIOS   <- 10000L   # combinações de pesos usadas na faixa de cada região
GRUPOS     <- c('mais', 'perto', 'menos')

# Cadastro dos indicadores que servem para comparar regiões, com denominador e unidade
carregar_contrastes <- function(caminho = here::here('config', 'contrastes.csv'), areas = carregar_areas(), indicadores = carregar_indicadores()) {
  k <- readr::read_csv(caminho, col_types = 'ccicdicc')
  oficial <- coalesce(unname(SUBSTITUTOS[k$serie]), k$serie)
  area    <- indicadores$area[match(oficial, indicadores$serie)]
  problemas <- c(
    if (anyDuplicated(k$serie))                         'serie repetida',
    if (anyNA(k[names(k) != 'denominador']))            'ha campo vazio',
    if (!all(k$sentido %in% c(-1L, 1L)))                'sentido deve ser 1 ou -1',
    if (anyNA(area) || !identical(area, k$area))        'serie fora do cadastro ou em outra area',
    if (!setequal(k$area, areas$area))                  'alguma area ficou sem indicador'
  )
  if (length(problemas) > 0) stop('[ERRO] config/contrastes.csv: ', paste(problemas, collapse = '; '))
  k
}

# Totais por UF -> regiões e país. Só períodos com as 27 UFs. d: data, uf, valor
denominador_regional <- function(d, unidades = unidades_regionais()) {
  d <- d |> filter(!is.na(valor)) |> group_by(data) |> filter(n_distinct(uf) == 27) |> ungroup()
  if (nrow(d) == 0) stop('[ERRO] Denominador sem nenhum periodo com as 27 UFs')
  por_unidade(unidades, function(ufs) d |> filter(uf %in% ufs) |> group_by(data) |> summarise(valor = sum(valor), .groups = 'drop'))
}

# Uma série -> taxa em média de 12 meses. O denominador é interpolado entre os períodos, e as pontas
# repetem o valor mais próximo. A fonte atrasada também repete a última média, sem projeção.
taxa_movel <- function(d, den, escala, meses) {
  valor_em <- function(x, m) if (nrow(x) == 1) rep(x$valor, length(m)) else approx(as.numeric(x$data), x$valor, as.numeric(m), rule = 2)$y
  d <- arrange(filter(d, is.finite(valor)), data)
  m <- seq(min(d$data), max(d$data), by = 'month')
  v <- valor_em(d, m)
  if (!is.null(den)) v <- v / valor_em(den, m)
  v  <- escala * as.numeric(stats::filter(v, rep(1 / MESES_TAXA, MESES_TAXA), sides = 1))
  ok <- !is.na(v)
  if (sum(ok) < 2) stop('[ERRO] Serie curta demais para a media de ', MESES_TAXA, ' meses')
  tibble(data = meses, taxa = approx(as.numeric(m[ok]), v[ok], as.numeric(meses), rule = 2)$y, repetido = meses > max(m[ok]))
}

# Nota de cada indicador: distância do país, no mesmo mês, em desvios típicos entre as regiões.
# O desvio é a média de todos os meses: a régua não muda de um mês para outro.
# taxas: serie, unidade, data, taxa, sentido
notas_contraste <- function(taxas) {
  taxas |>
    group_by(serie, data) |>
    mutate(diferenca = taxa - taxa[unidade == ESPELHO]) |>
    filter(unidade != ESPELHO) |>
    mutate(desvio = sd(taxa)) |>
    group_by(serie) |>
    mutate(desvio = mean(desvio), nota = sentido * diferenca / desvio) |>
    ungroup()
}

# Pesos de cada área sorteados entre a metade e o dobro do oficial, e reescalados para somar 1
sortear_pesos <- function(pesos, n = SORTEIOS) {
  w <- matrix(2^stats::runif(n * length(pesos), -1, 1), ncol = length(pesos)) * rep(pesos, each = n)
  colnames(w) <- names(pesos)
  w / rowSums(w)
}

# Acima do Brasil só se a faixa inteira ficar acima de zero; se ela cruza o zero, perto
grupo_contraste <- function(minimo, maximo) if_else(minimo > 0, GRUPOS[1], if_else(maximo < 0, GRUPOS[3], GRUPOS[2]))

# Conta completa. series: unidade, serie, data, valor | denominadores: lista nome -> (unidade, data, valor)
calcular_contrastes <- function(series, denominadores, cadastro, areas, meses, sorteios = sortear_pesos(setNames(areas$peso, areas$area))) {
  if (length(setdiff(na.omit(cadastro$denominador), names(denominadores))) > 0) stop('[ERRO] Denominador ausente')
  unidades <- unique(series$unidade)
  taxas <- bind_rows(lapply(seq_len(nrow(cadastro)), function(i) {
    k <- cadastro[i, ]
    bind_rows(lapply(unidades, function(u) {
      d <- filter(series, serie == k$serie, unidade == u)
      if (nrow(d) == 0) stop('[ERRO] Sem dados de ', k$serie, ' em ', u)
      den <- if (is.na(k$denominador)) NULL else filter(denominadores[[k$denominador]], unidade == u)
      taxa_movel(d, den, k$escala, meses) |> mutate(serie = k$serie, area = k$area, sentido = k$sentido, unidade = u)
    }))
  }))
  notas <- notas_contraste(taxas)
  if (any(!is.finite(notas$nota))) stop('[ERRO] Contraste sem valor em algum mes')

  pesos    <- setNames(areas$peso, areas$area)
  por_area <- notas |> group_by(unidade, data, area) |> summarise(nota = mean(nota), .groups = 'drop') |>
    tidyr::pivot_wider(names_from = area, values_from = nota)
  matriz <- as.matrix(por_area[names(pesos)])
  faixa  <- apply(sorteios[, names(pesos)] %*% t(matriz), 2, stats::quantile, c(.05, .95))   # 90% centrais
  total  <- por_area |>
    transmute(unidade, data, contraste = as.numeric(matriz %*% pesos) / sum(pesos), minimo = faixa[1, ], maximo = faixa[2, ],
              grupo = grupo_contraste(minimo, maximo)) |>
    bind_cols(por_area[names(pesos)])
  list(total = total, taxas = taxas, desvios = distinct(notas, serie, desvio))
}
