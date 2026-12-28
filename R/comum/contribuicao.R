# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#         Contribuição de cada região para a variação do índice do país        #
#                                                                              #
# ============================================================================ #

# Usadas pelo 19_contribuicao.R. Dependem de R/comum/comum.R e de R/comum/regional.R.
# Cada indicador do Brasil espelho é a soma das regiões, cada uma com o seu peso no total. O resto da
# conta do índice só soma e multiplica, então a divisão por região se mantém até o fim (ver README).

INTERVALO <- 12L   # meses da variação

# Leva um peso anual, trimestral ou fixo para os meses. d: data, valor
peso_nos_meses <- function(d, meses) {
  if (nrow(d) == 1) return(rep(d$valor, length(meses)))
  approx(as.numeric(d$data), d$valor, as.numeric(meses), rule = 2)$y
}

# Parte de cada região no total, em indicadores de nível. d: unidade, data, valor (o denominador)
pesos_de_nivel <- function(d, meses) {
  bind_rows(lapply(unique(d$unidade), function(u) tibble(unidade = u, data = meses, peso = peso_nos_meses(arrange(filter(d, unidade == u), data), meses)))) |>
    group_by(data) |> mutate(peso = peso / sum(peso)) |> ungroup()
}

# Em variação anual, o peso é a parte da região no total de um ano antes, já com a média de 3 meses.
# d: unidade (com o espelho), data, valor. O total é o do espelho quando ele tem mais que as regiões
# (indeferidos: o DF conta só no país); a parte que falta não é de nenhuma região.
pesos_de_variacao <- function(d, meses, suavizar = TRUE, total_do_espelho = FALSE) {
  antes <- as.Date(vapply(as.list(meses), function(m) format(seq(m, length.out = 2, by = '-12 months')[2]), ''))
  base  <- bind_rows(lapply(unique(d$unidade), function(u) {
    x <- completar_calendario(select(filter(d, unidade == u), data, valor))
    v <- if (suavizar) as.numeric(stats::filter(x$valor, rep(1 / JANELA_MEDIA, JANELA_MEDIA), sides = 1)) else x$valor
    tibble(unidade = u, data = meses, valor = v[match(pmin(antes, max(x$data)), x$data)])
  }))
  regioes <- filter(base, unidade != ESPELHO)
  total   <- if (total_do_espelho) filter(base, unidade == ESPELHO) else regioes |> group_by(data) |> summarise(valor = sum(valor))
  regioes |> left_join(select(total, data, total = valor), by = 'data') |> transmute(unidade, data, peso = valor / total)
}

# prontas: unidade, serie, area, data, x (já transformado e com o sinal; saída de calcular_regional)
# pesos:   unidade, serie, data, peso | areas: area, peso
# Devolve a contribuição por região e área, em pontos do índice, e o quanto precisou ser repartido
dividir_indice <- function(prontas, pesos, areas) {
  prontas <- select(prontas, unidade, serie, area, data, x)
  faltam <- anti_join(filter(prontas, unidade != ESPELHO), pesos, by = c('unidade', 'serie', 'data'))
  if (nrow(faltam) > 0 || any(!is.finite(pesos$peso))) stop('[ERRO] Peso regional ausente em: ', paste(unique(c(faltam$serie, pesos$serie[!is.finite(pesos$peso)])), collapse = ', '))

  pais <- filter(prontas, unidade == ESPELHO) |> group_by(serie) |> mutate(media = mean(x), desvio = sd(x), z = (x - media) / desvio) |> ungroup()
  # Os mesmos fatores do índice: média simples na área, área repadronizada, pesos oficiais, índice repadronizado
  por_area <- pais |> group_by(area, data) |> summarise(z = mean(z), .groups = 'drop') |> group_by(area) |> mutate(desvio_area = sd(z), z = padronizar(z)) |> ungroup()
  desvio_indice <- por_area |> inner_join(select(areas, area, peso), by = 'area') |> group_by(data) |> summarise(b = sum(z * peso)) |> pull(b) |> sd()
  fator <- distinct(pais, serie, area) |> add_count(area, name = 'n') |> inner_join(distinct(por_area, area, desvio_area), by = 'area') |>
    inner_join(select(areas, area, peso_area = peso), by = 'area') |> transmute(serie, fator = peso_area / (n * desvio_area * desvio_indice))

  partes <- filter(prontas, unidade != ESPELHO) |> inner_join(pesos, by = c('unidade', 'serie', 'data')) |>
    inner_join(select(pais, serie, data, media, desvio, z), by = c('serie', 'data')) |> inner_join(fator, by = 'serie') |>
    mutate(direta = peso * (x - media) / desvio) |>
    group_by(serie, data) |>
    mutate(total = direta + (z - sum(direta)) * peso / sum(peso)) |>   # o que não fecha é repartido pelos pesos
    ungroup()
  partes |> group_by(unidade, area, data) |>
    summarise(contribuicao = sum(total * fator), ajuste = sum((total - direta) * fator), .groups = 'drop')
}

# Acrescenta o total das áreas e a variação em 12 meses
variar_contribuicao <- function(partes, intervalo = INTERVALO) {
  bind_rows(partes, partes |> group_by(unidade, data) |> summarise(area = 'total', contribuicao = sum(contribuicao), ajuste = sum(ajuste), .groups = 'drop')) |>
    group_by(unidade, area) |> arrange(data, .by_group = TRUE) |>
    mutate(variacao = contribuicao - lag(contribuicao, intervalo), ajuste = ajuste - lag(ajuste, intervalo)) |>
    ungroup()
}
