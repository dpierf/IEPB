# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                  Funções compartilhadas do índice regional                   #
#                                                                              #
# ============================================================================ #

# Usadas pelos scripts 13 a 17 e, na coleta por UF, pelo 02 e pelo 05. Dependem de R/comum/comum.R.

INICIO_REGIONAL <- as.Date('2015-12-01')  # primeiro mês publicado (a informalidade por UF começa no 4T/2015)
JANELA_MEDIA    <- 3L                     # meses da média móvel aplicada antes da padronização
ESPELHO         <- 'Brasil espelho'       # o país calculado com as regras e os substitutos regionais

# Indicadores nacionais sem versão regional e o que entra no lugar deles (ver README)
SUBSTITUTOS <- c(
  proxy_cesta_renda     = 'sm_necessario_ratio',
  proxy_alimentos_12m   = 'cesta_basica_desvio_sm',
  proxy_comprometimento = 'comprometimento_renda_familias',
  proxy_juros_exposicao = 'juros_cartao_rotativo'
)

# O trimestre da PNAD já é uma média de três meses
SERIES_TRIMESTRAIS <- c('pnad_taxa_informalidade', 'pnad_taxa_subutilizacao', 'pnad_massa_rendimento_real')


# --- Regiões ------------------------------------------------------------------

carregar_regioes <- function(caminho = here::here('config', 'regioes.csv')) {
  reg <- readr::read_csv(caminho, col_types = 'ccci')
  problemas <- c(
    if (nrow(reg) != 27 || anyDuplicated(reg$uf))             'devem ser 27 UFs, sem repetir',
    if (anyDuplicated(reg$codigo_ibge))                       'codigo do IBGE repetido',
    if (anyNA(reg))                                           'ha campo vazio',
    if (nrow(distinct(reg, regiao, ordem)) != n_distinct(reg$regiao)) 'cada regiao deve ter uma so ordem'
  )
  if (length(problemas) > 0) stop('[ERRO] config/regioes.csv: ', paste(problemas, collapse = '; '))
  arrange(reg, ordem, uf)
}

# Lista região -> UFs, com o espelho (todas as UFs) no fim
unidades_regionais <- function(regioes = carregar_regioes()) {
  lista <- split(regioes$uf, factor(regioes$regiao, levels = unique(regioes$regiao)))
  c(lista, setNames(list(regioes$uf), ESPELHO))
}

# Desde 2018, o DF registra indeferidos do INSS em volume muito acima da sua população (1,5% do país em
# 2016-17, até 16% depois). Fica fora da soma do Cerrado Central, em toda a série, mas conta no espelho,
# porque o total do país não depende de onde o pedido foi registrado (ver README)
ufs_indeferidos <- function(ufs, todas = carregar_regioes()$uf) {
  if (setequal(ufs, todas)) ufs else setdiff(ufs, 'DF')
}

# Aplica a mesma conta a cada região e ao espelho
por_unidade <- function(unidades, conta) {
  bind_rows(lapply(names(unidades), function(u) mutate(conta(unidades[[u]]), unidade = u)))
}


# --- Leituras compartilhadas com a coleta nacional ----------------------------

# O 02 e o 05 baixam os arquivos grandes do SCR e do CAGED para o índice nacional. No mesmo arquivo
# já aberto, guardam em cache os totais por UF, que o 13 aproveita sem baixar de novo.

# Roda a parte por UF sem nunca interromper a coleta nacional
sem_travar <- function(expr, etapa) {
  tryCatch(expr, error = function(e) {
    message('[POR UF] ', etapa, ' nao guardado: ', conditionMessage(e))
    invisible(NULL)
  })
}

# Um mês do SCR.data: carteiras de pessoa física por UF e tipo de crédito
resumir_scr <- function(dados, data, ufs = carregar_regioes()$uf) {
  medidas <- c(ativa = 'carteira_ativa', inadimplente = 'carteira_inadimplencia', problematica = 'ativo_problematico', vence_90d = 'a_vencer_ate_90_dias')
  faltam  <- setdiff(c('uf', 'cliente', 'cnae_ocupacao', 'modalidade', 'submodalidade', 'origem', medidas), names(dados))
  if (length(faltam) > 0) stop('colunas ausentes no SCR: ', paste(faltam, collapse = ', '))
  if (!setequal(unique(dados$uf), ufs)) stop('UFs incompletas no SCR de ', data)
  dados |>
    filter(cliente == 'PF') |>
    mutate(
      tipo = case_when(
        grepl('^Cheque especial', submodalidade) ~ 'cheque',   # em 2012, junto com a conta garantida
        # Desde 2017, o rotativo em atraso fica em "não migrado"; os dois juntos reproduzem a série do Bacen
        grepl('^Crédito rotativo vinculado a cart|^Cartão de crédito - não migrado', submodalidade) ~ 'rotativo',
        grepl('sem consigna', submodalidade) ~ 'pessoal',
        grepl('com consigna', submodalidade) ~ 'consignado',
        grepl('^Desconto de cheques', submodalidade) ~ 'desconto',
        TRUE ~ 'outros'),
      livre      = as.integer(grepl('^Sem', origem)),   # recursos livres, e não direcionados
      divida     = as.integer(!grepl('imobili|rurais', modalidade) & !grepl('compra à vista', submodalidade)),
      aposentado = as.integer(grepl('posentad', cnae_ocupacao))) |>
    group_by(uf, tipo, livre, divida, aposentado) |>
    summarise(across(all_of(unname(medidas)), ~ round(sum(.x, na.rm = TRUE))), .groups = 'drop') |>
    rename(all_of(medidas)) |>
    mutate(data = as.Date(data))
}

# Um mês do CAGED por UF. local: código da UF (novo) ou do município (antigo)
contar_caged_uf <- function(local, saldo, tipo, codigo_sjc, data, regioes = carregar_regioes()) {
  if (is.null(local)) stop('coluna de UF ou municipio ausente')
  uf <- setNames(regioes$uf, regioes$codigo_ibge)[substr(trimws(local), 1, 2)]
  r  <- tibble(uf = coalesce(unname(uf), 'ignorada'), saldo = as.integer(saldo), tipo = as.integer(tipo)) |>
    group_by(uf) |>
    summarise(admissoes = sum(saldo == 1L, na.rm = TRUE), desligamentos = sum(saldo == -1L, na.rm = TRUE), sjc = sum(tipo == codigo_sjc, na.rm = TRUE)) |>
    mutate(data = as.Date(data))
  if (length(setdiff(regioes$uf, r$uf)) > 0) stop('UFs ausentes no CAGED de ', data)
  r
}


# --- Agregação ----------------------------------------------------------------

# Trimestre civil (AAAATT, 1 a 4) -> mês central
mes_central <- function(trimestre) {
  as.Date(sprintf('%d-%02d-01', trimestre %/% 100L, (trimestre %% 100L) * 3L - 1L))
}

# Força de trabalho ampliada: ocupados, desocupados e força potencial (quem gostaria de trabalhar, mas
# não procurou ou não estava disponível). É o denominador da subutilização. O IBGE publica por UF as
# taxas; o tamanho sai de uma delas e dos ocupados.
# potencial: desocupados e força potencial, em % da força ampliada (os demais são os ocupados)
forca_ampliada <- function(ocupados, potencial) ocupados / (1 - potencial / 100)

# Interpola valores trimestrais nos meses entre o primeiro e o último
mensalizar <- function(d) {
  d <- filter(d, !is.na(valor)) |> arrange(data)
  m <- seq(min(d$data), max(d$data), by = 'month')
  tibble(data = m, valor = approx(as.numeric(d$data), d$valor, as.numeric(m))$y)
}

# Encadeamento por região: cada mês é comparado ao mesmo mês do ano anterior só entre as
# distribuidoras presentes nos dois, que precisam somar metade dos consumidores. Várias do Norte
# e do Nordeste não informaram entre 07/2018 e 2021-2023; nesses casos recua mais 12 meses.
#
# dados: cnpj, data, valor, consumidores (na região)
# modo:  'media' (percentual, ponderado pelos consumidores) ou 'soma' (contagem)
encadear_regiao <- function(dados, modo = c('media', 'soma'), ano_base = 2014L, cobertura = 0.5) {
  modo   <- match.arg(modo)
  dados  <- filter(dados, is.finite(valor), format(data, '%Y') >= as.character(ano_base))
  minimo <- cobertura * sum(distinct(filter(dados, format(data, '%Y') == ano_base), cnpj, consumidores)$consumidores)
  meses  <- split(dados, dados$data)
  nivel  <- setNames(rep(NA_real_, length(meses)), names(meses))
  inicio <- as.Date(paste0(ano_base + 1L, '-01-01'))

  for (m in names(meses)) {
    atual <- meses[[m]]
    if (as.Date(m) < inicio) {
      nivel[m] <- if (modo == 'media') weighted.mean(atual$valor, atual$consumidores) else sum(atual$valor)
      next
    }
    antes <- as.Date(m)
    while (antes >= inicio) {
      antes <- seq(antes, length.out = 2, by = '-12 months')[2]
      k     <- format(antes)
      if (!k %in% names(meses) || is.na(nivel[k])) next
      j <- inner_join(atual, meses[[k]], by = 'cnpj', suffix = c('', '_a'))
      if (sum(j$consumidores) < minimo || (modo == 'soma' && sum(j$valor_a) == 0)) next
      nivel[m] <- if (modo == 'media') nivel[k] + weighted.mean(j$valor - j$valor_a, j$consumidores) else
        nivel[k] * sum(j$valor) / sum(j$valor_a)
      break
    }
  }

  # Meses finais em que parte das distribuidoras ainda não informou
  cobertos <- vapply(meses, function(x) sum(x$consumidores), numeric(1))
  fora     <- meses_finais_incompletos(as.Date(names(meses)), unname(cobertos))
  tibble(data = as.Date(names(nivel)), valor = unname(nivel)) |> filter(is.finite(valor), !data %in% fora)
}


# --- Índice -------------------------------------------------------------------

padronizar <- function(x) (x - mean(x)) / sd(x)

# Cada mês contra os 'janela' mais recentes, ele incluído. Mesma regra do 09_indicador.R
zscore_movel <- function(x, janela) {
  vapply(seq_along(x), function(i) {
    v <- x[max(1L, i - janela + 1L):i]
    s <- if (length(v) < 3) NA_real_ else sd(v)
    if (is.na(s) || s == 0) NA_real_ else (x[i] - mean(v)) / s
  }, numeric(1))
}

# Último mês em que a fração mínima das séries tem dado observado
ultimo_mes_regional <- function(series, cobertura_minima) {
  fins  <- series |> filter(unidade == ESPELHO, is.finite(valor)) |> group_by(serie) |> summarise(fim = max(data))
  meses <- seq(min(fins$fim), max(fins$fim), by = 'month')
  ok    <- vapply(meses, function(m) mean(fins$fim >= m) >= cobertura_minima, logical(1))
  if (!any(ok)) stop('[ERRO] Nenhum mes atinge a cobertura minima no indice regional')
  max(meses[ok])
}

# Uma série pronta para padronizar: lacunas interpoladas, meses finais por SARIMA, média de 3 meses,
# variação anual e sinal, nesta ordem
preparar_serie <- function(d, serie, regra, fim) {
  d <- completar_calendario(select(d, data, valor)) |> filter(data <= fim)
  h <- meses_entre(max(d$data), fim)
  if (h > 0) {
    s <- ts(d$valor, frequency = 12)
    m <- tryCatch(forecast::auto.arima(s), error = function(e) forecast::ets(s))
    d <- bind_rows(d, tibble(data     = seq(max(d$data), by = 'month', length.out = h + 1)[-1],
                             valor    = as.numeric(forecast::forecast(m, h = h)$mean),
                             estimado = TRUE))
  }
  x <- if (serie %in% SERIES_TRIMESTRAIS) d$valor else
    as.numeric(stats::filter(d$valor, rep(1 / JANELA_MEDIA, JANELA_MEDIA), sides = 1))
  # Os substitutos já são razões ou variações: entram em nível, como os originais
  if (regra$transformacao == 'variacao_anual' && !serie %in% names(SUBSTITUTOS)) x <- calcular_variacao_anual(x)
  tibble(data = d$data, x = x * regra$polaridade, estimado = d$estimado) |> filter(is.finite(x))
}

# Calcula o índice de cada unidade. Mesmo método do nacional: média dos indicadores padronizados
# em cada área e pesos de config/areas.csv.
# series: unidade, serie, data, valor
calcular_regional <- function(series, fim, janela, inicio = INICIO_REGIONAL,
                              indicadores = carregar_indicadores(), areas = carregar_areas(),
                              excecoes = readr::read_csv(here::here('config', 'excecoes_dados.csv'), show_col_types = FALSE)) {
  usados <- filter(indicadores, usar_pca == 'sim')
  series <- series |>
    filter(data <= fim) |>
    mutate(indicador = coalesce(unname(SUBSTITUTOS[serie]), serie)) |>
    filter(indicador %in% usados$serie)

  faltam <- series |> distinct(unidade, indicador) |> count(unidade) |> filter(n != nrow(usados))
  if (nrow(faltam) > 0) stop('[ERRO] Indicadores ausentes em: ', paste(faltam$unidade, collapse = ', '))

  for (k in seq_len(nrow(excecoes))) {
    alvo <- series$indicador == excecoes$serie[k] & series$data >= excecoes$data_inicio[k] & series$data <= excecoes$data_fim[k]
    series$valor[alvo] <- NA_real_
  }

  grupos <- series |> group_by(unidade, serie, indicador) |> group_split()
  prontas <- furrr::future_map(grupos, function(g) {
    regra <- usados[usados$serie == g$indicador[1], ]
    preparar_serie(g, g$serie[1], regra, fim) |>
      mutate(unidade = g$unidade[1], serie = g$serie[1], indicador = g$indicador[1], area = regra$area,
             zm = zscore_movel(x, janela))
  }, .options = furrr::furrr_options(seed = NULL)) |>
    bind_rows() |>
    filter(data >= inicio) |>
    group_by(unidade, serie) |>
    mutate(z = padronizar(x)) |>
    ungroup()

  incompletos <- prontas |> count(unidade, data) |> filter(n != nrow(usados))
  if (nrow(incompletos) > 0 || anyNA(prontas$zm)) stop('[ERRO] Ha meses sem todos os indicadores no indice regional')

  por_area <- prontas |>
    group_by(unidade, area, data) |>
    summarise(historico = mean(z), movel = mean(zm), .groups = 'drop') |>
    group_by(unidade, area) |>
    mutate(historico = padronizar(historico)) |>   # como no nacional, só a leitura histórica repadroniza a área
    ungroup()

  # P e R usam a média e o desvio do índice, para recompor o total exatamente
  ler <- function(coluna) {
    d <- por_area |> inner_join(areas, by = 'area') |> rename(s = all_of(coluna))
    d |> group_by(unidade, data) |>
      summarise(bruto = sum(s * peso) / sum(peso),
                p = weighted.mean(s[bloco == 'P'], peso[bloco == 'P']),
                r = weighted.mean(s[bloco == 'R'], peso[bloco == 'R']), .groups = 'drop_last') |>
      mutate(across(c(p, r), ~ (.x - mean(bruto)) / sd(bruto)), indice = padronizar(bruto)) |>
      ungroup() |>
      transmute(unidade, data, indice, p, r, faixa = as.character(classificar_faixa(indice)))
  }
  peso_bloco <- tapply(areas$peso, areas$bloco, sum)
  conferir <- function(d) {
    if (max(abs(peso_bloco[['P']] * d$p + peso_bloco[['R']] * d$r - d$indice)) > 1e-8) stop('[ERRO] P e R nao recompoem o indice regional')
    d
  }

  indice <- conferir(ler('historico')) |>
    left_join(conferir(ler('movel')) |> rename_with(~ paste0(.x, '_zm'), c(indice, p, r, faixa)), by = c('unidade', 'data')) |>
    left_join(prontas |> group_by(unidade, data) |> summarise(pct_estimado = round(100 * mean(estimado), 1), .groups = 'drop'),
              by = c('unidade', 'data')) |>
    rename(iepb = indice, iepb_p = p, iepb_r = r, iepb_zm = indice_zm, iepb_p_zm = p_zm, iepb_r_zm = r_zm)

  list(indice = indice, areas = por_area, indicadores = prontas)
}
