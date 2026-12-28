# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#            Catálogo das séries de entrada: fonte, licença e período          #
#                                                                              #
# ============================================================================ #

# Usadas pelo 20_catalogo.R e pelos testes. A descrição de cada série fica em config/catalogo_series.csv,
# mantido à mão; o período sai dos próprios dados. Depende de readr e dplyr.

COLUNAS_CATALOGO <- c('arquivo', 'serie', 'descricao', 'area', 'abrangencia', 'frequencia', 'unidade', 'fonte', 'codigo', 'licenca', 'usado_em', 'link')

carregar_cadastro_series <- function(caminho = here::here('config', 'catalogo_series.csv')) {
  k <- readr::read_csv(caminho, col_types = readr::cols(.default = 'c'))
  problemas <- c(
    if (!identical(names(k), COLUNAS_CATALOGO))                    'colunas diferentes das esperadas',
    if (anyDuplicated(k[c('arquivo', 'serie')]))                   'serie repetida no mesmo arquivo',
    if (anyNA(k[setdiff(names(k), 'area')]))                       'ha campo vazio (so area pode ficar vazia)',
    if (!all(grepl('^https?://', k$link)))                         'link invalido'
  )
  if (length(problemas) > 0) stop('[ERRO] config/catalogo_series.csv: ', paste(problemas, collapse = '; '))
  k
}

# Coluna com o nome da série, nos arquivos em que cada linha é um valor de uma série
coluna_serie <- function(d) intersect(c('serie', 'item', 'indicador'), names(d))[1]

# Séries que existem num arquivo de dados: os nomes na coluna de série ou, sem ela, as colunas de valores
series_do_arquivo <- function(d) {
  k <- coluna_serie(d)
  if (!is.na(k)) return(unique(d[[k]]))
  setdiff(names(d)[vapply(d, is.numeric, logical(1))], c('n', 'ano', 'livre', 'divida', 'aposentado'))
}

# Primeiro e último período com valor: 'AAAA-MM', 'AAAA-Tn' ou 'AAAA'; vazio se o dado não tem data
periodo_da_serie <- function(d, serie) {
  k <- coluna_serie(d)
  d <- if (!is.na(k)) d[d[[k]] == serie & !is.na(d$valor), ] else if (serie %in% names(d)) d[!is.na(d[[serie]]), ] else d[0, ]
  if (nrow(d) == 0) stop('[ERRO] Serie do catalogo sem dados: ', serie)
  quando <- intersect(c('data', 'trimestre', 'periodo', 'ano'), names(d))[1]
  if (is.na(quando)) return(c(NA_character_, NA_character_))
  x <- range(d[[quando]])
  if (quando == 'data') format(x, '%Y-%m') else if (max(x) > 9999) sprintf('%d-T%d', as.integer(x %/% 100), as.integer(x %% 100)) else as.character(x)
}

# Junta cadastro e períodos. Para se um arquivo bruto tiver série fora do cadastro
montar_catalogo <- function(cadastro, raiz) {
  arquivos <- unique(c(cadastro$arquivo, file.path('data', 'raw', list.files(file.path(raiz, 'data', 'raw'), '\\.csv$'))))
  dados    <- lapply(setNames(arquivos, arquivos), function(a) readr::read_csv(file.path(raiz, a), show_col_types = FALSE, guess_max = 1e5))
  for (a in grep('^data/raw/', arquivos, value = TRUE)) {
    fora <- setdiff(series_do_arquivo(dados[[a]]), cadastro$serie[cadastro$arquivo == a])
    if (length(fora) > 0) stop('[ERRO] Serie fora de config/catalogo_series.csv, em ', a, ': ', paste(fora, collapse = ', '))
  }
  p <- unname(Map(function(a, s) periodo_da_serie(dados[[a]], s), cadastro$arquivo, cadastro$serie))
  cadastro |>
    mutate(inicio = vapply(p, `[`, '', 1), fim = vapply(p, `[`, '', 2)) |>
    relocate(inicio, fim, .after = codigo)
}
