# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#              Catálogos de links: atualização automática (BEPS, INSS)         #
#                                                                              #
# ============================================================================ #

# Os catálogos em config/ têm as colunas: ano; mes; link; formato; origem
#   origem = auto    -> o link pode ser atualizado quando a fonte muda o arquivo
#   origem = manual  -> nunca é sobrescrito (use ao corrigir um link à mão)
# Nenhuma linha é apagada. Se a fonte estiver fora do ar, vale o catálogo salvo.
# Depende de R/comum/comum.R.

URL_CKAN_INSS <- 'https://dadosabertos.inss.gov.br/api/3/action/package_search'
URL_BEPS      <- paste0(
  'https://www.gov.br/previdencia/pt-br/assuntos/previdencia-social/',
  'Dados-estatisticos-previdencia-social-e-inss/boletins-da-previdencia-social'
)

MESES_NOME <- c('janeiro', 'fevereiro', 'mar[cç]o', 'abril', 'maio', 'junho', 'julho',
                'agosto', 'setembro', 'outubro', 'novembro', 'dezembro')


# --- Leitura de datas em títulos e nomes de arquivo ---------------------------

# 'Benefícios Indeferidos junho 2023' -> 2023, 6
data_do_titulo <- function(titulo) {
  titulo <- tolower(titulo)
  mes    <- which(vapply(MESES_NOME, grepl, logical(1), x = titulo))
  ano    <- regmatches(titulo, regexpr('20[0-9]{2}', titulo))
  if (length(mes) != 1 || length(ano) != 1) return(c(NA_integer_, NA_integer_))
  c(as.integer(ano), unname(mes))
}

# 'PEND_202507.csv' -> 2025, 7 | 'beps052026_final.xls' -> 2026, 5 | sem data -> NA
data_do_arquivo <- function(link) {
  nome <- utils::URLdecode(basename(link))
  aaaamm <- regmatches(nome, regexec('(?<![0-9])(20[0-9]{2})(0[1-9]|1[0-2])(?![0-9])', nome, perl = TRUE))[[1]]
  mmaaaa <- regmatches(nome, regexec('(?<![0-9])(0[1-9]|1[0-2])(20[0-9]{2})(?![0-9])', nome, perl = TRUE))[[1]]
  if (length(mmaaaa) == 3) return(as.integer(mmaaaa[c(3, 2)]))
  if (length(aaaamm) == 3) return(as.integer(aaaamm[c(2, 3)]))
  c(NA_integer_, NA_integer_)
}

nome_arquivo_link <- function(link) tolower(vapply(basename(link), utils::URLdecode, character(1), USE.NAMES = FALSE))


# --- Busca nas fontes ---------------------------------------------------------

# Links de um conjunto do portal do INSS. Procura pelo nome em vez de usar endereço
# fixo, porque o INSS renomeia o conjunto a cada plano de dados.
buscar_links_inss <- function(termo, padrao_conjunto) {
  resposta <- httr2::request(URL_CKAN_INSS) |>
    httr2::req_url_query(q = termo, rows = 50) |>
    httr2::req_timeout(60) |>
    insistir() |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  conjuntos <- purrr::keep(resposta$result$results, ~ grepl(padrao_conjunto, .x$name))
  recursos  <- purrr::flatten(purrr::map(conjuntos, 'resources'))
  extrair_links_inss(
    titulos = purrr::map_chr(recursos, ~ .x$name %||% ''),
    links   = purrr::map_chr(recursos, ~ .x$url  %||% '')
  )
}

extrair_links_inss <- function(titulos, links) {
  if (length(links) == 0) return(catalogo_vazio())
  datas  <- lapply(titulos, data_do_titulo)
  no_arq <- lapply(links, data_do_arquivo)

  # Título de um mês com arquivo de outro é erro da fonte: melhor ficar sem o link
  conflito <- mapply(function(t, a) !anyNA(t) && !anyNA(a) && any(t != a), datas, no_arq)
  for (i in which(conflito)) {
    warning('[CATALOGO] Link ignorado: "', titulos[i], '" leva ao arquivo ', basename(links[i]), call. = FALSE)
  }

  tibble(
    ano     = vapply(datas, `[`, integer(1), 1),
    mes     = vapply(datas, `[`, integer(1), 2),
    link    = links,
    formato = tolower(tools::file_ext(links))
  ) |>
    filter(!conflito, !is.na(ano), !is.na(mes), nzchar(link))
}

# Links do BEPS: página do último boletim + página dos anteriores. Só entram arquivos
# com mês e ano no nome (bepsMMAAAA), padrão usado desde 2019.
buscar_links_beps <- function() {
  paginas <- c(paste0(URL_BEPS, '/BEPS-anteriores'), URL_BEPS)
  links   <- unlist(lapply(paginas, function(url) {
    httr2::request(url) |>
      httr2::req_headers(Accept = 'text/html') |>
      httr2::req_timeout(60) |>
      insistir() |>
      httr2::req_perform() |>
      httr2::resp_body_html() |>
      rvest::html_elements('a') |>
      rvest::html_attr('href')
  }))
  extrair_links_beps(links)
}

extrair_links_beps <- function(links) {
  links <- unique(links[!is.na(links) & grepl('beps[0-9]{6}[^/]*\\.(xlsx?|zip)$', links, ignore.case = TRUE)])
  if (length(links) == 0) return(catalogo_vazio())
  links <- ifelse(startsWith(links, '/'), paste0('https://www.gov.br', links), links)
  datas <- lapply(links, data_do_arquivo)
  tibble(
    ano     = vapply(datas, `[`, integer(1), 1),
    mes     = vapply(datas, `[`, integer(1), 2),
    link    = links,
    formato = tolower(tools::file_ext(links))
  ) |>
    filter(!is.na(ano))
}


# --- Atualização dos catálogos ------------------------------------------------

catalogo_vazio <- function() {
  tibble(ano = integer(), mes = integer(), link = character(), formato = character())
}

ler_catalogo <- function(caminho) {
  if (!file.exists(caminho)) return(catalogo_vazio() |> mutate(origem = character()))
  cat <- readr::read_delim(caminho, delim = ';', show_col_types = FALSE)
  if (!'origem' %in% names(cat)) cat$origem <- 'auto'
  cat |> mutate(ano = as.integer(ano), mes = as.integer(mes), origem = coalesce(origem, 'manual'))
}

# Junta o que a fonte publica hoje ao catálogo salvo. Devolve o catálogo novo e o que mudou
mesclar_catalogo <- function(salvo, achado) {
  # Havendo mais de um arquivo no mês, fica o que já está no catálogo; senão, o último da lista
  conhecidos <- paste(salvo$ano, salvo$mes, nome_arquivo_link(salvo$link))
  achado <- achado |>
    mutate(conhecido = paste(ano, mes, nome_arquivo_link(link)) %in% conhecidos, ordem = row_number()) |>
    group_by(ano, mes) |>
    arrange(desc(conhecido), desc(ordem), .by_group = TRUE) |>
    slice(1) |>
    ungroup()

  novos <- achado |> anti_join(salvo, by = c('ano', 'mes'))

  alterados <- achado |>
    filter(!conhecido) |>
    inner_join(salvo |> filter(origem == 'auto') |> select(ano, mes, link_antigo = link), by = c('ano', 'mes'))

  colunas  <- c('ano', 'mes', 'link', 'formato')
  catalogo <- salvo |>
    anti_join(alterados, by = c('ano', 'mes')) |>
    bind_rows(bind_rows(novos[colunas], alterados[colunas]) |> mutate(origem = 'auto')) |>
    arrange(desc(ano), desc(mes))

  list(catalogo = catalogo, novos = novos[colunas], alterados = alterados[c(colunas, 'link_antigo')])
}

# Meses sem link entre o início do catálogo e o último que a fonte já deveria ter publicado
meses_sem_link <- function(catalogo, hoje = Sys.Date(), atraso = 2L) {
  if (nrow(catalogo) == 0) return(character(0))
  tem <- as.Date(sprintf('%d-%02d-01', catalogo$ano, catalogo$mes))
  fim <- seq(as.Date(format(hoje, '%Y-%m-01')), length.out = 2, by = paste0('-', atraso, ' months'))[2]
  if (fim < min(tem)) return(character(0))
  faltam <- setdiff(as.character(seq(min(tem), fim, by = 'month')), as.character(tem))
  format(as.Date(faltam), '%m/%Y')
}

# Links iguais em meses diferentes costumam ser erro de digitação
links_repetidos <- function(catalogo) {
  catalogo |> group_by(link) |> filter(n() > 1) |> ungroup() |> arrange(link, ano, mes)
}

CATALOGOS <- list(
  beps = list(
    arquivo = 'beps_catalogo.csv',
    prefixo = 'beps_',
    buscar  = buscar_links_beps
  ),
  indeferidos = list(
    arquivo = 'indeferidos_catalogo.csv',
    prefixo = 'indeferidos_',
    buscar  = function() buscar_links_inss('indeferidos', '^(inss-)?beneficios-indeferidos(-plano.*)?$')
  ),
  concedidos = list(   # só para o índice regional: auxílio-doença por UF
    arquivo = 'concedidos_catalogo.csv',
    prefixo = 'concedidos_',
    buscar  = function() buscar_links_inss('concedidos', '^(inss-)?beneficios-concedidos(-plano.*)?$')
  ),
  pendentes = list(
    arquivo = 'pendentes_catalogo.csv',
    prefixo = 'pendentes_',
    buscar  = function() buscar_links_inss('pendentes', 'requerimentos-administrativos-pendentes')
  )
)

# Atualiza os quatro catálogos e devolve um resumo por catálogo (usado no relatório).
# 'separar_cache' recebe os prefixos de cache dos meses cujo arquivo mudou na fonte.
atualizar_catalogos <- function(dir_config, catalogos = CATALOGOS, separar_cache = function(prefixos) NULL,
                                hoje = Sys.Date()) {
  message('\n[CATALOGOS] Procurando links novos no BEPS e no INSS...')

  resumo <- lapply(names(catalogos), function(nome) {
    info    <- catalogos[[nome]]
    caminho <- file.path(dir_config, info$arquivo)
    salvo   <- ler_catalogo(caminho)
    achado  <- tentar(info$buscar(), paste('Catalogo', nome, '(usando o salvo)'))
    fonte_ok <- !is.null(achado) && nrow(achado) > 0

    res <- if (fonte_ok) mesclar_catalogo(salvo, achado) else
      list(catalogo = salvo, novos = catalogo_vazio(), alterados = catalogo_vazio())

    if (nrow(res$novos) + nrow(res$alterados) > 0) {
      gravar_csv(res$catalogo, caminho, gravar = function(d, f) readr::write_delim(d, f, delim = ';'))
    }
    if (nrow(res$alterados) > 0) {
      separar_cache(sprintf('%s%d%02d', info$prefixo, res$alterados$ano, res$alterados$mes))
    }

    faltam    <- meses_sem_link(res$catalogo, hoje)
    repetidos <- links_repetidos(res$catalogo)
    message('  ', nome, ': ', if (fonte_ok) '' else 'FONTE INDISPONIVEL, ',
            nrow(res$novos), ' novo(s), ', nrow(res$alterados), ' alterado(s), ',
            length(faltam), ' mes(es) sem link',
            if (length(faltam) > 0) paste0(' (', paste(tail(faltam, 6), collapse = ', '), ')'))
    if (nrow(repetidos) > 0) {
      warning('[CATALOGO] ', nome, ': mesmo link em meses diferentes: ',
              paste0(repetidos$mes, '/', repetidos$ano, collapse = ', '), call. = FALSE)
    }

    list(nome = nome, fonte_ok = fonte_ok, novos = res$novos, alterados = res$alterados,
         faltam = faltam, repetidos = repetidos)
  })
  invisible(setNames(resumo, names(catalogos)))
}
