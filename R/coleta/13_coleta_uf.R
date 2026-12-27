# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                   Coleta por UF, para o índice regional                      #
#                                                                              #
# ============================================================================ #

# Atualiza data/raw/uf_*.csv. Cada fonte é independente: se uma falha, o CSV dela fica como
# estava e o script termina como PARCIAL. Aí o orquestrador mantém a edição regional anterior.
# Saúde, energia e salário mínimo saem dos caches que os scripts 04, 06 e 07 acabaram de gravar.

# --- Pacotes e Configuração ---------------------------------------------------

library(dplyr)
library(readr)
library(here)

source(here('R', 'comum', 'comum.R'),    encoding = 'UTF-8')
source(here('R', 'comum', 'regional.R'), encoding = 'UTF-8')

DATA_INICIO <- as.Date(Sys.getenv('IEPB_DATA_INICIO', unset = '2012-01-01'))
HOJE        <- Sys.Date()
DIR_INPUT   <- here('data', 'raw', 'input')
DIR_CACHE   <- file.path(DIR_INPUT, '13_uf')
dir.create(DIR_CACHE, showWarnings = FALSE, recursive = TRUE)

# Só para testes: restringe as fontes (ex.: 'mds,ibge')
SO_FONTES <- strsplit(Sys.getenv('IEPB_SO_FONTES'), ',')[[1]]

REGIOES <- carregar_regioes()
UFS     <- REGIOES$uf
UF_IBGE <- setNames(REGIOES$uf, REGIOES$codigo_ibge)
NAVEGADOR <- 'Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36'


# --- Utilitários --------------------------------------------------------------

arquivo_uf <- function(nome) here('data', 'raw', paste0('uf_', nome, '.csv'))
ler_uf     <- function(nome) read_csv(arquivo_uf(nome), show_col_types = FALSE)
primeiro_dia <- function(ano, mes) as.Date(sprintf('%d-%02d-01', as.integer(ano), as.integer(mes)))

baixar_http <- function(url, extensao = '', limite = 900) {
  destino <- tempfile(fileext = extensao)
  httr2::request(url) |>
    httr2::req_user_agent(NAVEGADOR) |>
    httr2::req_timeout(limite) |>
    insistir(4) |>
    httr2::req_perform(path = destino)
  destino
}

# Substitui no CSV as linhas com a mesma chave das novas e preserva o resto
mesclar_uf <- function(nome, novos, chave) {
  if (is.null(novos) || nrow(novos) == 0) return(invisible(0L))
  if (anyDuplicated(novos[chave])) stop('linhas repetidas em ', nome)
  antigos <- if (file.exists(arquivo_uf(nome))) ler_uf(nome) else novos[0, ]
  novos   <- as_tibble(novos)[names(antigos)]
  for (v in names(antigos)) if (inherits(antigos[[v]], 'Date')) novos[[v]] <- as.Date(novos[[v]])
  final   <- bind_rows(anti_join(antigos, novos, by = chave), novos) |> arrange(across(all_of(chave)))
  gravar_csv(final, arquivo_uf(nome))
  message('[GRAVACAO] uf_', nome, '.csv: ', nrow(novos), ' linhas novas/atualizadas, ', nrow(final), ' no total')
}

falhas <- character()
fonte  <- function(nome, atualizar) {
  if (length(SO_FONTES) > 0 && !nome %in% SO_FONTES) return(invisible())
  message('\n[', toupper(nome), ']')
  tryCatch(atualizar(), error = function(e) {
    falhas <<- c(falhas, nome)
    warning('[FALHA] ', nome, ': ', conditionMessage(e), '. O arquivo anterior foi mantido.', call. = FALSE)
  })
}

extrair <- function(arquivo, padrao) {
  dir <- tempfile('ext_'); dir.create(dir)
  ok  <- tryCatch({ archive::archive_extract(arquivo, dir = dir); TRUE }, error = function(e) FALSE)
  if (!ok || length(list.files(dir, recursive = TRUE)) == 0) {
    sete <- here('tools', '7za.exe')
    if (file.exists(sete)) system2(sete, c('x', shQuote(arquivo), paste0('-o', shQuote(dir)), '-y'), stdout = FALSE)
  }
  achados <- list.files(dir, padrao, full.names = TRUE, recursive = TRUE, ignore.case = TRUE)
  if (length(achados) == 0) stop('nada extraido de ', basename(arquivo))
  achados
}

# Meses que a fonte já deve ter publicado e que ainda não estão no CSV
meses_que_faltam <- function(existentes, inicio, atraso_dias) {
  esperados <- seq(as.Date(inicio), as.Date(format(HOJE - atraso_dias, '%Y-%m-01')), by = 'month')
  esperados[!as.character(esperados) %in% as.character(existentes)]
}


# --- Saúde (caches do 04): internações por atendimento, óbitos por residência --

fonte('saude', function() {
  dir  <- file.path(DIR_INPUT, '04_saude')
  icsap    <- normalizar_cid(read_csv(here('config', 'icsap_cids.csv'), show_col_types = FALSE)$cid)
  suicidio <- c(paste0('X', 60:84), 'Y870')
  anos <- function(prefixo) {
    f <- list.files(dir, paste0('^', prefixo, '_\\d{4}\\.rds$'), full.names = TRUE)
    f[as.integer(sub('.*_(\\d{4})\\.rds$', '\\1', f)) >= as.integer(format(DATA_INICIO, '%Y')) | file.mtime(f) > Sys.time() - 86400]
  }

  sih <- bind_rows(lapply(anos('sih_uf'), readRDS))
  if (nrow(sih) > 0) {
    completos <- sih |> count(ano, mes) |> filter(n == 27)
    sih |> semi_join(completos, by = c('ano', 'mes')) |>
      tidyr::pivot_longer(starts_with('internacoes_'), names_to = 'serie', values_to = 'valor') |>
      transmute(data = primeiro_dia(ano, mes), uf, serie, valor) |>
      mesclar_uf('saude', novos = _, chave = c('serie', 'uf', 'data'))
  }

  for (f in anos('sim')) {
    x    <- readRDS(f)
    cid  <- as.character(x$CAUSABAS); dia <- as.character(x$DTOBITO)
    base <- tibble(
      ano = as.integer(substr(dia, 5, 8)), mes = as.integer(substr(dia, 3, 4)),
      uf  = unname(UF_IBGE[substr(as.character(x$CODMUNRES), 1, 2)]),
      obitos_causas_externas         = substr(cid, 1, 1) %in% c('V', 'W', 'X', 'Y'),
      suicidio                       = match_cid(cid, suicidio),
      mortalidade_infantil_evitaveis = eh_menor_1_ano(as.character(x$IDADE)) & match_cid(cid, icsap)
    )
    base |> filter(!is.na(cid), !is.na(ano), !is.na(mes), !is.na(uf)) |>
      tidyr::pivot_longer(-c(ano, mes, uf), names_to = 'serie', values_to = 'caso') |>
      group_by(ano, mes, uf, serie) |> summarise(valor = sum(caso), .groups = 'drop') |>
      transmute(data = primeiro_dia(ano, mes), uf, serie, valor) |>
      mesclar_uf('saude', novos = _, chave = c('serie', 'uf', 'data'))
  }
})


# --- Energia (cache do 06) e salário mínimo (cache do 07) ---------------------

fonte('energia', function() {
  f <- file.path(DIR_INPUT, '06_servicos', 'aneel_inadimplencia.rds')
  if (!file.exists(f)) stop('cache da ANEEL ausente; rode o 06 antes')
  as_tibble(readRDS(f)) |>
    filter(SigIndicador %in% c('IResBR1', 'IResBRCrt'), as.integer(AnoIndice) >= 2014) |>
    transmute(cnpj = substr(sprintf('%014.0f', as.numeric(NumCNPJ)), 1, 8), indicador = SigIndicador,
              data = primeiro_dia(AnoIndice, NumPeriodoIndice), valor = as.numeric(VlrIndiceEnviado)) |>
    filter(!is.na(valor), !(indicador == 'IResBR1' & valor > 100)) |>   # acima de 100% é erro da fonte
    group_by(data, cnpj, indicador) |>
    summarise(valor = if (indicador[1] == 'IResBR1') mean(valor) else sum(valor), .groups = 'drop') |>
    mesclar_uf('energia', novos = _, chave = c('data', 'cnpj', 'indicador'))

  novas <- setdiff(filter(ler_uf('energia'), data >= HOJE - 730)$cnpj, ler_uf('distribuidoras')$cnpj)
  if (length(novas) > 0) message('[AVISO] Distribuidoras sem UF em uf_distribuidoras.csv: ', paste(novas, collapse = ', '))
})

fonte('salario_minimo', function() {
  f <- file.path(DIR_INPUT, '07_custos', 'dieese_salario_minimo.rds')
  if (!file.exists(f)) stop('cache do salario minimo ausente; rode o 07 antes')
  as_tibble(readRDS(f)) |> filter(data >= as.Date('2011-01-01'), !is.na(sm_nominal)) |>
    transmute(data, valor = sm_nominal) |>
    mesclar_uf('salario_minimo', novos = _, chave = 'data')
})


# --- DIEESE: cesta por capital ------------------------------------------------
# A série por capital fica só no cache local (data/raw/input/), que o Git ignora

fonte('cesta', function() {
  cidades <- tribble(
    ~cidade, ~uf, ~codigo,
    'Aracaju', 'SE', 16, 'Belém', 'PA', 13, 'Belo Horizonte', 'MG', 2, 'Brasília', 'DF', 9, 'Campo Grande', 'MS', 19,
    'Curitiba', 'PR', 4, 'Florianópolis', 'SC', 1, 'Fortaleza', 'CE', 11, 'Goiânia', 'GO', 10, 'João Pessoa', 'PB', 3,
    'Natal', 'RN', 15, 'Porto Alegre', 'RS', 5, 'Recife', 'PE', 12, 'Rio de Janeiro', 'RJ', 6, 'Salvador', 'BA', 7,
    'São Paulo', 'SP', 8, 'Vitória', 'ES', 14
  )
  linhas <- lapply(seq_len(nrow(cidades)), function(i) {
    if (i > 1) Sys.sleep(1)
    tabela <- httr2::request('https://www.dieese.org.br/cesta/cidade') |>
      httr2::req_user_agent(NAVEGADOR) |>
      httr2::req_body_form(farinha = 'true', cidades = as.character(cidades$codigo[i]), tipoDado = '4', produtos = '1',
                           dataInicial = '012011', dataFinal = format(HOJE, '%m%Y')) |>
      httr2::req_timeout(60) |> insistir() |> httr2::req_perform() |>
      httr2::resp_body_html() |> rvest::html_element('table#dados') |> rvest::html_table()
    names(tabela) <- c('periodo', 'valor')
    tabela |> filter(grepl('^\\d{2}-\\d{4}$', periodo)) |>
      transmute(data = primeiro_dia(substr(periodo, 4, 7), substr(periodo, 1, 2)), cidade = cidades$cidade[i], uf = cidades$uf[i],
                valor = as.numeric(gsub(',', '.', gsub('[^0-9,]', '', valor))))
  })
  cesta <- bind_rows(linhas) |> filter(!is.na(valor))
  if (n_distinct(cesta$cidade) != nrow(cidades)) stop('capitais sem dado')
  saveRDS(cesta, file.path(DIR_CACHE, 'cesta_cidade.rds'))
  message('[OK] Cesta: ', nrow(cidades), ' capitais, ate ', max(cesta$data))
})


# --- IBGE: INPC por área, PNAD por UF e população -----------------------------

sidra <- function(caminho) {
  x <- repetir(\() jsonlite::fromJSON(baixar_http(paste0('https://apisidra.ibge.gov.br/values/', caminho))))
  rotulos <- unlist(x[1, ])
  dados   <- x[-1, ]
  dados$V <- suppressWarnings(as.numeric(dados$V))
  coluna  <- function(padrao) dados[[names(rotulos)[grepl(padrao, rotulos)][1]]]
  list(dados = dados, coluna = coluna)
}

fonte('ibge', function() {
  tabelas <- list(c(2951, '201101-201112'), c(1100, '201201-201912'), c(7063, paste0('202001-', format(HOJE, '%Y%m'))))
  itens   <- c(aluguel = 7448, alimentos_domicilio = 7171)
  inpc <- bind_rows(lapply(tabelas, function(t) bind_rows(lapply(names(itens), function(i) {
    x <- sidra(sprintf('t/%s/n6/all/n7/all/v/44/p/%s/c315/%d', t[1], t[2], itens[[i]]))
    rotulo <- unique(x$coluna('subitem$'))
    if (length(rotulo) != 1 || !grepl(if (i == 'aluguel') 'Aluguel' else 'no domic', rotulo)) stop('item inesperado no INPC: ', rotulo[1])
    tibble(data = as.Date(paste0(x$coluna('^Mês \\(C'), '01'), '%Y%m%d'), area = x$dados$D1N,
           uf = sub('.* - ', '', x$dados$D1N), item = i, valor = x$dados$V)
  }))))
  mesclar_uf('inpc', filter(inpc, !is.na(valor)), c('item', 'data', 'area'))

  pnad <- function(tabela, variavel, serie, resto = '') {
    x <- sidra(sprintf('t/%s/n3/all/v/%s/p/all%s', tabela, variavel, resto))
    d <- tibble(trimestre = as.integer(x$coluna('^Trimestre \\(C')), uf = unname(UF_IBGE[x$dados$D1C]), serie = serie, valor = x$dados$V)
    if (nzchar(resto)) d$categoria <- x$coluna('categoria do emprego.*C')
    d
  }
  variaveis <- jsonlite::fromJSON(baixar_http('https://servicodados.ibge.gov.br/api/v3/agregados/6474/metadados'))$variaveis
  nominal   <- variaveis$id[grepl('^Massa de rendimento mensal nominal', variaveis$nome) & !grepl('[Vv]aria', variaveis$nome)][1]
  if (is.na(nominal)) stop('massa nominal nao localizada na tabela 6474')
  ocupacao  <- pnad(4097, 4090, NA_character_, '/c11913/96165,31723,31726,31729,96171,31731') |>
    mutate(serie = if_else(categoria == '96165', 'ocupados', 'informais_aprox'), valor = coalesce(valor, 0)) |>
    group_by(trimestre, uf, serie) |> summarise(valor = sum(valor), .groups = 'drop')
  bind_rows(pnad(8529, 12466, 'informalidade_pct'), pnad(5606, 6293, 'massa_real'), pnad(6474, nominal, 'massa_nominal'), ocupacao) |>
    filter(!is.na(valor)) |>
    mesclar_uf('pnad', novos = _, chave = c('serie', 'trimestre', 'uf'))

  x <- sidra('t/6579/n3/all/v/9324/p/all')
  tibble(ano = as.integer(x$coluna('^Ano \\(C')), uf = unname(UF_IBGE[x$dados$D1C]), populacao = x$dados$V) |>
    filter(!is.na(populacao), ano >= 2011) |>
    mesclar_uf('populacao', novos = _, chave = c('ano', 'uf'))
})


# --- MDS: Bolsa Família, Auxílio Brasil, CadÚnico e BPC -----------------------

fonte('mds', function() {
  campos <- c(bf_familias = 'qtd_familias_beneficiarias_bolsa_familia', bf_valor = 'valor_repassado_bolsa_familia',
              ab_familias = 'pab_qtd_fam_benef_i', ab_valor = 'pab_valor_pago_d',
              cad_baixa_renda   = 'cadun_qtd_familias_cadastradas_baixa_renda_i',
              cad_acima_meio_sm = 'cadun_qtd_familias_cadastradas_rfpc_acima_meio_sm_i',
              bpc_idosos = 'bpc_idoso_ben_i', bpc_pcd = 'bpc_pcd_ben_i')
  for (ano in max(2012L, as.integer(format(DATA_INICIO, '%Y'))):as.integer(format(HOJE, '%Y'))) {
    f <- baixar_http(paste0('https://aplicacoes.mds.gov.br/sagi/servicos/misocial?q=*:*&fq=tipo_s:mes_mu&fq=anomes_s:', ano,
                            '*&wt=csv&rows=10000000&fl=codigo_ibge,anomes_s,', paste(campos, collapse = ',')))
    x <- data.table::fread(f, colClasses = list(character = c('codigo_ibge', 'anomes_s')), data.table = FALSE)
    if (nrow(x) == 0) next
    x$uf <- unname(UF_IBGE[substr(x$codigo_ibge, 1, 2)])
    if (anyNA(x$uf)) stop('municipio sem UF em ', ano)
    soma <- function(v) if (all(is.na(v))) NA_real_ else sum(as.numeric(v), na.rm = TRUE)
    x |> group_by(data = as.Date(paste0(anomes_s, '01'), '%Y%m%d'), uf) |>
      summarise(across(all_of(unname(campos)), soma), .groups = 'drop') |>
      rename(all_of(campos)) |>
      mesclar_uf('beneficios', novos = _, chave = c('data', 'uf'))
  }
})


# --- ANP: botijão de 13 kg ----------------------------------------------------

resumir_glp <- function(f) {
  if (identical(readBin(f, 'raw', 2), charToRaw('PK'))) {
    bruto  <- suppressMessages(readxl::read_excel(f, col_names = FALSE, col_types = 'text'))
    linhas <- apply(bruto, 1, function(v) paste0(ifelse(is.na(v), '', v), collapse = ''))
    x <- read_delim(I(linhas), delim = ';', col_types = cols(.default = 'c'))
    x[['Valor de Venda']] <- as.character(as.numeric(gsub(',', '.', x[['Valor de Venda']])) / 100)   # .xlsx traz centavos
  } else {
    x <- suppressWarnings(read_delim(f, delim = ';', lazy = FALSE, col_types = cols(.default = 'c'), locale = locale(encoding = 'latin1')))
    if (nrow(x) < 0.95 * (length(read_lines(f)) - 1)) stop('arquivo lido pela metade')
  }
  tibble(uf = x[[grep('^Estado', names(x))[1]]], data = as.Date(x[['Data da Coleta']], '%d/%m/%Y'),
         preco = as.numeric(gsub(',', '.', x[['Valor de Venda']])), unidade = x[['Unidade de Medida']]) |>
    filter(unidade == 'R$ / 13 kg', uf %in% UFS, !is.na(data), !is.na(preco)) |>
    group_by(data = as.Date(format(data, '%Y-%m-01')), uf) |>
    summarise(valor = round(mean(preco), 6), n = n(), .groups = 'drop')
}

fonte('glp', function() {
  base  <- 'https://www.gov.br/anp/pt-br/centrais-de-conteudo/dados-abertos/arquivos/shpc/dsas/glp/'
  achou <- as.Date(character())
  for (ano in max(2012L, as.integer(format(DATA_INICIO, '%Y'))):as.integer(format(HOJE, '%Y'))) for (sem in c('01', '02')) {
    for (nome in sprintf(c('glp-%d-%s.csv', 'precos-semestrais-glp%d-%s.csv', 'precos-semestrais-glp-%d-%s.csv'), ano, sem)) {
      f <- tryCatch(baixar_http(paste0(base, nome)), error = function(e) NULL)
      if (is.null(f)) next
      d <- resumir_glp(f); mesclar_uf('glp', d, c('data', 'uf')); achou <- c(achou, unique(d$data)); break
    }
  }
  # Meses recentes, ainda sem arquivo semestral: os links são lidos da página da ANP
  links <- httr2::request('https://www.gov.br/anp/pt-br/centrais-de-conteudo/dados-abertos/serie-historica-de-precos-de-combustiveis') |>
    httr2::req_user_agent(NAVEGADOR) |> httr2::req_timeout(60) |> insistir() |> httr2::req_perform() |>
    httr2::resp_body_html() |> rvest::html_elements('a') |> rvest::html_attr('href')
  p <- regmatches(links, regexec('/dsan/(20[0-9]{2})/([0-9]{1,2})-[^/]*glp[^/]*$', links, ignore.case = TRUE))
  p <- tibble(url = links[lengths(p) == 3], ano = as.integer(sapply(p[lengths(p) == 3], `[`, 2)), mes = as.integer(sapply(p[lengths(p) == 3], `[`, 3))) |>
    mutate(data = primeiro_dia(ano, mes)) |> filter(data >= DATA_INICIO, !data %in% achou) |> distinct(data, .keep_all = TRUE)
  for (u in p$url) mesclar_uf('glp', resumir_glp(baixar_http(u)), c('data', 'uf'))
  if (length(achou) == 0 && nrow(p) == 0) stop('nenhum arquivo encontrado')
})


# --- INSS: benefícios indeferidos e auxílio-doença, por UF da agência ---------

MESES_NOME <- c(janeiro = 1, fevereiro = 2, marco = 3, abril = 4, maio = 5, junho = 6, julho = 7, agosto = 8,
                setembro = 9, outubro = 10, novembro = 11, dezembro = 12)
UF_NOME <- c(acre = 'AC', alagoas = 'AL', amapa = 'AP', amazonas = 'AM', bahia = 'BA', ceara = 'CE', 'distrito federal' = 'DF',
             'espirito santo' = 'ES', goias = 'GO', maranhao = 'MA', 'mato grosso' = 'MT', 'mato grosso do sul' = 'MS',
             'minas gerais' = 'MG', para = 'PA', paraiba = 'PB', parana = 'PR', pernambuco = 'PE', piaui = 'PI',
             'rio de janeiro' = 'RJ', 'rio grande do norte' = 'RN', 'rio grande do sul' = 'RS', rondonia = 'RO', roraima = 'RR',
             'santa catarina' = 'SC', 'sao paulo' = 'SP', sergipe = 'SE', tocantins = 'TO')
sem_acento <- function(x) chartr('áàâãéêíóôõúüç', 'aaaaeeiooouuc', tolower(trimws(x)))

# Os nomes das colunas ("UF" ou "UF (Nome)", "Espécie" uma ou duas vezes) e a codificação variam
ler_inss <- function(url) {
  f <- baixar_http(url)
  if (grepl('\\.zip$', url, ignore.case = TRUE)) f <- extrair(f, '\\.(txt|csv|xlsx?)$')
  quero <- '^(UF|UF \\(Nome\\)|Esp.{1,2}cie|Esp.{1,2}cie \\(Nome\\))$'
  bind_rows(lapply(f, function(arq) {
    if (identical(readBin(arq, 'raw', 2), charToRaw('PK'))) {
      topo  <- suppressMessages(readxl::read_excel(arq, col_names = FALSE, n_max = 10, col_types = 'text', .name_repair = 'minimal'))
      linha <- which(apply(topo, 1, function(l) any(grepl('^UF( \\(Nome\\))?$', trimws(l)))))[1]   # pode haver um título antes
      if (is.na(linha)) stop('coluna UF nao encontrada')
      nomes <- trimws(unlist(topo[linha, ])); usar <- grepl(quero, nomes)
      ler <- function(extra) suppressMessages(readxl::read_excel(arq, skip = linha, col_names = FALSE, .name_repair = 'minimal',
                                                                 col_types = c(ifelse(usar, 'text', 'skip'), rep('skip', extra))))
      x <- tryCatch(ler(0), error = function(e) {   # às vezes há uma coluna vazia a mais no fim
        n <- suppressWarnings(as.integer(sub('.*has ([0-9]+) columns.*', '\\1', conditionMessage(e))))
        if (is.na(n)) stop(e) else ler(n - length(usar))
      })
      names(x) <- nomes[usar]
    } else {
      codigo <- if (all(validUTF8(readLines(arq, n = 5000, warn = FALSE)))) 'UTF-8' else 'latin1'
      x <- read_delim(arq, delim = ';', locale = locale(encoding = codigo), col_types = cols(.default = 'c'), name_repair = 'minimal')
      x <- x[, grepl(quero, trimws(names(x)))]
    }
    n <- trimws(names(x))
    tibble(uf = x[[which(grepl('^UF', n))[1]]], especie = do.call(paste, unname(as.list(x[grepl('^Esp', n)]))))
  }))
}

contar_inss <- function(x, data, serie) {
  if (nrow(x) == 0) stop('nenhuma linha para ', serie, ' em ', data)
  uf <- trimws(x$uf)
  r  <- tibble(uf = coalesce(if_else(uf %in% UFS, uf, NA_character_), unname(UF_NOME[sem_acento(uf)]))) |> count(uf, name = 'valor')
  if (sum(r$valor[is.na(r$uf)]) > 0.02 * sum(r$valor)) stop('mais de 2% sem UF em ', serie, ' de ', data)
  r |> filter(!is.na(uf)) |> transmute(data = as.Date(data), uf, serie = serie, valor)
}

# Auxílio-doença previdenciário (31), hoje auxílio por incapacidade temporária; os acidentários ficam fora, como no BEPS
eh_auxilio_doenca <- function(especie) {
  u <- unique(especie); s <- sem_acento(u)
  especie %in% u[grepl('^0?31( |$)', s) | (grepl('doenca|incapacidade temp', s) & !grepl('acident', s))]
}

fonte('inss', function() {
  tem    <- ler_uf('inss')
  faltam <- function(s) meses_que_faltam(tem$data[tem$serie == s], '2018-12-01', 40)

  catalogo <- read_delim(here('config', 'indeferidos_catalogo.csv'), delim = ';', show_col_types = FALSE) |>
    filter(!is.na(link)) |> mutate(data = primeiro_dia(ano, mes))
  for (d in as.list(faltam('beneficios_indeferidos_contagem'))) {
    link <- catalogo$link[catalogo$data == d]
    if (length(link) == 0) { message('  Indeferidos: sem link para ', d); next }
    mesclar_uf('inss', contar_inss(ler_inss(link[1]), d, 'beneficios_indeferidos_contagem'), c('serie', 'data', 'uf'))
  }

  pendentes <- faltam('auxilio_doenca_concedidos')
  if (length(pendentes) == 0) return(invisible())
  id    <- 'beneficios-concedidos-plano-de-dados-abertos-jun-2023-a-dez-2027'
  lista <- tryCatch(jsonlite::fromJSON(baixar_http(paste0('https://dadosabertos.inss.gov.br/api/3/action/package_show?id=', id)))$result$resources,
                    error = function(e) NULL)
  if (is.null(lista)) {   # o portal recusa acessos do GitHub: o mês fica para a próxima vez, sem travar o índice
    message('  Concedidos: portal do INSS indisponivel; faltam ', paste(format(pendentes, '%m/%Y'), collapse = ', '))
    return(invisible())
  }
  nome <- sem_acento(lista$name)
  for (d in as.list(pendentes)) {
    mes <- names(MESES_NOME)[as.integer(format(d, '%m'))]
    url <- lista$url[grepl(mes, nome, fixed = TRUE) & grepl(format(d, '%Y'), nome, fixed = TRUE)]
    if (length(url) == 0) next
    x <- ler_inss(url[1])
    mesclar_uf('inss', contar_inss(x[eh_auxilio_doenca(x$especie), ], d, 'auxilio_doenca_concedidos'), c('serie', 'data', 'uf'))
  }
})


# --- CAGED: só os meses que faltam --------------------------------------------

ler_caged <- function(url, colunas, codificacao) {
  f <- tempfile(fileext = '.7z')
  if (!baixar_com_retry(url, f)) stop('nao baixado: ', basename(url))
  txt <- extrair(f, '\\.txt$')
  on.exit(unlink(c(f, dirname(txt[1])), recursive = TRUE))
  read_delim(txt[1], delim = ';', locale = locale(encoding = codificacao, decimal_mark = ','), lazy = FALSE,
             col_select = all_of(colunas), col_types = cols(.default = 'c')) |>
    setNames(c('uf', 'saldo', 'tipo'))
}

fonte('caged', function() {
  base <- 'ftp://ftp.mtps.gov.br/pdet/microdados/'
  for (d in as.list(meses_que_faltam(ler_uf('caged')$data, '2013-01-01', 70))) {
    ano <- format(d, '%Y'); mes <- format(d, '%m'); antigo <- d < as.Date('2020-01-01')
    x <- if (antigo) {
      ler_caged(paste0(base, 'CAGED/', ano, '/CAGEDEST_', mes, ano, '.7z'), c('Município', 'Saldo Mov', 'Tipo Mov Desagregado'), 'latin1')
    } else {   # MOV: no prazo; FOR: declarações atrasadas, desde 02/2020
      bind_rows(lapply(c('CAGEDMOV', if (d > as.Date('2020-01-01')) 'CAGEDFOR'), function(p)
        ler_caged(paste0(base, 'NOVO%20CAGED/', ano, '/', ano, mes, '/', p, ano, mes, '.7z'), c('uf', 'saldomovimentação', 'tipomovimentação'), 'UTF-8')))
    }
    x |> mutate(uf = coalesce(unname(UF_IBGE[substr(trimws(uf), 1, 2)]), 'ignorada'), saldo = as.integer(saldo), tipo = as.integer(tipo)) |>
      group_by(uf) |>
      summarise(admissoes = sum(saldo == 1L, na.rm = TRUE), desligamentos = sum(saldo == -1L, na.rm = TRUE),
                sjc = sum(tipo == (if (antigo) 4L else 31L), na.rm = TRUE)) |>
      mutate(data = d) |>
      mesclar_uf('caged', novos = _, chave = c('data', 'uf'))
  }
})


# --- SCR: carteiras de pessoa física por UF e tipo de crédito -----------------

resumir_scr <- function(csv) {
  medidas <- c(ativa = 'carteira_ativa', inadimplente = 'carteira_inadimplencia', problematica = 'ativo_problematico', vence_90d = 'a_vencer_ate_90_dias')
  x <- data.table::fread(csv, sep = ';', encoding = 'UTF-8', colClasses = 'character', data.table = FALSE, showProgress = FALSE,
                         select = c('uf', 'cliente', 'cnae_ocupacao', 'modalidade', 'submodalidade', 'origem', unname(medidas)))
  if (!setequal(unique(x$uf), UFS)) stop('UFs incompletas em ', basename(csv))
  aaaamm <- sub('.*(\\d{6})\\.csv$', '\\1', csv)
  x |> filter(cliente == 'PF') |>
    mutate(
      across(all_of(unname(medidas)), ~ as.numeric(gsub(',', '.', .x, fixed = TRUE))),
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
    mutate(data = primeiro_dia(substr(aaaamm, 1, 4), substr(aaaamm, 5, 6)))
}

fonte('scr', function() {
  for (ano in max(2012L, as.integer(format(DATA_INICIO, '%Y'))):as.integer(format(HOJE, '%Y'))) {
    zip <- tryCatch(baixar_http(paste0('https://www.bcb.gov.br/pda/desig/scrdata_', ano, '.zip'), '.zip'), error = function(e) {
      if (ano == as.integer(format(HOJE, '%Y')) && as.integer(format(HOJE, '%m')) <= 3) NULL else stop(e)   # o ano novo demora a aparecer
    })
    if (is.null(zip)) next
    dir <- tempfile('scr_'); dir.create(dir)
    for (n in grep('scrdata_\\d{6}\\.csv$', unzip(zip, list = TRUE)$Name, value = TRUE)) {   # um mês por vez, para poupar disco
      csv <- unzip(zip, files = n, exdir = dir)
      mesclar_uf('scr', resumir_scr(csv), c('data', 'uf', 'tipo', 'livre', 'divida', 'aposentado'))
      unlink(csv)
    }
    unlink(c(zip, dir), recursive = TRUE)
  }
})


# --- Encerramento -------------------------------------------------------------

if (length(falhas) > 0) {
  message('\n[COLETA PARCIAL] Fontes por UF com falha: ', paste(falhas, collapse = ', '))
  if (!interactive()) quit(save = 'no', status = STATUS_PARCIAL)
}
message('\n[OK] Coleta por UF concluida')
