# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                    Funções comuns: cadastro, gravação, coleta                #
#                                                                              #
# ============================================================================ #

# Carregado pelos scripts 01-11 com:
#   source(here::here('R', 'comum', 'comum.R'), encoding = 'UTF-8')

library(dplyr)

# Código de saída de um script que terminou, mas com alguma série em atraso.
# O orquestrador mostra esses casos como PARCIAL, em vez de OK.
STATUS_PARCIAL <- 2L

COLUNAS_RAW <- c('data', 'area', 'serie', 'valor')


# --- Cadastro -----------------------------------------------------------------

# Fonte única sobre cada série: área, fonte, código, transformação, polaridade etc.
carregar_indicadores <- function(caminho = here::here('config', 'indicadores.csv')) {
  ind <- readr::read_csv(caminho, show_col_types = FALSE)

  problemas <- c(
    if (anyDuplicated(ind$serie))                                   'serie repetida',
    if (!all(ind$transformacao %in% c('nivel', 'variacao_anual')))  'transformacao invalida',
    if (!all(ind$polaridade %in% c(-1, 1)))                         'polaridade deve ser 1 ou -1',
    if (!all(ind$usar_pca %in% c('sim', 'nao')))                    'usar_pca deve ser sim ou nao',
    if (anyNA(ind$atraso_max_meses))                                'atraso_max_meses vazio'
  )
  if (length(problemas) > 0) {
    stop('[ERRO] config/indicadores.csv: ', paste(problemas, collapse = '; '))
  }
  ind
}

# Peso oficial de cada área e bloco a que pertence (P = Pressão de Custo, R = Risco Social)
carregar_areas <- function(caminho = here::here('config', 'areas.csv'), indicadores = carregar_indicadores()) {
  areas <- readr::read_csv(caminho, show_col_types = FALSE)

  problemas <- c(
    if (anyDuplicated(areas$area))                        'area repetida',
    if (abs(sum(areas$peso) - 1) > 1e-9)                  'os pesos nao somam 1',
    if (!all(areas$bloco %in% c('P', 'R')))               'bloco deve ser P ou R',
    if (!setequal(areas$area, unique(indicadores$area)))  'areas diferentes das de config/indicadores.csv'
  )
  if (length(problemas) > 0) {
    stop('[ERRO] config/areas.csv: ', paste(problemas, collapse = '; '))
  }
  areas
}

# Códigos SGS das séries do BCB de uma área, no formato lista(nome = codigo)
codigos_sgs <- function(area_alvo, indicadores = carregar_indicadores()) {
  sel <- indicadores |> filter(area == area_alvo, !is.na(codigo_sgs))
  as.list(setNames(as.integer(sel$codigo_sgs), sel$serie))
}


# --- Internações por Covid-19 --------------------------------------------------

# Na emergência sanitária, os leitos do SUS ocupados pela Covid-19 derrubaram as demais internações, e a
# queda parecia alívio. As internações por Covid-19 são somadas às evitáveis. O arquivo é fixo: 04/2020 a
# 11/2022, por mês de processamento, como as demais internações (ver README).
SERIE_COVID <- 'internacoes_causas_evitaveis'

# d: serie, data, valor e, se for por estado, uf. Os outros indicadores não mudam
somar_covid <- function(d, covid = readr::read_csv(here::here('data', 'raw', 'uf_covid.csv'), show_col_types = FALSE)) {
  chave <- intersect(c('data', 'uf'), names(d))
  total <- covid |> group_by(across(all_of(chave))) |> summarise(internacoes_covid = sum(internacoes_covid), .groups = 'drop')
  d |>
    left_join(total, by = chave) |>
    mutate(valor = if_else(serie == SERIE_COVID, valor + coalesce(internacoes_covid, 0), valor)) |>
    select(-internacoes_covid)
}


# --- Cesta básica: capitais fixas ---------------------------------------------

# As 17 capitais que o DIEESE pesquisa sem interrupção longa; Campo Grande, desde 10/2012. As outras dez
# entraram e saíram da pesquisa, e a média mudaria por causa da lista, não do preço (ver README)
CAPITAIS_CESTA <- tibble::tribble(
  ~cidade, ~uf, ~codigo,
  'Aracaju', 'SE', 16, 'Belém', 'PA', 13, 'Belo Horizonte', 'MG', 2, 'Brasília', 'DF', 9, 'Campo Grande', 'MS', 19,
  'Curitiba', 'PR', 4, 'Florianópolis', 'SC', 1, 'Fortaleza', 'CE', 11, 'Goiânia', 'GO', 10, 'João Pessoa', 'PB', 3,
  'Natal', 'RN', 15, 'Porto Alegre', 'RS', 5, 'Recife', 'PE', 12, 'Rio de Janeiro', 'RJ', 6, 'Salvador', 'BA', 7,
  'São Paulo', 'SP', 8, 'Vitória', 'ES', 14
)

# Média e dispersão entre as capitais (d: data, cidade, valor). Mês isolado sem dado é interpolado, e a
# série vai até o último mês em que todas têm dado. Sem alguma delas, para: a lista não pode mudar sozinha
agregar_cesta <- function(d, capitais = CAPITAIS_CESTA$cidade) {
  d <- d |> filter(cidade %in% capitais, !is.na(valor))
  faltam <- setdiff(capitais, d$cidade)
  if (length(faltam) > 0) stop('capitais sem dado: ', paste(faltam, collapse = ', '))
  fim <- d |> group_by(cidade) |> summarise(fim = max(data)) |> pull(fim) |> min()
  d |>
    group_by(cidade) |> group_modify(~ completar_calendario(select(.x, data, valor))) |> ungroup() |>
    filter(data <= fim) |>
    group_by(data) |> summarise(cesta_media = mean(valor), cesta_desvio = sd(valor), n_cidades = n(), .groups = 'drop')
}


# --- Datas --------------------------------------------------------------------

meses_entre <- function(inicio, fim) {
  12L * (as.integer(format(fim, '%Y')) - as.integer(format(inicio, '%Y'))) +
    as.integer(format(fim, '%m')) - as.integer(format(inicio, '%m'))
}


# --- Gravação -----------------------------------------------------------------

# Grava num temporário e só então troca: uma interrupção não deixa o CSV pela metade
gravar_csv <- function(dados, caminho, gravar = readr::write_csv) {
  provisorio <- paste0(caminho, '.tmp')
  on.exit(unlink(provisorio), add = TRUE)
  gravar(dados, provisorio)
  if (!file.rename(provisorio, caminho)) stop('[ERRO] Nao foi possivel gravar ', caminho)
  invisible(dados)
}

# Windows e Linux diferem na 16ª casa decimal. Sem arredondar, cada execução em outra máquina
# mudaria milhares de linhas, e a revisão do pull request não mostraria o que importa.
# Resultados: 6 casas decimais. Dados brutos: 12 algarismos significativos.
gravar_resultado <- function(dados, caminho) {
  arredondar <- vapply(dados, function(x) is.double(x) && !inherits(x, 'Date'), logical(1))
  dados[arredondar] <- lapply(dados[arredondar], round, digits = 6)
  gravar_csv(dados, caminho)
}

# Faz merge com o CSV existente por chave (data, area, serie), substituindo apenas o
# que foi coletado agora e preservando o resto do histórico.
merge_e_gravar <- function(dados_novos, arquivo_saida, indicadores = carregar_indicadores()) {
  dados_novos <- as_tibble(dados_novos)
  if (nrow(dados_novos) == 0) {
    warning('[AVISO] Nenhum dado coletado; ', basename(arquivo_saida), ' mantido como estava.')
    return(invisible(NULL))
  }

  faltam <- setdiff(COLUNAS_RAW, names(dados_novos))
  if (length(faltam) > 0) stop('[ERRO] Colunas ausentes: ', paste(faltam, collapse = ', '))

  sem_cadastro <- setdiff(dados_novos$serie, indicadores$serie)
  if (length(sem_cadastro) > 0) {
    stop('[ERRO] Series fora de config/indicadores.csv: ', paste(sem_cadastro, collapse = ', '))
  }

  # Valor vazio não pode apagar um valor já guardado
  dados_novos <- dados_novos |> filter(is.finite(valor))

  repetidas <- dados_novos |> count(data, area, serie) |> filter(n > 1)
  if (nrow(repetidas) > 0) {
    stop('[ERRO] Meses repetidos na coleta: ', paste(unique(repetidas$serie), collapse = ', '))
  }

  preservados <- if (file.exists(arquivo_saida)) {
    readr::read_csv(arquivo_saida, show_col_types = FALSE) |>
      anti_join(dados_novos, by = c('data', 'area', 'serie'))
  } else {
    dados_novos[0, ]
  }

  dados_final <- bind_rows(preservados, dados_novos) |>
    mutate(valor = signif(valor, 12)) |>
    arrange(area, serie, data)
  gravar_csv(dados_final, arquivo_saida)

  message('[GRAVACAO] ', nrow(preservados), ' linhas preservadas + ', nrow(dados_novos),
          ' novas/atualizadas = ', nrow(dados_final), ' linhas totais')
  invisible(dados_final)
}

# Séries sem dado, ou com o último mês mais antigo do que a defasagem normal da fonte
series_atrasadas <- function(dados, indicadores, hoje = Sys.Date()) {
  ultimos <- dados |>
    filter(!is.na(valor)) |>
    group_by(serie) |>
    summarise(ultimo_mes = max(data), .groups = 'drop')

  indicadores |>
    select(serie, fonte, arquivo, atraso_max_meses) |>
    left_join(ultimos, by = 'serie') |>
    mutate(atraso_meses = meses_entre(ultimo_mes, hoje)) |>
    filter(is.na(ultimo_mes) | atraso_meses > atraso_max_meses)
}

# Última linha dos scripts de coleta: transforma falha silenciosa em status PARCIAL
encerrar_coleta <- function(arquivo_saida, indicadores = carregar_indicadores()) {
  esperadas <- indicadores |> filter(arquivo == basename(arquivo_saida))
  dados     <- if (file.exists(arquivo_saida)) {
    readr::read_csv(arquivo_saida, show_col_types = FALSE)
  } else {
    tibble(data = as.Date(character()), serie = character(), valor = double())
  }

  atrasadas <- series_atrasadas(dados, esperadas)
  if (nrow(atrasadas) == 0) {
    message('[COLETA] Todas as ', nrow(esperadas), ' series em dia')
    return(invisible(TRUE))
  }

  message('[COLETA PARCIAL] Series em atraso: ',
          paste0(atrasadas$serie, ' (ate ', atrasadas$ultimo_mes, ')', collapse = ', '))
  if (!interactive()) quit(save = 'no', status = STATUS_PARCIAL)
  invisible(FALSE)
}


# --- Coleta -------------------------------------------------------------------

# Executa uma etapa de coleta sem derrubar o script: em erro, avisa e devolve 'padrao'
tentar <- function(expr, etapa, padrao = NULL) {
  tryCatch(expr, error = function(e) {
    warning('[AVISO] ', etapa, ': ', conditionMessage(e), call. = FALSE)
    padrao
  })
}

# Download com novas tentativas e pausa progressiva. O limite de tempo do
# download.file() vem de options(timeout); avisos, como o de arquivo menor que o
# esperado, contam como falha.
baixar_com_retry <- function(url, destino, tentativas = 3, pausa = 10) {
  opcoes <- options(timeout = 300)
  on.exit(options(opcoes), add = TRUE)

  for (i in seq_len(tentativas)) {
    ok <- tryCatch(
      {
        download.file(url, destfile = destino, mode = 'wb', quiet = TRUE)
        file.size(destino) > 0
      },
      warning = function(w) FALSE,
      error   = function(e) FALSE
    )
    if (isTRUE(ok)) return(TRUE)
    if (i < tentativas) Sys.sleep(pausa * i)
  }
  FALSE
}

# Repete uma busca feita por pacote (rbcb, sidrar), que não tenta de novo sozinho
repetir <- function(buscar, tentativas = 4, pausa = 5) {
  for (i in seq_len(tentativas)) {
    resultado <- tryCatch(buscar(), error = identity)
    if (!inherits(resultado, 'error')) return(resultado)
    if (i < tentativas) Sys.sleep(pausa * i)
  }
  stop(conditionMessage(resultado))
}

# Novas tentativas para pedidos httr2, inclusive quando a conexão cai (o req_retry()
# sozinho só repete em códigos de erro; o gov.br derruba conexões com frequência)
insistir <- function(pedido, tentativas = 6) {
  httr2::req_retry(pedido, max_tries = tentativas, retry_on_failure = TRUE,
                   backoff = function(i) min(5 * i, 20))
}

# Cache .rds com validade em dias. Se a nova busca falhar, vale o cache vencido
buscar_com_cache <- function(cache_path, buscar, dias_validade, etapa, padrao = NULL) {
  existe <- file.exists(cache_path)
  idade  <- if (existe) as.numeric(difftime(Sys.time(), file.mtime(cache_path), units = 'days')) else Inf
  if (existe && idade <= dias_validade) {
    message('[CACHE] ', etapa, ': valido (', round(idade), ' dias)')
    return(readRDS(cache_path))
  }

  novo <- tentar(buscar(), etapa)
  if (!is.null(novo) && NROW(novo) > 0) {
    saveRDS(novo, cache_path)
    return(novo)
  }
  if (existe) {
    message('[CACHE] ', etapa, ': busca falhou, usando o cache de ', round(idade), ' dias')
    return(readRDS(cache_path))
  }
  padrao
}

# Anos que uma base anual precisa processar: os pedidos (a partir de 'inicio'), os que
# ainda não têm cache e os dois mais recentes, se o cache deles já passou da validade
# (o DATASUS publica primeiro uma versão preliminar). Assim, um ano publicado com atraso
# é buscado mesmo que a janela de releitura não chegue até ele.
#
# completos: anos que já têm os 12 meses no CSV. Sem cache (máquina nova, como a do
# GitHub), eles não são baixados de novo; os dois últimos são revistos a cada trimestre.
anos_base_anual <- function(caches, inicio, primeiro, ultimo, dias_validade = 90,
                            completos = integer(0), hoje = Sys.Date()) {
  anos      <- seq(primeiro, ultimo)
  sem_cache <- !file.exists(caches(anos))
  trimestre <- as.integer(format(hoje, '%m')) %% 3L == 1L
  revisar   <- ifelse(
    sem_cache & anos %in% completos,
    anos >= ultimo - 1L & trimestre,
    cache_a_revisar(caches(anos), anos, ultimo, dias_validade)
  )
  anos[anos >= inicio | revisar]
}

# Anos com os 12 meses de uma série já gravados no CSV
anos_completos <- function(arquivo, serie_alvo) {
  if (!file.exists(arquivo)) return(integer(0))
  datas <- readr::read_csv(arquivo, show_col_types = FALSE) |>
    filter(serie == serie_alvo, !is.na(valor)) |>
    pull(data)
  n <- table(format(datas, '%Y'))
  as.integer(names(n)[n == 12])
}

cache_a_revisar <- function(caminhos, anos, ultimo, dias_validade = 90) {
  idade <- as.numeric(difftime(Sys.time(), file.mtime(caminhos), units = 'days'))
  is.na(idade) | (anos >= ultimo - 1L & idade > dias_validade)
}

# Lê uma única coluna de um .dbc do DATASUS. O read.dbc() converte todas as ~113
# colunas do SIH, o que é lento e ocupa muita memória quando só uma interessa.
ler_coluna_dbc <- function(arquivo, coluna) {
  dbf <- tempfile(fileext = '.dbf')
  on.exit(unlink(dbf), add = TRUE)
  read.dbc::dbc2dbf(arquivo, dbf)

  bytes   <- readBin(dbf, 'raw', file.size(dbf))
  inteiro <- function(pos, tamanho) {
    sum(as.integer(bytes[pos + seq_len(tamanho)]) * 256^(seq_len(tamanho) - 1))
  }
  n_reg   <- inteiro(4, 4)
  cabec   <- inteiro(8, 2)
  tam_reg <- inteiro(10, 2)

  # Descritores de campo: 32 bytes cada, a partir do byte 32 (nome nos 11 primeiros)
  inicios  <- 32 * seq_len((cabec - 33) %/% 32)
  nomes    <- vapply(inicios, function(p) {
    nome <- bytes[p + 1:11]
    rawToChar(nome[cumsum(nome == as.raw(0)) == 0])
  }, character(1))
  larguras <- as.integer(bytes[inicios + 17])

  k <- match(coluna, nomes)
  if (is.na(k)) stop('Coluna ausente no DBF: ', coluna)
  if (length(bytes) < cabec + n_reg * tam_reg) stop('Arquivo DBF incompleto')

  desloc <- cabec + 1 + sum(larguras[seq_len(k - 1)])   # +1: marca de exclusao do registro
  pos    <- rep(desloc + tam_reg * (seq_len(n_reg) - 1), each = larguras[k]) + seq_len(larguras[k])
  con    <- rawConnection(bytes[pos])
  on.exit(close(con), add = TRUE)
  trimws(readChar(con, rep(larguras[k], n_reg), useBytes = TRUE))
}


# --- Regras sobre os dados ----------------------------------------------------

# Verifica se o CID começa com algum dos prefixos. Compara só os códigos distintos:
# mesmo resultado, muito mais rápido em arquivos grandes.
match_cid <- function(cid_col, prefixos) {
  if (length(prefixos) == 0) return(rep(FALSE, length(cid_col)))
  codigos <- unique(cid_col)
  casam   <- Reduce(`|`, lapply(prefixos, function(p) substr(codigos, 1, nchar(p)) == p))
  cid_col %in% codigos[which(casam)]
}

# O DATASUS grava os CIDs sem ponto (J181, não J18.1)
normalizar_cid <- function(cid) gsub('.', '', toupper(trimws(cid)), fixed = TRUE)

# Óbito em menor de 1 ano pelo código IDADE do SIM (0XX=minutos, 1XX=horas, 2XX=dias,
# 3XX=meses, 4XX=anos). Fica como texto: converter para inteiro apagaria o zero de '0XX'.
eh_menor_1_ano <- function(idade) {
  idade <- as.character(idade)
  substr(idade, 1, 1) %in% c('0', '1', '2', '3') | idade %in% '400'
}

# Arquivos do CAGED lidos pela metade: admissões E desligamentos caem juntos para menos
# de 60% da mediana dos 13 meses em volta. (Num choque real, como abr/2020, só um cai.)
meses_truncados <- function(dados) {
  if (nrow(dados) < 7) return(as.Date(character(0)))
  dados <- arrange(dados, data)
  rel   <- function(x) x / zoo::rollapply(x, 13, median, partial = TRUE)
  dados$data[rel(dados$admissoes_total) < 0.6 & rel(dados$desligamentos_total) < 0.6]
}

# Cortes menores, como os de 03/2014 e 09/2014 (-18%), escapam da regra acima. Aqui, as demissões
# sem justa causa de cada mês são comparadas à mediana dos 13 meses em volta, descontado o que é
# típico daquele mês do ano. Recebe a série inteira do CSV, e não só o que foi baixado agora.
# limite: em 12/2026, com 2013-2026 recontados, os 11 meses cortados ficavam em até 0,853, e o
# menor mês completo, pandemia inclusive, em 0,866. Um corte de 18% é apontado em cerca de 8 de 10 casos.
# excecoes: conteúdo de config/excecoes_dados.csv; os meses já listados ali não são apontados de novo.
meses_caged_suspeitos <- function(dados, limite = 0.86, excecoes = NULL) {
  dados <- dados |> filter(!is.na(valor), valor > 0) |> arrange(data)
  if (nrow(dados) < 36) return(as.Date(character(0)))
  desvio <- log(dados$valor / zoo::rollapply(dados$valor, 13, median, partial = TRUE))
  tipico <- ave(desvio, format(dados$data, '%m'), FUN = median)
  suspeitos <- dados$data[exp(desvio - tipico) < limite]

  ja_tratados <- if (is.null(excecoes)) NULL else filter(excecoes, serie == 'caged_demissao_sjc')
  for (k in seq_len(NROW(ja_tratados))) {
    suspeitos <- suspeitos[suspeitos < ja_tratados$data_inicio[k] | suspeitos > ja_tratados$data_fim[k]]
  }
  suspeitos
}

# Fontes que recebem dados de vários informantes publicam os meses finais ainda parciais.
# Devolve esses meses: os últimos com menos de 80% da mediana de informantes dos 12 anteriores.
meses_finais_incompletos <- function(datas, informantes, minimo = 0.8) {
  informantes <- informantes[order(datas)]
  datas       <- sort(datas)
  i <- length(datas)
  while (i > 1 && informantes[i] < minimo * median(informantes[max(1, i - 12):(i - 1)])) i <- i - 1
  datas[seq_along(datas) > i]
}

# Série mensal de uma fonte cujo número de informantes varia. Agregar todos faria a entrada
# de novos informantes parecer uma mudança real; aqui, cada mês cresce sobre o mesmo mês do ano
# anterior só pelo que variou entre os informantes presentes NOS DOIS. O ano-base fica com
# o total observado, e os demais são encadeados a partir dele, para frente e para trás.
#
# dados:   colunas informante, data, valor (uma linha por informante e mês)
# excluir: meses que não servem de base (quase zerados por norma, por exemplo). Ficam
#          fora do resultado, e a comparação recua mais 12 meses até achar base válida.
# modo:    'soma' para totais (encadeia pela razão) ou 'media' para percentuais (pela diferença)
# minimo:  mínimo de informantes em comum para a comparação valer
encadear_mesmos_informantes <- function(dados, ano_base, excluir = as.Date(character()),
                                        modo = c('soma', 'media'), minimo = 4L) {
  modo    <- match.arg(modo)
  agregar <- if (modo == 'soma') sum else mean
  chave   <- function(d) as.integer(format(d, '%Y')) * 12L + as.integer(format(d, '%m')) - 1L
  dados   <- dados |> mutate(k = chave(data)) |> filter(!is.na(valor), !is.na(informante), !k %in% chave(excluir))
  por_mes <- split(setNames(dados$valor, dados$informante), dados$k)
  existe  <- function(k) as.character(k) %in% names(por_mes)
  mudanca <- function(k, k_ant) {
    atual  <- por_mes[[as.character(k)]]
    antes  <- por_mes[[as.character(k_ant)]]
    comuns <- intersect(names(atual), names(antes))
    if (length(comuns) < minimo) return(NA_real_)
    if (modo == 'media') return(mean(atual[comuns] - antes[comuns]))
    if (sum(antes[comuns]) == 0) NA_real_ else sum(atual[comuns]) / sum(antes[comuns])
  }
  avancar <- if (modo == 'soma') `*` else `+`
  recuar  <- if (modo == 'soma') `/` else `-`

  meses <- sort(as.integer(names(por_mes)))
  base  <- ano_base * 12L + 0:11
  nivel <- setNames(rep(NA_real_, length(meses)), meses)
  for (k in intersect(base, meses)) nivel[as.character(k)] <- agregar(por_mes[[as.character(k)]])

  for (k in meses[meses > max(base)]) {
    ant <- k - 12L
    while (!existe(ant) && ant > min(base)) ant <- ant - 12L
    if (existe(ant)) nivel[as.character(k)] <- avancar(nivel[as.character(ant)], mudanca(k, ant))
  }
  for (k in rev(meses[meses < min(base)])) {
    if (existe(k + 12L)) nivel[as.character(k)] <- recuar(nivel[as.character(k + 12L)], mudanca(k + 12L, k))
  }

  tibble(data = as.Date(sprintf('%d-%02d-01', meses %/% 12L, meses %% 12L + 1L)), valor = unname(nivel)) |>
    filter(is.finite(valor))
}

calcular_variacao_anual <- function(valor) {
  base <- dplyr::lag(valor, 12)
  dplyr::if_else(is.na(base) | base == 0, NA_real_, (valor / base - 1) * 100)
}

# Completa o calendário e preenche lacunas internas (interpolação com sazonalidade)
completar_calendario <- function(df) {
  df <- df |> filter(!is.na(valor)) |> arrange(data)
  completo <- tibble(data = seq(min(df$data), max(df$data), by = 'month')) |>
    left_join(df, by = 'data')

  faltantes <- is.na(completo$valor)
  if (any(faltantes)) {
    completo$valor <- as.numeric(forecast::na.interp(ts(completo$valor, frequency = 12)))
  }
  completo |> mutate(estimado = faltantes)
}

# Interrompe se houver mês ausente: médias móveis e defasagens supõem meses consecutivos
exigir_meses_consecutivos <- function(datas, etapa) {
  buracos <- setdiff(as.character(seq(min(datas), max(datas), by = 'month')), as.character(datas))
  if (length(buracos) > 0) stop('[ERRO] ', etapa, ': meses ausentes: ', paste(buracos, collapse = ', '))
  invisible(TRUE)
}

NIVEIS_FAIXA <- c('Muito baixo', 'Baixo', 'Normal', 'Elevado', 'Crítico')

# Faixas por cortes fixos em z; mês sem índice fica sem faixa
classificar_faixa <- function(z) {
  factor(NIVEIS_FAIXA[findInterval(z, c(-1.5, -0.5, 0.5, 1.5)) + 1L], levels = NIVEIS_FAIXA, ordered = TRUE)
}
