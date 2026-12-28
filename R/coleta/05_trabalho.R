# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                              Grupo 05 - Trabalho                             #
#                                                                              #
# ============================================================================ #

# --- Pacotes e Configuração ---------------------------------------------------

library(httr2)
library(future)
library(rvest)
library(base64enc)
library(readr)
library(dplyr)
library(purrr)
library(furrr)
library(archive)
library(sidrar)
library(here)

source(here('R', 'comum', 'comum.R'),    encoding = 'UTF-8')
source(here('R', 'comum', 'regional.R'), encoding = 'UTF-8')   # totais por UF, para o índice regional

DATA_INICIO   <- Sys.getenv('IEPB_DATA_INICIO', unset = '2007-01-01')
DATA_FIM      <- as.Date(format(Sys.Date(), '%Y-%m-%d'))
ARQUIVO_SAIDA <- here('data', 'raw', 'raw_grupo5_trabalho.csv')

DIR_CACHE <- here('data', 'raw', 'input', '05_trabalho')
dir.create(DIR_CACHE, showWarnings = FALSE, recursive = TRUE)

FTP_CAGED_ANTIGO <- 'ftp://ftp.mtps.gov.br/pdet/microdados/CAGED/'
FTP_CAGED_NOVO   <- 'ftp://ftp.mtps.gov.br/pdet/microdados/NOVO%20CAGED/'

SJC_NOVO <- 31L
SJC_ANT  <- 4L

SIDRA_INFORMAL_PME      <- 2056L
SIDRA_VAR_INFORMAL_PME  <- 140L

# Leva a informalidade da PME (seis regiões metropolitanas, até 2015) ao nível da taxa oficial da PNAD
# Contínua. Calculado nos 15 trimestres em que as duas pesquisas coexistiram (ver README)
FATOR_PME_PNAD <- 1.148

SIDRA_INFORMALIDADE     <- '8513'
SIDRA_VAR_INFORMALIDADE <- '12466'
SIDRA_SUBUTILIZACAO     <- '6441'
SIDRA_VAR_SUBUTILIZACAO <- '4118'
SIDRA_MASSA_REND        <- '6392'
SIDRA_VAR_MASSA_REND    <- '6293'

URL_MEI_BASE <- paste0(
  'https://www8.receita.fazenda.gov.br/SimplesNacional/Aplicacoes/ATBHE/',
  'estatisticasSinac.app/EstatisticasOptantesPorDataMunicipio.aspx',
  '?tipoConsulta=2&optanteSimei=&anoConsulta='
)


# BLOCO 1: MEI =================================================================

consultar_mei_mes <- function(ano, mes) {
  ano_b64 <- gsub('=', '%3d', base64enc::base64encode(charToRaw(as.character(ano))))
  url     <- paste0(URL_MEI_BASE, ano_b64)
  
  pagina <- httr2::request(url) |>
    httr2::req_timeout(60) |>
    insistir() |>
    httr2::req_perform() |>
    httr2::resp_body_string() |>
    rvest::read_html()
  
  viewstate   <- pagina |> rvest::html_element('[name="__VIEWSTATE"]')          |> rvest::html_attr('value')
  eventval    <- pagina |> rvest::html_element('[name="__EVENTVALIDATION"]')    |> rvest::html_attr('value')
  vsgenerator <- pagina |> rvest::html_element('[name="__VIEWSTATEGENERATOR"]') |> rvest::html_attr('value')
  
  tabelas <- httr2::request(url) |>
    httr2::req_timeout(60) |>
    insistir() |>
    httr2::req_body_form(
      `__EVENTTARGET`                                  = '',
      `__EVENTARGUMENT`                                = '',
      `__LASTFOCUS`                                    = '',
      `__VIEWSTATE`                                    = viewstate,
      `__VIEWSTATEGENERATOR`                           = vsgenerator,
      `__EVENTVALIDATION`                              = eventval,
      `ctl00$ctl00$Conteudo$AntesTabela$droplistOpcao` = 'Por Dia',
      `ctl00$ctl00$Conteudo$AntesTabela$droplistMes`   = as.character(mes),
      `ctl00$ctl00$Conteudo$AntesTabela$btnExibir`     = 'Exibir Dados',
      `ctl00$ctl00$Conteudo$AposTabela$hfMunicipios`   = '',
      `ctl00$ctl00$Conteudo$AposTabela$hfUF`           = '',
      `ctl00$ctl00$Conteudo$AposTabela$hfCheck`        = 'false'
    ) |>
    httr2::req_perform() |>
    httr2::resp_body_string() |>
    rvest::read_html() |>
    rvest::html_table(fill = TRUE)
  
  tabelas[[3]] |>
    filter(Dia != '', Total != '') |>
    mutate(
      data_ref = as.Date(Dia, format = '%d/%m/%Y'),
      total    = as.integer(gsub('[.,]', '', Total))  # remove ponto E vírgula
    ) |>
    filter(!is.na(data_ref), !is.na(total)) |>
    filter(data_ref == max(data_ref)) |>
    transmute(
      data         = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
      area         = 'trabalho_informalidade',
      fonte        = 'Receita Federal',
      serie        = 'mei_estoque_mensal',
      codigo_serie = NA_integer_,
      valor        = as.numeric(total)
    )
}

coletar_mei <- function() {
  # Só meses encerrados: o do mês em curso ainda está mudando
  mes_atual <- as.Date(format(DATA_FIM, '%Y-%m-01'))
  # Um mês antes do início, porque a série é a variação entre meses vizinhos
  inicio    <- max(as.Date('2009-07-01'), seq(as.Date(DATA_INICIO), length.out = 2, by = '-1 month')[2])
  datas     <- seq(inicio, mes_atual - 1, by = 'month')
  
  dados <- map(datas, function(d) {
    ano <- as.integer(format(d, '%Y'))
    mes <- as.integer(format(d, '%m'))
    cache_path <- file.path(DIR_CACHE, paste0('mei_', ano, sprintf('%02d', mes), '.rds'))
    
    if (file.exists(cache_path)) return(readRDS(cache_path))
    
    resultado <- tryCatch(
      consultar_mei_mes(ano, mes),
      error = function(e) {
        warning('[AVISO] MEI: ', ano, '/', mes, ' — ', conditionMessage(e))
        NULL
      }
    )
    
    if (!is.null(resultado) && nrow(resultado) > 0) saveRDS(resultado, cache_path)
    resultado
  })
  
  bind_rows(compact(dados))
}

dados_mei <- tentar(coletar_mei(), 'MEI', tibble())

# A variação só vale entre meses vizinhos: se um mês falhou, o seguinte fica de fora
series_mei <- if (nrow(dados_mei) == 0) tibble() else dados_mei |>
  arrange(data) |>
  mutate(
    vizinho = meses_entre(lag(data), data) == 1L,
    valor   = if_else(vizinho, valor - lag(valor), NA_real_),
    serie   = 'mei_variacao_mensal'
  ) |>
  filter(!is.na(valor)) |>
  select(-vizinho)


# BLOCO 2: CAGED ===============================================================

# Problemas de extração em alguns meses - fallback usando 7z
CAMINHO_7ZA <- here('tools', '7za.exe')  # ajuste o caminho conforme onde extraiu

extrair_7z_com_fallback <- function(arq_7z, dir_temp_base, preferir_7za = FALSE) {
  dir_archive <- paste0(dir_temp_base, '_archive')
  if (dir.exists(dir_archive)) unlink(dir_archive, recursive = TRUE, force = TRUE)
  dir.create(dir_archive, showWarnings = FALSE, recursive = TRUE)
  
  ok <- if (preferir_7za && file.exists(CAMINHO_7ZA)) FALSE else tryCatch(
    { archive::archive_extract(arq_7z, dir = dir_archive); TRUE },
    error = function(e) FALSE
  )

  if (ok) {
    if (length(list.files(dir_archive, pattern = '\\.(txt|TXT)$')) > 0) return(dir_archive)
  }
  
  # fallback: diretório novo, nunca tocado pelo archive — evita handle travado
  if (file.exists(CAMINHO_7ZA)) {
    dir_7za <- paste0(dir_temp_base, '_7za_', sample.int(1e6, 1))
    dir.create(dir_7za, showWarnings = FALSE, recursive = TRUE)
    
    system2(
      CAMINHO_7ZA,
      c('x', shQuote(arq_7z), paste0('-o', shQuote(dir_7za)), '-y'),
      stdout = FALSE, stderr = FALSE
    )
    
    if (length(list.files(dir_7za, pattern = '\\.(txt|TXT)$')) > 0) return(dir_7za)
  }
  
  NULL
}

# Totais por UF do mesmo arquivo, para o índice regional (13_coleta_uf.R). Se falhar, só avisa
guardar_caged_uf <- function(local, saldo, tipo, codigo_sjc, data, anomes) {
  sem_travar(saveRDS(contar_caged_uf(local, saldo, tipo, codigo_sjc, data), file.path(DIR_CACHE, paste0('caged_uf_', anomes, '.rds'))),
             paste('CAGED', anomes))
}

processar_caged_antigo_mes <- function(ano, mes, refazer = FALSE) {
  anomes_inv <- paste0(sprintf('%02d', mes), ano)
  anomes     <- paste0(ano, sprintf('%02d', mes))
  cache_path <- file.path(DIR_CACHE, paste0('caged_ant_', anomes, '.rds'))
  if (!refazer && file.exists(cache_path)) return(readRDS(cache_path))
  
  url_7z <- paste0(FTP_CAGED_ANTIGO, ano, '/CAGEDEST_', anomes_inv, '.7z')
  arq_7z <- tempfile(fileext = '.7z')
  ok     <- baixar_com_retry(url_7z, arq_7z)
  
  if (!ok) {
    warning('[AVISO] CAGED antigo: nao baixado para ', anomes)
    return(NULL)
  }
  
  tryCatch(
    {
      dir_temp_base <- file.path(tempdir(), paste0('caged_ant_', anomes))
      dir_resultado <- extrair_7z_com_fallback(arq_7z, dir_temp_base, preferir_7za = refazer)
      if (is.null(dir_resultado)) stop('Falha na extracao (archive e 7za)')
      
      txts <- list.files(dir_resultado, pattern = '\\.txt$|\\.TXT$', full.names = TRUE)
      if (length(txts) == 0) stop('Nenhum TXT extraido do 7z')
      
      raw <- readr::read_delim(
        txts[1],
        delim          = ';',
        locale         = readr::locale(encoding = 'latin1', decimal_mark = ','),
        col_select     = c('Saldo Mov', 'Tipo Mov Desagregado', any_of('Município')),  # as unicas usadas
        col_types      = readr::cols(.default = 'c')
      )
      
      resultado <- raw |>
        mutate(
          saldo    = as.integer(as.character(.data[['Saldo Mov']])),
          tipo_mov = as.integer(as.character(.data[['Tipo Mov Desagregado']])),
          data_ref = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-'))
        ) |>
        summarise(
          admissoes_total     = sum(saldo ==  1L, na.rm = TRUE),
          desligamentos_total = sum(saldo == -1L, na.rm = TRUE),
          demissao_sjc        = sum(tipo_mov == SJC_ANT, na.rm = TRUE),
          data                = first(data_ref)
        )
      
      if (!refazer) saveRDS(resultado, cache_path)  # ao refazer, quem chama decide se troca
      guardar_caged_uf(raw[['Município']], raw[['Saldo Mov']], raw[['Tipo Mov Desagregado']], SJC_ANT, resultado$data, anomes)
      resultado
    },
    error = function(e) {
      warning('[AVISO] CAGED antigo ', anomes, ': ', conditionMessage(e))
      NULL
    }
  )
}

processar_caged_novo_mes <- function(ano, mes) {
  anomes     <- paste0(ano, sprintf('%02d', mes))
  cache_path <- file.path(DIR_CACHE, paste0('caged_nov_', anomes, '.rds'))
  if (file.exists(cache_path)) return(readRDS(cache_path))
  
  base_url <- paste0(FTP_CAGED_NOVO, ano, '/', anomes, '/')
  
  ler_caged_7z <- function(prefixo) {
    url    <- paste0(base_url, prefixo, anomes, '.7z')
    arq_7z <- tempfile(fileext = '.7z')
    ok     <- baixar_com_retry(url, arq_7z)
    if (!ok) return(NULL)
    
    dir_temp_base <- file.path(tempdir(), paste0(prefixo, '_', anomes))
    dir_resultado <- extrair_7z_com_fallback(arq_7z, dir_temp_base)
    if (is.null(dir_resultado)) return(NULL)
    
    txts <- list.files(dir_resultado, pattern = '\\.txt$|\\.TXT$', full.names = TRUE)
    if (length(txts) == 0) return(NULL)
    
    readr::read_delim(
      txts[1],
      delim          = ';',
      locale         = readr::locale(encoding = 'UTF-8', decimal_mark = ','),
      col_select     = c('saldomovimentação', 'tipomovimentação', any_of('uf')),  # as unicas usadas
      col_types      = readr::cols(.default = 'c')
    )
  }
  
  tryCatch(
    {
      raw_mov <- ler_caged_7z('CAGEDMOV')
      raw_for <- if (is.null(raw_mov)) NULL else ler_caged_7z('CAGEDFOR')
      # MOV traz as declarações no prazo; FOR, as entregues com atraso (desde fev/2020).
      # Com um só dos dois, o mês sairia incompleto e ficaria assim no cache.
      if (is.null(raw_mov)) stop('arquivo principal (CAGEDMOV) nao baixado')
      if (is.null(raw_for) && anomes > '202001') stop('arquivo complementar (CAGEDFOR) nao baixado')
      raw <- bind_rows(compact(list(raw_mov, raw_for)))
      
      resultado <- raw |>
        mutate(
          saldo    = as.integer(as.character(.data[['saldomovimentação']])),
          tipo_mov = as.integer(as.character(.data[['tipomovimentação']])),
          data_ref = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-'))
        ) |>
        summarise(
          admissoes_total     = sum(saldo ==  1L, na.rm = TRUE),
          desligamentos_total = sum(saldo == -1L, na.rm = TRUE),
          demissao_sjc        = sum(tipo_mov == SJC_NOVO, na.rm = TRUE),
          data                = first(data_ref)
        )
      
      saveRDS(resultado, cache_path)
      guardar_caged_uf(raw[['uf']], raw[['saldomovimentação']], raw[['tipomovimentação']], SJC_NOVO, resultado$data, anomes)
      resultado
    },
    error = function(e) {
      warning('[AVISO] Novo CAGED ', anomes, ': ', conditionMessage(e))
      NULL
    }
  )
}

# Os arquivos do CAGED não mudam depois de publicados e são grandes (~50 MB por mês), então
# só se baixa o que falta no CSV. Para refazer tudo: caged_refazer: true no pipeline.yml
CAGED_REFAZER <- Sys.getenv('IEPB_CAGED_REFAZER') == 'sim'
caged_que_temos <- if (CAGED_REFAZER || !file.exists(ARQUIVO_SAIDA)) character(0) else {
  read_csv(ARQUIVO_SAIDA, show_col_types = FALSE) |>
    filter(serie == 'caged_demissao_sjc', !is.na(valor)) |>
    pull(data) |>
    as.character()
}

plan(multisession, workers = 3)

datas_antigo <- if (as.Date(DATA_INICIO) <= as.Date('2019-12-01')) {
  seq(as.Date(DATA_INICIO), as.Date('2019-12-01'), by = 'month')
} else {
  as.Date(character(0))
}

datas_novo <- seq(max(as.Date('2020-01-01'), as.Date(DATA_INICIO)), DATA_FIM, by = 'month')

datas_antigo <- datas_antigo[!as.character(datas_antigo) %in% caged_que_temos]
datas_novo   <- datas_novo[!as.character(datas_novo) %in% caged_que_temos]
message('[CAGED] Meses a buscar: ', length(datas_antigo) + length(datas_novo))

dados_antigo <- furrr::future_map(
  datas_antigo,
  ~ processar_caged_antigo_mes(as.integer(format(.x, '%Y')), as.integer(format(.x, '%m'))),
  .options = furrr_options(seed = NULL)
)

dados_novo <- furrr::future_map(
  datas_novo,
  ~ processar_caged_novo_mes(as.integer(format(.x, '%Y')), as.integer(format(.x, '%m'))),
  .options = furrr_options(seed = NULL)
)

plan(sequential)

dados_caged <- bind_rows(
  tibble(data = as.Date(character()), admissoes_total = integer(),
         desligamentos_total = integer(), demissao_sjc = integer()),
  compact(c(dados_antigo, dados_novo))
)

# Arquivos lidos pela metade (ver meses_truncados): tenta recuperar; o cache só é trocado se o novo arquivo trouxer mais dados
for (d in as.list(meses_truncados(dados_caged))) {
  if (d > as.Date('2019-12-01')) next
  ano   <- as.integer(format(d, '%Y'))
  mes   <- as.integer(format(d, '%m'))
  novo  <- processar_caged_antigo_mes(ano, mes, refazer = TRUE)
  atual <- dados_caged$desligamentos_total[dados_caged$data == d]
  if (!is.null(novo) && novo$desligamentos_total > atual) {
    saveRDS(novo, file.path(DIR_CACHE, paste0('caged_ant_', format(d, '%Y%m'), '.rds')))
    dados_caged <- bind_rows(filter(dados_caged, data != d), novo) |> arrange(data)
    message('[CAGED] Mes recuperado: ', format(d, '%m/%Y'),
            '. Remova-o de config/excecoes_dados.csv para que o dado real seja usado.')
  }
}

ainda_truncados <- meses_truncados(dados_caged)
if (length(ainda_truncados) > 0) {
  warning('[AVISO] CAGED: mes(es) com arquivo incompleto: ',
          paste(format(ainda_truncados, '%m/%Y'), collapse = ', '),
          '. Confira se estao em config/excecoes_dados.csv.')
}

series_caged <- bind_rows(
  dados_caged |>
    transmute(data, serie = 'caged_rotatividade_ratio',
              valor = as.numeric(desligamentos_total) / as.numeric(admissoes_total)),
  dados_caged |>
    transmute(data, serie = 'caged_demissao_sjc',
              valor = as.numeric(demissao_sjc))
) |>
  mutate(area = 'trabalho_informalidade', fonte = 'CAGED', codigo_serie = NA_integer_) |>
  select(data, area, fonte, serie, codigo_serie, valor)


# BLOCO 3: Informalidade =======================================================

## Parte 1: Antiga PME ---------------------------------------------------------

# Série encerrada em 2015: basta buscar uma vez
dados_informal_pme <- buscar_com_cache(
  file.path(DIR_CACHE, 'pme_informalidade_sem_ajuste.rds'), dias_validade = Inf, etapa = 'PME', padrao = tibble(),
  buscar = function() repetir(\() get_sidra(
    api = paste0('/t/', SIDRA_INFORMAL_PME, '/n7/all/v/', SIDRA_VAR_INFORMAL_PME, '/p/200301-201510/c12071/all')
  )) |>
  group_by(`Mês (Código)`) |>
  summarise(
    informal = sum(
      Valor[
        !`Posição na ocupação no trabalho principal na semana de referência (Código)` %in%
          c(0, 100058, 100061, 111374)
      ],
      na.rm = TRUE
    ),
    
    total = sum(
      Valor[
        `Posição na ocupação no trabalho principal na semana de referência (Código)` == 0
      ],
      na.rm = TRUE
    ),
    
    taxa_informalidade = 100 * (informal / total)
  ) |>
  ungroup() |>
  mutate(
    data         = as.Date(paste0(substr(`Mês (Código)`,1,4),'-',substr(`Mês (Código)`,5,6),'-01')),
    valor        = as.numeric(taxa_informalidade),
    area         = 'trabalho_informalidade',
    fonte        = 'PME',
    serie        = 'pnad_taxa_informalidade',
    codigo_serie = NA_integer_
  ) |>
  select(data, area, fonte, serie, codigo_serie, valor)
)
if (nrow(dados_informal_pme) > 0) dados_informal_pme <- mutate(dados_informal_pme, valor = valor * FATOR_PME_PNAD)


## Parte 2: PNADc Mensal -------------------------------------------------------

coletar_pnad_mensal <- function(tabela, cod_variavel, serie_nome,
                                dias_validade_cache = as.integer(Sys.getenv('IEPB_DIAS_VALIDADE_CACHE', '25'))) {
  if (tabela == 'VERIFICAR') {
    message('[PENDENTE] PNAD-C Mensal: tabela nao configurada para ', serie_nome)
    return(tibble())
  }
  buscar_com_cache(
    file.path(DIR_CACHE, paste0('pnad_m_', tabela, '_', cod_variavel, '.rds')),
    buscar        = function() repetir(\() sidrar::get_sidra(api = paste0('/t/', tabela, '/n1/all/v/', cod_variavel, '/p/all'))),
    dias_validade = dias_validade_cache,
    etapa         = paste('PNAD-C tabela', tabela),
    padrao        = tibble()
  )
}

agregar_pnad_mensal <- function(dados, serie_nome) {
  if (nrow(dados) == 0) return(tibble())
  
  col_periodo <- names(dados)[
    grepl('trimestre.*c.digo|m.s.*c.digo|per.odo.*c.digo',
          names(dados), ignore.case = TRUE)
  ][1]
  
  if (is.na(col_periodo)) {
    col_periodo <- names(dados)[
      sapply(dados, function(x) any(grepl('^\\d{6}$', as.character(x)), na.rm = TRUE))
    ][1]
  }
  
  if (is.na(col_periodo)) {
    warning('[AVISO] PNAD-C: coluna de periodo nao encontrada para ', serie_nome)
    message('Colunas: ', paste(names(dados), collapse = ', '))
    return(tibble())
  }
  
  dados |>
    filter(!is.na(Valor), !Valor %in% c('...', '-', 'X', 'C')) |>
    mutate(
      periodo_str = as.character(.data[[col_periodo]]),
      ano_fim     = as.integer(substr(periodo_str, 1, 4)),
      mes_fim     = as.integer(substr(periodo_str, 5, 6)),
      mes         = if_else(mes_fim == 1L, 12L,          mes_fim - 1L),
      ano         = if_else(mes_fim == 1L, ano_fim - 1L, ano_fim),
      data        = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
      valor       = as.numeric(gsub(',', '\\.', as.character(Valor)))
    ) |>
    filter(!is.na(data), !is.na(valor),
           data >= as.Date(DATA_INICIO), data <= DATA_FIM) |>
    mutate(
      area         = 'trabalho_informalidade',
      fonte        = 'PNAD-C Mensal',
      serie        = serie_nome,
      codigo_serie = NA_integer_
    ) |>
    select(data, area, fonte, serie, codigo_serie, valor)
}

dados_informalidade <- coletar_pnad_mensal(
  SIDRA_INFORMALIDADE, SIDRA_VAR_INFORMALIDADE, 'pnad_taxa_informalidade'
)

# Desocupados, quem trabalha menos horas do que gostaria e quem desistiu de procurar
dados_subutilizacao <- coletar_pnad_mensal(
  SIDRA_SUBUTILIZACAO, SIDRA_VAR_SUBUTILIZACAO, 'pnad_taxa_subutilizacao'
)

dados_massa_rend <- coletar_pnad_mensal(
  SIDRA_MASSA_REND, SIDRA_VAR_MASSA_REND, 'pnad_massa_rendimento_real'
)

series_pnad <- bind_rows(
  dados_informal_pme,
  agregar_pnad_mensal(dados_informalidade, 'pnad_taxa_informalidade'),
  agregar_pnad_mensal(dados_subutilizacao, 'pnad_taxa_subutilizacao'),
  agregar_pnad_mensal(dados_massa_rend,    'pnad_massa_rendimento_real')
)


# CONSOLIDAÇÃO E GRAVAÇÃO ======================================================

dados_grupo05 <- bind_rows(
  series_mei,
  series_caged,
  series_pnad
)

dir.create(here('data', 'raw'), showWarnings = FALSE, recursive = TRUE)
merge_e_gravar(dados_grupo05, ARQUIVO_SAIDA)

# Confere a série inteira, inclusive meses gravados em execuções anteriores
suspeitos <- read_csv(ARQUIVO_SAIDA, show_col_types = FALSE) |>
  filter(serie == 'caged_demissao_sjc') |>
  meses_caged_suspeitos(excecoes = read_csv(here('config', 'excecoes_dados.csv'), show_col_types = FALSE))
if (length(suspeitos) > 0) {
  warning('[AVISO] CAGED: mes(es) com demissoes baixas demais, talvez de arquivo cortado: ',
          paste(format(suspeitos, '%m/%Y'), collapse = ', '))
}

encerrar_coleta(ARQUIVO_SAIDA)
