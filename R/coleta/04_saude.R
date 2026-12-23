# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                               Grupo 04 - Saúde                               #
#                                                                              #
# ============================================================================ #

# --- Pacotes e Configuração ---------------------------------------------------

library(dplyr)
library(readr)
library(purrr)
library(here)
library(furrr)
library(data.table)

source(here('R', 'comum', 'comum.R'), encoding = 'UTF-8')

DATA_INICIO    <- Sys.getenv('IEPB_DATA_INICIO', unset = '2008-01-01')
DATA_FIM       <- as.Date(format(Sys.Date(), '%Y-%m-%d'))
ARQUIVO_SAIDA  <- here('data', 'raw', 'raw_grupo4_saude.csv')
ANO_INICIO     <- as.integer(format(as.Date(DATA_INICIO), '%Y'))

# Limites de coleta por sistema (anos completos disponíveis)
ANO_FIM_SIH    <- as.integer(format(DATA_FIM - 60,  '%Y'))  # 2 meses de lag
ANO_FIM_SINASC <- as.integer(format(DATA_FIM - 365, '%Y'))  # 12 meses de lag
ANO_FIM_SIM    <- as.integer(format(DATA_FIM - 365, '%Y'))  # 12 meses de lag

# Cache de arquivos brutos processados
DIR_CACHE <- here('data', 'raw', 'input', '04_saude')
dir.create(DIR_CACHE, showWarnings = FALSE, recursive = TRUE)


# --- Identificação de CID-10 --------------------------------------------------

# Desnutrição: E40–E46
cids_desnutricao <- paste0('E', 40:46)

# Causas externas: capítulo XX (V, W, X, Y)
letras_causas_ext <- c('V', 'W', 'X', 'Y')

# Suicídio: X60–X84 e Y870
cids_suicidio <- c(paste0('X', 60:84), 'Y870')

# Álcool: F10 e subcategorias
cids_alcool <- c('F10', paste0('F10', 0:9))

# Causas evitáveis (ICSAP): carregadas de arquivo de referência (Portaria MS nº 221/2008)
ARQUIVO_ICSAP <- here('config', 'icsap_cids.csv')

cids_icsap <- if (file.exists(ARQUIVO_ICSAP)) {
  normalizar_cid(readr::read_csv(ARQUIVO_ICSAP, show_col_types = FALSE)$cid)
} else {
  warning('[AVISO] config/icsap_cids.csv nao encontrado. Indicadores de causas evitaveis retornarao NA.')
  character(0)
}

# Óbitos evitáveis em menores de 1 ano (ICSAP)
cids_obitos_evitaveis <- cids_icsap


# --- Utilitários --------------------------------------------------------------

# Extrai ano e mês de campo de data DATASUS (formato DDMMAAAA ou AAAAMMDD)
extrair_ano_mes <- function(campo_data, formato = 'DDMMAAAA') {
  if (formato == 'DDMMAAAA') {
    list(
      ano = as.integer(substr(campo_data, 5, 8)),
      mes = as.integer(substr(campo_data, 3, 4))
    )
  } else {
    list(
      ano = as.integer(substr(campo_data, 1, 4)),
      mes = as.integer(substr(campo_data, 5, 6))
    )
  }
}

# Monta tibble padrão do IEPB
montar_tibble_saude <- function(ano, mes, serie, n) {
  tibble(
    data       = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
    area       = 'saude',
    fonte      = 'DATASUS',
    serie      = serie,
    codigo_serie = NA_integer_,
    valor      = as.numeric(n)
  )
}


# BLOCO 1: SIH =================================================================

BASE_SIH_MIRROR <- 'https://datasus-ftp-mirror.nyc3.cdn.digitaloceanspaces.com/SIHSUS/200801_/Dados/'
BASE_SIH_FTP    <- 'ftp://ftp.datasus.gov.br/dissemin/publicos/SIHSUS/200801_/Dados/'

UFS <- c('AC','AL','AP','AM','BA','CE','DF','ES','GO','MA','MT','MS','MG','PA',
         'PB','PR','PE','PI','RJ','RN','RS','RO','RR','SC','SP','SE','TO')

plan(multisession, workers = 3)

# Download, filtragem e agregação por UF/mês
baixar_filtrar_sih_uf_mes <- function(uf, ano, mes, cids_desnutricao, cids_icsap, cids_alcool) {
  yy  <- substr(as.character(ano), 3, 4)
  mm  <- sprintf('%02d', as.integer(mes))
  nome_arquivo <- paste0('RD', uf, yy, mm, '.dbc')
  
  arquivo <- tempfile(fileext = '.dbc')
  on.exit(unlink(arquivo), add = TRUE)
  ok <- baixar_com_retry(paste0(BASE_SIH_MIRROR, nome_arquivo), arquivo, tentativas = 2)
  if (!ok) ok <- baixar_com_retry(paste0(BASE_SIH_FTP, nome_arquivo), arquivo, tentativas = 3)
  
  if (!ok) {
    warning('[AVISO] SIH: ', uf, ' ', ano, '/', mm, ' — Falhou (mirror + FTP)')
    return(NULL)
  }
  
  tryCatch(
    {
      cid <- ler_coluna_dbc(arquivo, 'DIAG_PRINC')
      
      tibble(
        uf  = uf, ano = as.integer(ano), mes = as.integer(mes),
        internacoes_desnutricao      = sum(match_cid(cid, cids_desnutricao), na.rm = TRUE),
        internacoes_causas_evitaveis = sum(match_cid(cid, cids_icsap),       na.rm = TRUE),
        internacoes_alcool           = sum(match_cid(cid, cids_alcool),      na.rm = TRUE)
      )
    },
    error = function(e) {
      warning('[AVISO] SIH: ', uf, ' ', ano, '/', mm, ' — ', conditionMessage(e))
      NULL
    }
  )
}

# Último mês que pode estar no SIH (sai entre 2 e 3 meses depois). Se ainda não saiu, ou se
# falta alguma UF, o mês fica de fora sem prejuízo
ULTIMO_MES_SIH <- seq(as.Date(format(DATA_FIM, '%Y-%m-01')), length.out = 2, by = '-2 months')[2]

# Processador por ano. O cache guarda o detalhe por UF/mês, então uma nova execução
# baixa apenas o que faltou; só entram na soma nacional os meses com as 27 UFs.
processar_sih_ano <- function(ano) {
  cache_path <- file.path(DIR_CACHE, paste0('sih_uf_', ano, '.rds'))

  datas <- seq(as.Date(paste0(ano, '-01-01')), by = 'month', length.out = 12)
  meses <- as.integer(format(datas[datas <= ULTIMO_MES_SIH], '%m'))
  if (length(meses) == 0) return(NULL)

  combinacoes <- expand.grid(uf = UFS, mes = meses, stringsAsFactors = FALSE)
  detalhe     <- if (file.exists(cache_path)) readRDS(cache_path) else NULL
  pendentes   <- if (is.null(detalhe)) combinacoes else
    anti_join(combinacoes, detalhe, by = c('uf', 'mes'))

  if (nrow(pendentes) == 0) {
    message('[SIH] Cache completo para ', ano)
  } else {
    message('[SIH] Baixando ', ano, ': ', nrow(pendentes), ' arquivo(s) UF/mes...')

    novos <- furrr::future_pmap(
      list(uf = pendentes$uf, ano = ano, mes = pendentes$mes),
      baixar_filtrar_sih_uf_mes,
      cids_desnutricao = cids_desnutricao,
      cids_icsap       = cids_icsap,
      cids_alcool      = cids_alcool,
      .options = furrr_options(seed = NULL)
    )

    detalhe <- bind_rows(detalhe, compact(novos))
    if (nrow(detalhe) == 0) return(NULL)
    saveRDS(detalhe, cache_path)
  }

  ufs_por_mes <- detalhe |> count(mes, name = 'n_ufs')
  completos   <- ufs_por_mes$mes[ufs_por_mes$n_ufs == length(UFS)]
  incompletos <- setdiff(meses, completos)
  if (length(incompletos) > 0) {
    warning('[AVISO] SIH ', ano, ': mes(es) sem as 27 UFs, fora da soma nacional: ',
            paste(incompletos, collapse = ', '))
  }

  dados <- detalhe |>
    filter(mes %in% completos) |>
    group_by(ano, mes) |>
    summarise(
      internacoes_desnutricao      = sum(internacoes_desnutricao),
      internacoes_causas_evitaveis = sum(internacoes_causas_evitaveis),
      internacoes_alcool           = sum(internacoes_alcool),
      .groups = 'drop'
    ) |>
    rename(ano_ref = ano, mes_ref = mes)

  message('[SIH] ', ano, ' concluido: ', nrow(dados), ' meses agregados')
  dados
}

anos_sih <- if (ANO_INICIO <= ANO_FIM_SIH) seq(ANO_INICIO, ANO_FIM_SIH) else integer(0)
if (length(anos_sih) == 0) {
  message('[SIH] Nada a coletar — ANO_INICIO (', ANO_INICIO,
          ') excede o limite de defasagem disponivel (', ANO_FIM_SIH, ')')
}
dados_sih <- map(anos_sih, processar_sih_ano) |>
  compact() |>
  bind_rows()

plan(sequential)

series_sih <- if (nrow(dados_sih) == 0) {
  tibble(
    data = as.Date(character()), area = character(), fonte = character(),
    serie = character(), codigo_serie = integer(), valor = numeric()
  )
} else {
  bind_rows(
    dados_sih |> transmute(ano = ano_ref, mes = mes_ref,
                           serie = 'internacoes_desnutricao',
                           n = internacoes_desnutricao),
    dados_sih |> transmute(ano = ano_ref, mes = mes_ref,
                           serie = 'internacoes_causas_evitaveis',
                           n = internacoes_causas_evitaveis),
    dados_sih |> transmute(ano = ano_ref, mes = mes_ref,
                           serie = 'internacoes_alcool',
                           n = internacoes_alcool)
  ) |>
    filter(ano >= ANO_INICIO) |>
    mutate(data = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-'))) |>
    mutate(area = 'saude', fonte = 'DATASUS', codigo_serie = NA_integer_, valor = as.numeric(n)) |>
    select(data, area, fonte, serie, codigo_serie, valor)
}


# BASES ANUAIS (SINASC E SIM) ==================================================

# Base anual do DATASUS, com cache. Se a nova busca falhar, vale o cache que existir
obter_base_anual <- function(sistema, ano, nome_arquivo, enderecos, ultimo) {
  cache_path <- file.path(DIR_CACHE, paste0(tolower(sistema), '_', ano, '.rds'))
  if (!cache_a_revisar(cache_path, ano, ultimo)) {
    message('[', sistema, '] Cache encontrado para ', ano)
    return(readRDS(cache_path))
  }

  message('[', sistema, '] Baixando ', ano, '...')
  arquivo <- tempfile(fileext = '.dbc')
  on.exit(unlink(arquivo), add = TRUE)
  ok <- FALSE
  for (base in enderecos) {
    if (!ok) ok <- baixar_com_retry(paste0(base, nome_arquivo), arquivo, tentativas = 2)
  }
  raw <- if (ok) tentar(read.dbc::read.dbc(arquivo), paste(sistema, ano, 'erro ao ler DBC'))

  if (!is.null(raw)) {
    saveRDS(raw, cache_path)
    return(raw)
  }
  if (file.exists(cache_path)) {
    message('[', sistema, '] ', ano, ': nova busca falhou, usando o cache anterior')
    return(readRDS(cache_path))
  }
  warning('[AVISO] ', sistema, ' indisponivel para ', ano)
  NULL
}


# BLOCO 2: SINASC ==============================================================

BASE_SINASC_MIRROR <- 'https://datasus-ftp-mirror.nyc3.cdn.digitaloceanspaces.com/SINASC/1996_/Dados/DNRES/'
BASE_SINASC_FTP    <- 'ftp://ftp.datasus.gov.br/dissemin/publicos/SINASC/1996_/Dados/DNRES/'

processar_sinasc_ano <- function(ano) {
  raw <- obter_base_anual('SINASC', ano, paste0('DNBR', ano, '.dbc'),
                          c(BASE_SINASC_MIRROR, BASE_SINASC_FTP), ANO_FIM_SINASC)
  if (is.null(raw)) return(NULL)

  datas <- extrair_ano_mes(as.character(raw$DTNASC), formato = 'DDMMAAAA')
  
  raw |>
    mutate(
      ano_ref   = datas$ano,
      mes_ref   = datas$mes,
      idade_mae = as.integer(as.character(IDADEMAE))
    ) |>
    filter(!is.na(ano_ref), !is.na(idade_mae)) |>
    group_by(ano_ref, mes_ref) |>
    summarise(
      nascimentos_maes_adolescentes = sum(idade_mae >= 10L & idade_mae <= 18L, na.rm = TRUE),
      .groups = 'drop'
    )
}

# Também busca anos anteriores a ANO_INICIO que ainda faltem (ver anos_base_anual)
anos_sinasc <- anos_base_anual(\(a) file.path(DIR_CACHE, paste0('sinasc_', a, '.rds')),
                               ANO_INICIO, 2008L, ANO_FIM_SINASC,
                               completos = anos_completos(ARQUIVO_SAIDA, 'nascimentos_maes_adolescentes'))
dados_sinasc <- map(anos_sinasc, processar_sinasc_ano) |> 
  compact() |>
  bind_rows()

series_sinasc <- if (nrow(dados_sinasc) == 0) {
  tibble(
    data = as.Date(character()), area = character(), fonte = character(),
    serie = character(), codigo_serie = integer(), valor = numeric()
  )
} else {
  dados_sinasc |>
    mutate(
      data         = as.Date(paste(ano_ref, sprintf('%02d', mes_ref), '01', sep = '-')),
      area         = 'saude',
      fonte        = 'DATASUS',
      serie        = 'nascimentos_maes_adolescentes',
      codigo_serie = NA_integer_,
      valor        = as.numeric(nascimentos_maes_adolescentes)
    ) |>
    select(data, area, fonte, serie, codigo_serie, valor)
}


# BLOCO 3: SIM =================================================================

BASE_SIM_MIRROR <- 'https://datasus-ftp-mirror.nyc3.cdn.digitaloceanspaces.com/SIM/CID10/DORES/'
BASE_SIM_FTP    <- 'ftp://ftp.datasus.gov.br/dissemin/publicos/SIM/CID10/DORES/'

processar_sim_ano <- function(ano) {
  raw <- obter_base_anual('SIM', ano, paste0('DOBR', ano, '.dbc'),
                          c(BASE_SIM_MIRROR, BASE_SIM_FTP), ANO_FIM_SIM)
  if (is.null(raw)) return(NULL)

  datas <- extrair_ano_mes(as.character(raw$DTOBITO), formato = 'DDMMAAAA')   # DTOBITO : data do óbito (DDMMAAAA)
  
  raw |>
    mutate(
      ano_ref   = datas$ano,
      mes_ref   = datas$mes,
      cid       = as.character(CAUSABAS),               # CAUSABAS: causa básica CID-10
      menor1ano = eh_menor_1_ano(as.character(IDADE))   # IDADE   : DATASUS (0XX=minutos, 1XX=horas, 2XX=dias, 3XX=meses, 4XX=anos)
    ) |>
    filter(!is.na(cid), !is.na(ano_ref)) |>
    group_by(ano_ref, mes_ref) |>
    summarise(
      obitos_causas_externas         = sum(substr(cid, 1, 1) %in% letras_causas_ext,          na.rm = TRUE),
      suicidio                       = sum(match_cid(cid, cids_suicidio),                     na.rm = TRUE),
      mortalidade_infantil_evitaveis = sum(menor1ano & match_cid(cid, cids_obitos_evitaveis), na.rm = TRUE),
      .groups = 'drop'
    )
}

anos_sim <- anos_base_anual(\(a) file.path(DIR_CACHE, paste0('sim_', a, '.rds')),
                            ANO_INICIO, 2008L, ANO_FIM_SIM,
                            completos = anos_completos(ARQUIVO_SAIDA, 'suicidio'))
dados_sim <- map(anos_sim, processar_sim_ano) |> 
  compact() |>
  bind_rows()

series_sim <- if (nrow(dados_sim) == 0) {
  tibble(
    data = as.Date(character()), area = character(), fonte = character(),
    serie = character(), codigo_serie = integer(), valor = numeric()
  )
} else {
  bind_rows(
    dados_sim |> transmute(ano = ano_ref, mes = mes_ref,
                           serie = 'obitos_causas_externas',
                           n = obitos_causas_externas),
    dados_sim |> transmute(ano = ano_ref, mes = mes_ref,
                           serie = 'suicidio',
                           n = suicidio),
    dados_sim |> transmute(ano = ano_ref, mes = mes_ref,
                           serie = 'mortalidade_infantil_evitaveis',
                           n = mortalidade_infantil_evitaveis)
  ) |>
    mutate(
      data         = as.Date(paste(ano, sprintf('%02d', mes), '01', sep = '-')),
      area         = 'saude',
      fonte        = 'DATASUS',
      codigo_serie = NA_integer_,
      valor        = as.numeric(n)
    ) |>
    select(data, area, fonte, serie, codigo_serie, valor)
}


# CONSOLIDAÇÃO E GRAVAÇÃO ======================================================

dados_grupo04 <- bind_rows(
  series_sih,
  series_sinasc,
  series_sim
)

dir.create(here('data', 'raw'), showWarnings = FALSE, recursive = TRUE)
merge_e_gravar(dados_grupo04, ARQUIVO_SAIDA)
encerrar_coleta(ARQUIVO_SAIDA)
