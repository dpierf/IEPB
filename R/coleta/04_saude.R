# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                               Grupo 04 - Saúde                               #
#                                                                              #
# ============================================================================ #

# --- Pacotes e Configuração ---------------------------------------------------

library(remotes)
remotes::install_github('rfsaldanha/microdatasus')
library(microdatasus)

library(dplyr)
library(readr)
library(purrr)
library(here)
library(furrr)
library(data.table)

DATA_INICIO    <- Sys.getenv('IEPB_DATA_INICIO', unset = '2008-01-01')
DATA_FIM       <- as.Date(format(Sys.Date(), '%Y-%m-%d'))
ARQUIVO_SAIDA  <- here('data', 'raw', 'raw_grupo4_saude.csv')
ANO_INICIO     <- as.integer(format(as.Date(DATA_INICIO), '%Y'))

# Limites de coleta por sistema (anos completos disponíveis)
ANO_FIM_SIH    <- as.integer(format(DATA_FIM - 90,  '%Y'))  # 3 meses de lag
ANO_FIM_SINASC <- as.integer(format(DATA_FIM - 365, '%Y'))  # 12 meses de lag
ANO_FIM_SIM    <- as.integer(format(DATA_FIM - 365, '%Y'))  # 12 meses de lag

# Cache de arquivos brutos processados
DIR_CACHE <- here('data', 'raw', 'input', '04_saude')
dir.create(DIR_CACHE, showWarnings = FALSE, recursive = TRUE)

# Faz merge com o CSV existente por chave (data, area, serie), substituindo
# apenas o período reprocessado — preserva o histórico fora desse período.
merge_e_gravar <- function(dados_novos, arquivo_saida) {
  if (!file.exists(arquivo_saida)) {
    write_csv(dados_novos, arquivo_saida)
    message('[GRAVACAO] Arquivo novo criado: ', nrow(dados_novos), ' linhas')
    return(invisible(dados_novos))
  }
  
  dados_antigos <- read_csv(arquivo_saida, show_col_types = FALSE)
  
  chave_nova <- dados_novos |> distinct(data, area, serie)
  
  dados_antigos_filtrados <- dados_antigos |>
    anti_join(chave_nova, by = c('data', 'area', 'serie'))
  
  dados_final <- bind_rows(dados_antigos_filtrados, dados_novos) |>
    arrange(area, serie, data)
  
  write_csv(dados_final, arquivo_saida)
  message(
    '[GRAVACAO] Merge concluido: ', nrow(dados_antigos_filtrados), ' linhas preservadas + ',
    nrow(dados_novos), ' linhas novas/atualizadas = ', nrow(dados_final), ' linhas totais'
  )
  invisible(dados_final)
}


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
  readr::read_csv(ARQUIVO_ICSAP, show_col_types = FALSE)$cid
} else {
  warning('[AVISO] config/icsap_cids.csv nao encontrado. Indicadores de causas evitaveis retornarao NA.')
  character(0)
}

# Óbitos evitáveis em menores de 1 ano (ICSAP)
cids_obitos_evitaveis <- cids_icsap

# Verifica se CID começa com algum dos prefixos fornecidos
match_cid <- function(cid_col, prefixos) {
  if (length(prefixos) == 0) return(rep(FALSE, length(cid_col)))
  Reduce(`|`, lapply(prefixos, function(p) substr(cid_col, 1, nchar(p)) == p))
}


# --- Utilitários --------------------------------------------------------------

# Identifica óbito em menor de 1 ano pelo código IDADE do SIM
eh_menor_1_ano <- function(idade) {
  idade <- as.integer(as.character(idade))
  primeiro <- as.integer(substr(as.character(idade), 1, 1))
  (primeiro %in% c(1L, 2L, 3L)) | (primeiro == 4L & idade == 4000L)
}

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

# Download com retry e backoff progressivo
baixar_com_retry <- function(url, destino, tentativas = 3, pausa = 10) {
  for (i in seq_len(tentativas)) {
    ok <- tryCatch(
      {
        withCallingHandlers(
          download.file(url, destfile = destino, mode = 'wb',
                        quiet = TRUE, timeout = 120),
          warning = function(w) invokeRestart('muffleWarning')
        )
        file.size(destino) > 0
      },
      error = function(e) FALSE
    )
    if (isTRUE(ok)) return(TRUE)
    Sys.sleep(pausa * i)
  }
  FALSE
}

# Download, filtragem e agregação por UF/mês
baixar_filtrar_sih_uf_mes <- function(uf, ano, mes, cids_desnutricao, cids_icsap, cids_alcool) {
  yy  <- substr(as.character(ano), 3, 4)
  mm  <- sprintf('%02d', as.integer(mes))
  nome_arquivo <- paste0('RD', uf, yy, mm, '.dbc')
  
  arquivo <- tempfile(fileext = '.dbc')
  ok <- baixar_com_retry(paste0(BASE_SIH_MIRROR, nome_arquivo), arquivo, tentativas = 2)
  if (!ok) ok <- baixar_com_retry(paste0(BASE_SIH_FTP, nome_arquivo), arquivo, tentativas = 3)
  
  if (!ok) {
    warning('[AVISO] SIH: ', uf, ' ', ano, '/', mm, ' — Falhou (mirror + FTP)')
    return(NULL)
  }
  
  tryCatch(
    {
      raw <- read.dbc::read.dbc(arquivo)
      cid <- as.character(as.character(raw$DIAG_PRINC))
      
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

# Processador por ano com cache
processar_sih_ano <- function(ano) {
  cache_path <- file.path(DIR_CACHE, paste0('sih_', ano, '.rds'))
  ano_atual  <- as.integer(format(Sys.Date(), '%Y'))
  
  if (ano < ano_atual && file.exists(cache_path)) {
    message('[SIH] Cache encontrado para ', ano)
    return(readRDS(cache_path))
  }
  
  # para o ano corrente, só tenta meses que já podem estar no FTP
  mes_max <- if (ano == ano_atual) {
    max(1L, as.integer(format(Sys.Date(), '%m')) - 3L)  # lag SIH ~3 meses
  } else {
    12L
  }
  
  message('[SIH] Baixando ', ano, ' — meses 1 a ', mes_max,
          ', ', length(UFS) * mes_max, ' arquivos...')
  
  combinacoes <- expand.grid(
    uf  = UFS,
    mes = seq_len(mes_max),
    stringsAsFactors = FALSE
  )
  
  resultados <- furrr::future_pmap(
    list(uf = combinacoes$uf, ano = ano, mes = combinacoes$mes),
    baixar_filtrar_sih_uf_mes,
    cids_desnutricao = cids_desnutricao,
    cids_icsap       = cids_icsap,
    cids_alcool      = cids_alcool,
    .options = furrr_options(seed = NULL)
  )
  
  dados <- bind_rows(compact(resultados)) |>
    group_by(ano, mes) |>
    summarise(
      internacoes_desnutricao      = sum(internacoes_desnutricao,      na.rm = TRUE),
      internacoes_causas_evitaveis = sum(internacoes_causas_evitaveis, na.rm = TRUE),
      internacoes_alcool           = sum(internacoes_alcool,           na.rm = TRUE),
      .groups = 'drop'
    ) |>
    rename(ano_ref = ano, mes_ref = mes)
  
  if (ano < ano_atual) saveRDS(dados, cache_path)
  message('[SIH] ', ano, ' concluido — ', nrow(dados), ' meses agregados')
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


# BLOCO 2: SINASC ==============================================================

BASE_SINASC_MIRROR <- 'https://datasus-ftp-mirror.nyc3.cdn.digitaloceanspaces.com/SINASC/1996_/Dados/DNRES/'
BASE_SINASC_FTP    <- 'ftp://ftp.datasus.gov.br/dissemin/publicos/SINASC/1996_/Dados/DNRES/'

processar_sinasc_ano <- function(ano) {
  cache_path <- file.path(DIR_CACHE, paste0('sinasc_', ano, '.rds'))
  
  if (file.exists(cache_path)) {
    message('[SINASC] Cache encontrado para ', ano)
    raw <- readRDS(cache_path)
  } else {
    message('[SINASC] Baixando ', ano, '...')
    nome_arquivo <- paste0('DNBR', ano, '.dbc')
    arquivo      <- tempfile(fileext = '.dbc')
    
    ok <- baixar_com_retry(
      paste0(BASE_SINASC_MIRROR, nome_arquivo),
      arquivo,
      tentativas = 2
    )
    if (!ok) {
      ok <- baixar_com_retry(
        paste0(BASE_SINASC_FTP, nome_arquivo),
        arquivo,
        tentativas = 3
      )
    }
    if (!ok) {
      warning('[AVISO] SINASC falhou para ', ano, ' — Falhou (mirror + FTP)')
      return(NULL)
    }
    
    raw <- tryCatch(
      read.dbc::read.dbc(arquivo),
      error = function(e) {
        warning('[AVISO] SINASC ', ano, ' — erro ao ler DBC: ', conditionMessage(e))
        NULL
      }
    )
    if (is.null(raw)) return(NULL)
    
    saveRDS(raw, cache_path)
  }
  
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

anos_sinasc  <- if (ANO_INICIO <= ANO_FIM_SINASC) seq(ANO_INICIO, ANO_FIM_SINASC) else integer(0)
if (length(anos_sinasc) == 0) {
  message('[SINASC] Nada a coletar — ANO_INICIO (', ANO_INICIO,
          ') excede o limite de defasagem disponivel (', ANO_FIM_SINASC, ')')
}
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
  cache_path <- file.path(DIR_CACHE, paste0('sim_', ano, '.rds'))
  
  if (file.exists(cache_path)) {
    message('[SIM] Cache encontrado para ', ano)
    raw <- readRDS(cache_path)
  } else {
    message('[SIM] Baixando ', ano, '...')
    nome_arquivo <- paste0('DOBR', ano, '.dbc')
    arquivo      <- tempfile(fileext = '.dbc')
    
    ok <- baixar_com_retry(
      paste0(BASE_SIM_MIRROR, nome_arquivo),
      arquivo,
      tentativas = 2
    )
    if (!ok) {
      ok <- baixar_com_retry(
        paste0(BASE_SIM_FTP, nome_arquivo),
        arquivo,
        tentativas = 3
      )
    }
    if (!ok) {
      warning('[AVISO] SIM falhou para ', ano, ' — Falhou (mirror + FTP)')
      return(NULL)
    }
    
    raw <- tryCatch(
      read.dbc::read.dbc(arquivo),
      error = function(e) {
        warning('[AVISO] SIM ', ano, ' — erro ao ler DBC: ', conditionMessage(e))
        NULL
      }
    )
    if (is.null(raw)) return(NULL)
    
    saveRDS(raw, cache_path)
  }
  
  datas <- extrair_ano_mes(as.character(raw$DTOBITO), formato = 'DDMMAAAA')   # DTOBITO : data do óbito (DDMMAAAA)
  
  raw |>
    mutate(
      ano_ref   = datas$ano,
      mes_ref   = datas$mes,
      cid       = as.character(CAUSABAS),               # CAUSABAS: causa básica CID-10
      menor1ano = eh_menor_1_ano(as.character(IDADE))   # IDADE   : DATASUS (1XXX=horas, 2XXX=dias, 3XXX=meses, 4XXX=anos)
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

anos_sim  <- if (ANO_INICIO <= ANO_FIM_SIM) seq(ANO_INICIO, ANO_FIM_SIM) else integer(0)
if (length(anos_sim) == 0) {
  message('[SIM] Nada a coletar — ANO_INICIO (', ANO_INICIO,
          ') excede o limite de defasagem disponivel (', ANO_FIM_SIM, ')')
}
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
