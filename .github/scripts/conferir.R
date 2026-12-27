# Compara o resultado novo com o publicado e escreve o texto do pull request.
# Uso: Rscript .github/scripts/conferir.R <pasta com os dados publicados> <arquivo de saída>
# Termina com erro se houver bloqueio, e aí o fluxo não abre o pull request.

suppressPackageStartupMessages({
  library(here)
  library(dplyr)
  library(readr)
})
source(here('R', 'comum', 'comum.R'),       encoding = 'UTF-8')
source(here('R', 'comum', 'conferencia.R'), encoding = 'UTF-8')

args     <- commandArgs(trailingOnly = TRUE)
anterior <- args[1]
saida    <- args[2]

ler_brutos <- function(pasta) {
  arquivos <- list.files(pasta, pattern = '^raw_.*[.]csv$', full.names = TRUE)
  bind_rows(lapply(arquivos, function(f) read_csv(f, show_col_types = FALSE)[, COLUNAS_RAW]))
}

pasta_log <- tail(sort(list.dirs(here('logs'), recursive = FALSE)), 1)
final     <- read_csv(here('data', 'processed', 'iepb_final.csv'), show_col_types = FALSE)

resultado <- conferir_publicacao(
  final_ant  = read_csv(file.path(anterior, 'processed', 'iepb_final.csv'), show_col_types = FALSE),
  final_novo = final,
  bruto_ant  = ler_brutos(file.path(anterior, 'raw')),
  bruto_novo = ler_brutos(here('data', 'raw')),
  etapas     = read_csv(file.path(pasta_log, 'etapas.csv'), show_col_types = FALSE),
  excecoes   = read_csv(here('config', 'excecoes_dados.csv'), show_col_types = FALSE)
)

texto <- c(conferencia_md(resultado), readLines(file.path(pasta_log, 'relatorio.md'), encoding = 'UTF-8'))
writeLines(enc2utf8(texto), saida, useBytes = TRUE)
writeLines(paste0('Dados até ', format(max(final$data), '%m/%Y')), paste0(saida, '.titulo'), useBytes = TRUE)
cat(texto, sep = '\n')

if (!resultado$aprovado) quit(save = 'no', status = 1)