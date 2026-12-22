# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                 Edições publicadas e relatório de cada execução              #
#                                                                              #
# ============================================================================ #

# Depende de R/comum/comum.R.

# O índice histórico é repadronizado a cada mês novo, então valores passados mudam.
# Cada edição diferente da anterior fica guardada em data/edicoes/, e as duas são comparadas.
guardar_edicao <- function(arquivo_final, dir_edicoes, momento = Sys.time()) {
  dir.create(dir_edicoes, showWarnings = FALSE, recursive = TRUE)
  atual     <- readr::read_csv(arquivo_final, show_col_types = FALSE)
  anteriores <- sort(list.files(dir_edicoes, pattern = '^iepb_final_.*\\.csv$', full.names = TRUE))

  comparacao <- NULL
  if (length(anteriores) > 0) {
    arquivo_ant <- tail(anteriores, 1)
    anterior    <- readr::read_csv(arquivo_ant, show_col_types = FALSE)
    comparacao  <- comparar_edicoes(anterior, atual)
    comparacao$arquivo <- basename(arquivo_ant)
    if (!comparacao$mudou) return(comparacao)
  }

  file.copy(arquivo_final, file.path(dir_edicoes, paste0('iepb_final_', format(momento, '%Y-%m-%d_%H%M%S'), '.csv')))
  comparacao
}

comparar_edicoes <- function(anterior, atual) {
  j <- inner_join(
    anterior |> select(data, z_ant = iepb_peso_arb, zm_ant = iepb_peso_arb_zm, faixa_ant = iepb_faixa, faixa_zm_ant = iepb_faixa_zm),
    atual    |> select(data, z = iepb_peso_arb, zm = iepb_peso_arb_zm, faixa = iepb_faixa, faixa_zm = iepb_faixa_zm),
    by = 'data'
  )
  dif <- pmax(abs(j$z - j$z_ant), abs(j$zm - j$zm_ant), na.rm = TRUE)
  list(
    mudou        = nrow(anterior) != nrow(atual) || nrow(j) != nrow(atual) || any(dif > 1e-9),
    meses_comuns = nrow(j),
    meses_novos  = setdiff(as.character(atual$data), as.character(anterior$data)),
    maior_dif    = if (nrow(j) > 0) max(dif) else NA_real_,
    faixas       = sum(j$faixa != j$faixa_ant, na.rm = TRUE),
    faixas_zm    = sum(j$faixa_zm != j$faixa_zm_ant, na.rm = TRUE)
  )
}

tabela_md <- function(df) {
  if (nrow(df) == 0) return('_Nenhum._')
  c(paste0('| ', paste(names(df), collapse = ' | '), ' |'),
    paste0('|', strrep('---|', ncol(df))),
    apply(format(as.data.frame(df), trim = TRUE), 1, function(l) paste0('| ', paste(l, collapse = ' | '), ' |')))
}

escrever_relatorio <- function(caminho, etapas, comparacao, catalogos, dir_raw, arquivo_final, inicio) {
  indicadores <- carregar_indicadores()
  brutos <- bind_rows(lapply(unique(indicadores$arquivo), function(a) {
    readr::read_csv(file.path(dir_raw, a), show_col_types = FALSE)[, COLUNAS_RAW]
  }))
  atrasadas <- series_atrasadas(brutos, indicadores)
  final     <- readr::read_csv(arquivo_final, show_col_types = FALSE)
  ultimo    <- tail(final, 1)
  num       <- function(x) formatC(x, format = 'f', digits = 2, decimal.mark = ',')

  linhas <- c(
    paste('# IEPB: execução de', format(inicio, '%d/%m/%Y %H:%M')),
    '',
    '## Resultado', '',
    paste0('- Último mês: **', format(ultimo$data, '%m/%Y'), '** (', nrow(final), ' meses no índice)'),
    paste0('- Histórico: ', num(ultimo$iepb_peso_arb), ' (', ultimo$iepb_faixa, ')'),
    paste0('- Janela móvel: ', num(ultimo$iepb_peso_arb_zm), ' (', ultimo$iepb_faixa_zm, ')'),
    paste0('- Indicadores estimados no último mês: ', num(ultimo$pct_estimado), '%'),
    '',
    '## Mudança em relação à edição anterior', '',
    if (is.null(comparacao)) '_Primeira edição guardada._' else if (!comparacao$mudou) {
      paste0('_Sem mudança em relação a `', comparacao$arquivo, '`._')
    } else c(
      paste0('- Comparada com `', comparacao$arquivo, '`'),
      paste0('- Meses novos: ', if (length(comparacao$meses_novos)) paste(comparacao$meses_novos, collapse = ', ') else 'nenhum'),
      paste0('- Maior revisão em um mês já publicado: ', num(comparacao$maior_dif)),
      paste0('- Meses que mudaram de faixa: ', comparacao$faixas, ' (histórico) e ', comparacao$faixas_zm,
             ' (janela móvel), de ', comparacao$meses_comuns)
    ),
    '',
    '## Etapas', '', tabela_md(etapas), '',
    '## Séries em atraso', '',
    'Último dado mais antigo do que a defasagem normal da fonte (`atraso_max_meses` em `config/indicadores.csv`).', '',
    tabela_md(atrasadas |> transmute(serie, fonte, ultimo_mes = as.character(ultimo_mes), atraso_meses, atraso_max_meses)),
    '',
    '## Catálogos de links', '',
    if (is.null(catalogos)) '_Não consultados nesta execução._' else unlist(lapply(catalogos, function(k) c(
      paste0('- **', k$nome, '**: ', if (k$fonte_ok) 'fonte consultada' else 'FONTE INDISPONÍVEL (usado o catálogo salvo)',
             '; ', nrow(k$novos), ' novo(s), ', nrow(k$alterados), ' alterado(s)'),
      if (length(k$faltam) > 0) paste0('  - Sem link: ', paste(k$faltam, collapse = ', ')),
      if (nrow(k$repetidos) > 0) paste0('  - Mesmo link em meses diferentes: ',
                                        paste0(k$repetidos$mes, '/', k$repetidos$ano, collapse = ', '))
    )))
  )
  writeLines(enc2utf8(linhas), caminho, useBytes = TRUE)
  invisible(caminho)
}
