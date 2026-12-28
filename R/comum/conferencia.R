# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#            Conferência automática antes de propor uma publicação             #
#                                                                              #
# ============================================================================ #

# Usada pela rotina mensal do GitHub (.github/scripts/conferir.R). Compara os resultados
# novos com os publicados. Qualquer BLOQUEIO impede a abertura do pull request; os AVISOS
# aparecem nele para quem for aprovar. Depende de R/comum/comum.R.

LIMITES <- list(
  revisao       = 0.5,   # maior mudança aceita em um mês já consolidado
  meses_livres  = 3L,    # últimos meses publicados, que podem mudar mais (eram preliminares)
  faixas_pct    = 10,    # % de meses que podem mudar de faixa
  indice_maximo = 5,     # |índice| acima disso é tratado como erro
  mudanca_bruta = 0.05,  # mudança relativa em dado bruto já publicado que gera aviso
  salto_bruto   = 5      # valor novo tantas vezes maior ou menor que a mediana recente gera aviso
)

# final_*: iepb_final.csv publicado e novo | bruto_*: séries (data, serie, valor) | etapas: script, status
# excecoes: config/excecoes_dados.csv, para não repetir avisos sobre meses já tratados
conferir_publicacao <- function(final_ant, final_novo, bruto_ant, bruto_novo, etapas, limites = LIMITES, excecoes = NULL) {
  bloqueios <- character()
  avisos    <- character()
  bloquear  <- function(...) bloqueios <<- c(bloqueios, paste0(...))
  avisar    <- function(...) avisos    <<- c(avisos,    paste0(...))

  # Etapas
  if (any(etapas$status == 'FALHA')) {
    bloquear('Script com falha: ', paste(etapas$script[etapas$status == 'FALHA'], collapse = ', '))
  }
  if (any(etapas$status == 'PARCIAL')) {
    avisar('Coleta parcial em ', paste(etapas$script[etapas$status == 'PARCIAL'], collapse = ', '),
           ' (ver "Séries em atraso" no relatório)')
  }

  mantido <- etapas$script[etapas$status == 'MANTIDO']
  nomes   <- c('18_contrastes.R' = 'Página Contrastes', '19_contribuicao.R' = 'Contribuição das regiões', '20_catalogo.R' = 'Catálogo das séries')
  for (s in intersect(mantido, names(nomes))) {
    avisar(nomes[[s]], ': mantida a edição anterior, porque ', s, ' não terminou bem. Os índices nacional e regional não foram afetados')
  }
  if (length(setdiff(mantido, names(nomes))) > 0) {
    avisar('Índice regional, contrastes e contribuição não atualizados: mantida a edição anterior, porque ', setdiff(mantido, names(nomes))[1],
           ' não terminou bem. O nacional não foi afetado')
  }

  # Nada do que já existia pode sumir
  sumidos <- setdiff(as.character(final_ant$data), as.character(final_novo$data))
  if (length(sumidos) > 0) bloquear('Meses que sumiram do índice: ', paste(sumidos, collapse = ', '))

  perdidos <- anti_join(filter(bruto_ant, !is.na(valor)), filter(bruto_novo, !is.na(valor)), by = c('serie', 'data'))
  if (nrow(perdidos) > 0) {
    bloquear('Dados brutos que sumiram: ', paste(utils::head(unique(perdidos$serie), 5), collapse = ', '),
             ' (', nrow(perdidos), ' valores)')
  }

  # Revisão de meses já publicados
  j <- inner_join(final_ant, final_novo, by = 'data', suffix = c('_a', '_n')) |> arrange(data)
  if (nrow(j) > 0) {
    revisao     <- pmax(abs(j$iepb_peso_arb_n - j$iepb_peso_arb_a), abs(j$iepb_peso_arb_zm_n - j$iepb_peso_arb_zm_a))
    consolidado <- seq_len(nrow(j)) <= nrow(j) - limites$meses_livres
    pior        <- which.max(ifelse(consolidado, revisao, -1))
    if (revisao[pior] > limites$revisao) {
      bloquear('Revisão grande demais em mês consolidado: ', format(j$data[pior], '%m/%Y'), ' mudou ', round(revisao[pior], 2))
    }
    faixas <- 100 * mean(j$iepb_faixa_a != j$iepb_faixa_n)
    if (faixas > limites$faixas_pct) bloquear(round(faixas), '% dos meses mudaram de faixa no índice histórico')
  }

  # Valores impossíveis
  ultimo <- utils::tail(arrange(final_novo, data), 1)
  z      <- c(ultimo$iepb_peso_arb, ultimo$iepb_peso_arb_zm)
  if (anyNA(z) || any(abs(z) > limites$indice_maximo)) bloquear('Índice fora do plausível no último mês: ', paste(round(z, 2), collapse = ' e '))

  # Valores antigos que mudaram: a fonte revisou ou a consulta passou a trazer outra coisa
  mudou <- inner_join(bruto_ant, bruto_novo, by = c('serie', 'data'), suffix = c('_a', '_n')) |>
    filter(abs(valor_n - valor_a) > limites$mudanca_bruta * pmax(abs(valor_a), 1e-9)) |>
    count(serie)
  if (nrow(mudou) > 0) {
    avisar('Valores já publicados que mudaram mais de ', 100 * limites$mudanca_bruta, '%: ',
           paste0(mudou$serie, ' (', mudou$n, if_else(mudou$n == 1, ' mês', ' meses'), ')', collapse = ', '))
  }
  
  # Saltos nos dados brutos novos (só séries positivas: nas demais a razão não faz sentido)
  novos <- anti_join(bruto_novo, bruto_ant, by = c('serie', 'data'))
  for (s in unique(novos$serie)) {
    recentes <- bruto_ant |> filter(serie == s) |> arrange(data) |> pull(valor) |> utils::tail(24)
    if (length(recentes) < 12 || min(recentes, na.rm = TRUE) <= 0) next
    razao    <- novos$valor[novos$serie == s] / stats::median(recentes, na.rm = TRUE)
    estranho <- razao > limites$salto_bruto | razao < 1 / limites$salto_bruto
    if (any(estranho, na.rm = TRUE)) {
      avisar('Valor incomum em ', s, ': ', paste(format(novos$data[novos$serie == s][which(estranho)], '%m/%Y'), collapse = ', '))
    }
  }

  # Meses do CAGED que parecem vir de arquivo cortado, novos ou antigos
  suspeitos <- meses_caged_suspeitos(filter(bruto_novo, serie == 'caged_demissao_sjc'), excecoes = excecoes)
  if (length(suspeitos) > 0) {
    avisar('CAGED com demissões baixas demais, talvez de arquivo cortado: ', paste(format(suspeitos, '%m/%Y'), collapse = ', '))
  }

  if (nrow(anti_join(final_novo, final_ant, by = 'data')) == 0) avisar('Nenhum mês novo no índice nesta execução')

  list(aprovado = length(bloqueios) == 0, bloqueios = bloqueios, avisos = avisos)
}

conferencia_md <- function(resultado) {
  itens <- function(x) if (length(x) > 0) paste('-', x) else '- Nenhum'
  c(if (resultado$aprovado) '## Conferência automática: aprovada' else '## Conferência automática: BLOQUEADA', '',
    '**Bloqueios**', itens(resultado$bloqueios), '', '**Avisos**', itens(resultado$avisos), '')
}
