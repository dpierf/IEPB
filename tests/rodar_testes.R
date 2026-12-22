# ============================================================================ #
# IEPB: testes automáticos (não acessam a internet nem alteram os dados)       #
#                                                                              #
# Para rodar, com o projeto aberto:  source('tests/rodar_testes.R')            #
# ============================================================================ #

suppressPackageStartupMessages({
  library(here)
  library(dplyr)
  library(purrr)
  library(readr)
})

local({
  ambiente <- new.env(parent = environment())
  source(here('R', 'orquestrador', '00_orquestrador.R'), local = ambiente, encoding = 'UTF-8')

  falhas <- 0L
  total  <- 0L
  testar <- function(descricao, expr) {
    ok <- tryCatch(isTRUE(expr), error = function(e) { message('    erro: ', conditionMessage(e)); FALSE })
    total  <<- total + 1L
    falhas <<- falhas + !ok
    cat(if (ok) '  ok     ' else '  FALHOU ', descricao, '\n', sep = '')
  }
  da_erro <- function(expr, padrao) {
    msg <- tryCatch({ force(expr); '' }, error = conditionMessage)
    grepl(padrao, msg)
  }
  quieto <- function(expr) suppressWarnings(suppressMessages(expr))
  meses  <- function(inicio, n) seq(as.Date(inicio), by = 'month', length.out = n)

  pasta <- tempfile('iepb_testes_')
  dir.create(pasta)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)

  with(ambiente, {

    cat('\nCadastro\n')
    ind <- carregar_indicadores()
    ar  <- carregar_areas()
    testar('indicadores e areas sao validos', nrow(ind) > 0 && abs(sum(ar$peso) - 1) < 1e-9)
    testar('peso que nao soma 1 interrompe', {
      f <- file.path(pasta, 'areas.csv'); write_csv(ar |> mutate(peso = peso * 2), f)
      da_erro(carregar_areas(f), 'nao somam 1')
    })
    testar('transformacao invalida interrompe', {
      f <- file.path(pasta, 'ind.csv'); write_csv(ind |> mutate(transformacao = 'nivle'), f)
      da_erro(carregar_indicadores(f), 'transformacao')
    })
    arquivos <- here('data', 'raw', unique(ind$arquivo))
    if (all(file.exists(arquivos))) {
      brutos <- map_dfr(arquivos, ~ read_csv(.x, show_col_types = FALSE) |>
                          transmute(serie, area, data, arquivo = basename(.x)))
      testar('cadastro e dados brutos tem as mesmas series', {
        chaves <- distinct(brutos, serie, area, arquivo)
        nrow(anti_join(chaves, ind, by = names(chaves))) == 0 && nrow(anti_join(ind, chaves, by = names(chaves))) == 0
      })
      testar('nao ha mes repetido nos dados brutos', !anyDuplicated(brutos[c('serie', 'data')]))
    }
    exc <- read_csv(here('config', 'excecoes_dados.csv'), show_col_types = FALSE)
    testar('excecoes citam series do cadastro e periodos validos',
           all(exc$serie %in% ind$serie) && all(exc$data_inicio <= exc$data_fim))


    cat('\nGravacao\n')
    novo <- function(datas, valor) tibble(data = as.Date(datas), area = 'saude', serie = 'suicidio', valor = valor)
    f    <- file.path(pasta, 'raw.csv')
    quieto(merge_e_gravar(novo(c('2020-01-01', '2020-02-01'), c(1, 2)), f, ind))
    quieto(merge_e_gravar(novo(c('2020-02-01', '2020-03-01'), c(20, 3)), f, ind))
    testar('merge atualiza o mes repetido e preserva o resto', identical(read_csv(f, show_col_types = FALSE)$valor, c(1, 20, 3)))
    quieto(merge_e_gravar(novo('2020-01-01', NA_real_), f, ind))
    testar('valor vazio nao apaga o que ja existia', read_csv(f, show_col_types = FALSE)$valor[1] == 1)
    testar('coleta vazia mantem o arquivo', { quieto(merge_e_gravar(tibble(), f, ind)); nrow(read_csv(f, show_col_types = FALSE)) == 3 })
    testar('mes repetido na coleta interrompe', da_erro(merge_e_gravar(novo(c('2020-01-01', '2020-01-01'), 1:2), f, ind), 'repetidos'))
    testar('serie fora do cadastro interrompe', da_erro(merge_e_gravar(novo('2020-01-01', 1) |> mutate(serie = 'suicidios'), f, ind), 'fora de'))
    testar('serie parada ha muito tempo e apontada como atrasada', {
      x <- series_atrasadas(novo('2020-01-01', 1), filter(ind, serie == 'suicidio'), hoje = as.Date('2026-12-22'))
      nrow(x) == 1 && x$atraso_meses == 83
    })


    cat('\nCache\n')
    f <- file.path(pasta, 'c.rds')
    testar('guarda o resultado da busca', quieto(buscar_com_cache(f, function() 1:3, 0, 't')) |> identical(1:3))
    testar('fonte fora do ar usa o cache vencido', quieto(buscar_com_cache(f, function() stop('x'), -1, 't')) |> identical(1:3))
    testar('validade infinita sem cache faz a busca', quieto(buscar_com_cache(file.path(pasta, 'y.rds'), function() 7, Inf, 't')) == 7)
    testar('repetir insiste ate dar certo', { k <- 0; repetir(function() { k <<- k + 1; if (k < 3) stop('caiu'); 'ok' }, pausa = 0) == 'ok' && k == 3 })
    testar('sem cache e sem fonte devolve o padrao', quieto(buscar_com_cache(file.path(pasta, 'z.rds'), function() stop('x'), 0, 't', 'nada')) == 'nada')

    testar('base anual: busca ano sem cache e revisa os dois ultimos se vencidos', {
      cam_ano <- function(a) file.path(pasta, paste0('sim_', a, '.rds'))
      for (a in 2020:2024) { saveRDS(1, cam_ano(a)); Sys.setFileTime(cam_ano(a), Sys.time() - 200 * 86400) }
      antes <- anos_base_anual(cam_ano, 2026L, 2020L, 2025L)
      saveRDS(1, cam_ano(2024)); saveRDS(1, cam_ano(2025))
      identical(antes, 2024:2025) && length(anos_base_anual(cam_ano, 2026L, 2020L, 2025L)) == 0
    })

    DIR_CACHE_RAIZ <- file.path(pasta, 'input')
    dir.create(file.path(DIR_CACHE_RAIZ, '03'), recursive = TRUE)
    cam <- function(n) file.path(DIR_CACHE_RAIZ, '03', n)
    for (n in c('scr_2026.rds', 'mei_202607.rds', 'glp_2026_01.rds', 'beps_202512.rds', 'inpc_aluguel_7063.rds')) saveRDS('velho', cam(n))
    quieto(limpar_cache_revisao(2026L))
    testar('separa AAAA, AAAAMM e AAAA_SS do ano pedido, e so dele',
           setequal(list.files(dirname(cam('x')), pattern = '\\.rds$'), c('beps_202512.rds', 'inpc_aluguel_7063.rds')))
    saveRDS('novo', cam('scr_2026.rds'))
    quieto(restaurar_cache_revisao())
    testar('cache refeito fica; o que falhou volta', readRDS(cam('scr_2026.rds')) == 'novo' && readRDS(cam('mei_202607.rds')) == 'velho')
    testar('nao sobram arquivos separados', length(list.files(DIR_CACHE_RAIZ, 'revisao', recursive = TRUE)) == 0)


    cat('\nAnos do pipeline.yml\n')
    testar('0 em dezembro e o ano corrente',     identical(resolver_anos(0, as.Date('2026-12-22')), 2026L))
    testar('0 em janeiro inclui o ano anterior', identical(resolver_anos(0, as.Date('2027-01-10')), c(2026L, 2027L)))
    testar('ano explicito se soma ao 0',         identical(resolver_anos(list(2019, 0), as.Date('2026-08-01')), c(2019L, 2026L)))
    testar('[] continua sendo nada',             length(resolver_anos(list())) == 0)


    cat('\nCatalogos de links\n')
    testar('le o mes no titulo do INSS', identical(data_do_titulo('Benefícios Indeferidos março 2024'), c(2024L, 3L)))
    testar('le o mes no nome do arquivo',
           identical(data_do_arquivo('x/beps052026_final-1.xls'), c(2026L, 5L)) &&
             identical(data_do_arquivo('x/PEND_202507.csv'), c(2025L, 7L)) &&
             all(is.na(data_do_arquivo('x/28a_130830-144108-710.xls'))))
    testar('titulo de um mes com arquivo de outro e descartado',
           nrow(quieto(extrair_links_inss(c('pendentes agosto 2026', 'pendentes julho 2025'),
                                          c('h/PEND_202507.csv', 'h/PEND_202507.csv')))) == 1)
    testar('BEPS ignora PDF e completa endereco relativo', {
      x <- extrair_links_beps(c('/a/beps102026_final.xls', '/a/beps102026_eng.pdf', NA))
      nrow(x) == 1 && startsWith(x$link, 'https://www.gov.br/a/')
    })
    salvo <- tibble(ano = 2026L, mes = 5:3, link = paste0('h/', c('a', 'b', 'c'), '.xls'), formato = 'xls', origem = c('auto', 'manual', 'auto'))
    fonte <- tibble(ano = 2026L, mes = c(6L, 5L, 4L, 3L), link = c('h/n.xls', 'h/a-1.xls', 'h/b-1.xls', 'outro/c.xls'), formato = 'xls')
    r <- mesclar_catalogo(salvo, fonte)
    testar('mes novo entra e link auto alterado e trocado', r$novos$mes == 6 && r$alterados$mes == 5 && r$catalogo$link[2] == 'h/a-1.xls')
    testar('link manual nao e sobrescrito', r$catalogo$link[r$catalogo$mes == 4] == 'h/b.xls')
    testar('mesmo arquivo em outra pasta nao conta como mudanca', r$catalogo$link[r$catalogo$mes == 3] == 'h/c.xls')
    testar('aponta meses sem link', identical(meses_sem_link(salvo |> filter(mes != 4), as.Date('2026-08-10')), c('04/2026', '06/2026')))
    testar('fonte fora do ar mantem o catalogo', {
      write_delim(salvo, file.path(pasta, 'k.csv'), delim = ';')
      x <- quieto(atualizar_catalogos(pasta, list(k = list(arquivo = 'k.csv', prefixo = 'k_', buscar = function() stop('fora')))))
      !x$k$fonte_ok && nrow(ler_catalogo(file.path(pasta, 'k.csv'))) == 3
    })
    testar('mudanca de link separa o cache do mes', {
      pedidos <- NULL
      quieto(atualizar_catalogos(pasta, list(k = list(arquivo = 'k.csv', prefixo = 'k_', buscar = function() fonte)), function(p) pedidos <<- p))
      identical(pedidos, 'k_202605')
    })
    for (n in c('beps_catalogo.csv', 'indeferidos_catalogo.csv')) {
      testar(paste(n, 'sem link repetido'), nrow(links_repetidos(ler_catalogo(here('config', n)))) == 0)
    }


    cat('\nRegras sobre os dados\n')
    testar('CID com ponto casa com o DATASUS', identical(match_cid(c('J181', 'J189', NA), normalizar_cid('J18.1')), c(TRUE, FALSE, FALSE)))
    testar('minutos, horas, dias e meses contam como < 1 ano', identical(eh_menor_1_ano(c('045', '112', '220', '311', '400', '401', '999', NA)),
                                                                          c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)))
    caged <- tibble(data = meses('2018-01-01', 24), admissoes_total = 1e6, desligamentos_total = 1e6)
    caged$admissoes_total[c(8, 15)] <- 4e5; caged$desligamentos_total[8] <- 4e5
    testar('CAGED: aponta arquivo truncado, mas nao choque real', identical(meses_truncados(caged), caged$data[8]))
    testar('so os meses finais com poucos informantes sao descartados', {
      d <- meses('2024-01-01', 24); n <- rep(95, 24); n[c(5, 23, 24)] <- c(40, 57, 14)
      identical(meses_finais_incompletos(d, n), d[23:24]) && length(meses_finais_incompletos(d[1:22], n[1:22])) == 0
    })
    testar('encadeamento: painel constante devolve a propria soma', {
      d <- tidyr::expand_grid(informante = letters[1:5], data = meses('2013-01-01', 36)) |> mutate(valor = 10 + as.integer(format(data, '%Y')) - 2013)
      x <- encadear_mesmos_informantes(d, 2014L); nrow(x) == 36 && max(abs(x$valor - rep(c(50, 55, 60), each = 12))) < 1e-9
    })
    testar('encadeamento por media: percentual nao muda com informante novo', {
      d <- tidyr::expand_grid(informante = letters[1:9], data = meses('2013-01-01', 36)) |>
        mutate(valor = ifelse(informante > 'd', 50, 20) + as.integer(format(data, '%Y')) - 2013) |>
        filter(!(informante > 'd' & data < as.Date('2014-01-01')))
      x <- encadear_mesmos_informantes(d, 2014L, modo = 'media'); all(abs(diff(x$valor[c(1, 13, 25)]) - 1) < 1e-9) && abs(x$valor[13] - (4 * 21 + 5 * 51) / 9) < 1e-9
    })
    testar('encadeamento: informante novo nao vira crescimento, e mes excluido nao e base', {
      d <- tidyr::expand_grid(informante = letters[1:9], data = meses('2013-01-01', 60)) |>
        filter(!(informante > 'd' & data < as.Date('2015-01-01'))) |> mutate(valor = 10)
      fora <- meses('2016-01-01', 12); d$valor[d$data %in% fora] <- 0
      x <- encadear_mesmos_informantes(d, 2014L, excluir = fora); !any(x$data %in% fora) && nrow(x) == 48 && all(abs(x$valor - 40) < 1e-9)
    })
    serie <- tibble(data = meses('2015-01-01', 48), valor = 100 + sin(1:48))
    x <- completar_calendario(serie[-20, ])
    testar('lacuna interna e preenchida e marcada', nrow(x) == 48 && which(x$estimado) == 20 && abs(x$valor[20] - 100) < 2)
    testar('variacao anual compara com o mesmo mes', { v <- calcular_variacao_anual(c(rep(100, 12), 110)); all(is.na(v[1:12])) && abs(v[13] - 10) < 1e-9 })
    testar('mes ausente interrompe', da_erro(exigir_meses_consecutivos(meses('2020-01-01', 5)[-3], 't'), '2020-03-01'))
    testar('faixas respeitam os cortes e vazio fica vazio',
           identical(as.character(classificar_faixa(c(-1.51, -1.5, -0.5, 0.49, 0.5, 1.5, NA))),
                     c('Muito baixo', 'Baixo', 'Normal', 'Normal', 'Elevado', 'Crítico', NA)))


    cat('\nEdicoes e pipeline\n')
    final <- tibble(data = meses('2020-01-01', 3), iepb_peso_arb = c(-1, 0, 1), iepb_peso_arb_zm = 0,
                    iepb_faixa = as.character(classificar_faixa(c(-1, 0, 1))), iepb_faixa_zm = 'Normal', pct_estimado = 0)
    f <- file.path(pasta, 'final.csv'); ed <- file.path(pasta, 'edicoes'); write_csv(final, f)
    a <- guardar_edicao(f, ed, as.POSIXct('2026-01-01 10:00:00')); b <- guardar_edicao(f, ed, as.POSIXct('2026-01-02 10:00:00'))
    testar('edicao igual nao e guardada de novo', is.null(a) && !b$mudou && length(list.files(ed)) == 1)
    write_csv(final |> mutate(iepb_peso_arb = c(-1, 0.6, 1), iepb_faixa = as.character(classificar_faixa(iepb_peso_arb))), f)
    b <- guardar_edicao(f, ed, as.POSIXct('2026-01-03 10:00:00'))
    testar('revisao e medida e guardada', b$mudou && b$faixas == 1 && abs(b$maior_dif - 0.6) < 1e-9 && length(list.files(ed)) == 2)

    status <- file.path(pasta, c('ok.R', 'parcial.R', 'falha.R'))
    writeLines('1', status[1]); writeLines("quit(status = 2)", status[2]); writeLines("stop('x')", status[3])
    s <- vapply(status, function(p) quieto(rodar_script(p, pasta, parar_se_falhar = FALSE))$status, '', USE.NAMES = FALSE)
    testar('scripts terminam como OK, PARCIAL ou FALHA', identical(s, c('OK', 'PARCIAL', 'FALHA')))
  })

  cat('\n', total - falhas, ' de ', total, ' testes passaram\n', sep = '')
  if (falhas > 0) if (interactive()) stop(falhas, ' teste(s) falharam') else quit(save = 'no', status = 1)
})
