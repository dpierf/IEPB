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
    testar('ruido entre maquinas nao muda o arquivo gravado', {
      a <- file.path(pasta, 'm1.csv'); b <- file.path(pasta, 'm2.csv')
      gravar_resultado(tibble(data = as.Date('2020-01-01'), v = 0.464475061119108), a)
      gravar_resultado(tibble(data = as.Date('2020-01-01'), v = 0.46447506111910797), b)
      identical(readLines(a), readLines(b)) && readLines(a)[2] == '2020-01-01,0.464475'
    })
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
    testar('base anual sem cache: nao rebaixa o que ja esta no CSV, e revisa a cada trimestre', {
      nada <- function(a) file.path(pasta, paste0('inexistente_', a))
      f <- function(mes, ok) anos_base_anual(nada, 2026L, 2020L, 2025L, completos = ok, hoje = as.Date(mes))
      identical(f('2026-12-15', 2020:2024), 2025L) && identical(f('2027-01-15', 2020:2025), 2024:2025) && length(f('2026-12-15', 2020:2025)) == 0
    })

    DIR_CACHE_RAIZ <- file.path(pasta, 'input')
    dir.create(file.path(DIR_CACHE_RAIZ, '03'), recursive = TRUE)
    cam <- function(n) file.path(DIR_CACHE_RAIZ, '03', n)
    for (n in c('scr_2026.rds', 'mei_202607.rds', 'glp_2026_01.rds', 'beps_202512.rds', 'inpc_aluguel_7063.rds', 'caged_nov_202601.rds')) saveRDS('velho', cam(n))
    quieto(limpar_cache_revisao(as.Date('2026-01-01')))
    testar('separa AAAA, AAAAMM e AAAA_SS do periodo, e so dele (sem o CAGED)',
           setequal(list.files(dirname(cam('x')), pattern = '\\.rds$'), c('beps_202512.rds', 'inpc_aluguel_7063.rds', 'caged_nov_202601.rds')))
    saveRDS('novo', cam('scr_2026.rds'))
    quieto(restaurar_cache_revisao())
    testar('cache refeito fica; o que falhou volta', readRDS(cam('scr_2026.rds')) == 'novo' && readRDS(cam('mei_202607.rds')) == 'velho')
    testar('nao sobram arquivos separados', length(list.files(DIR_CACHE_RAIZ, 'revisao', recursive = TRUE)) == 0)


    cat('\nPeriodo de releitura\n')
    testar('12 meses em dezembro e em julho',
           inicio_janela(12, as.Date('2026-12-23')) == as.Date('2025-12-01') && inicio_janela(12, as.Date('2027-07-23')) == as.Date('2026-07-01'))
    testar('~ desliga a janela, e valor invalido interrompe', is.null(inicio_janela(NULL)) && da_erro(inicio_janela(0), 'meses_revisar'))
    testar('cache mensal entra pelo mes; anual, pelo ano; tabela do IBGE, nunca', identical(
      caches_a_reler(c('beps_202511.rds', 'beps_202512.rds', 'sih_uf_2025.rds', 'sih_uf_2024.rds', 'glp_2026_01.rds', 'inpc_aluguel_2951.rds'), as.Date('2025-12-01')),
      c(FALSE, TRUE, TRUE, FALSE, TRUE, FALSE)))
    testar('anos pedidos se somam a janela', identical(caches_a_reler(c('scr_2019.rds', 'scr_2020.rds'), as.Date('2025-12-01'), 2019L), c(TRUE, FALSE)))
    testar('busca parte do mais antigo; sem nada, historico completo',
           data_inicial_busca(as.Date('2025-12-01'), 2019L) == '2019-01-01' && data_inicial_busca(as.Date('2025-12-01'), integer(0)) == '2025-12-01' && is.null(data_inicial_busca(NULL, integer(0))))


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
    sjc <- tibble(data = meses('2014-01-01', 72), valor = 9e5 * rep(c(1, 1, 1.05, 1, 1.02, 1, 1, 0.98, 0.97, 1, 0.95, 0.8), 6))
    testar('CAGED: aponta corte de 18%, mas nao a queda tipica de dezembro', {
      cortado <- sjc; cortado$valor[27] <- cortado$valor[27] * 0.82
      identical(meses_caged_suspeitos(cortado), sjc$data[27]) && length(meses_caged_suspeitos(sjc)) == 0
    })
    testar('CAGED: mes ja listado nas excecoes nao gera aviso de novo', {
      cortado <- sjc; cortado$valor[c(27, 40)] <- cortado$valor[c(27, 40)] * 0.7
      x <- tibble(serie = c('caged_demissao_sjc', 'suicidio'), data_inicio = sjc$data[c(27, 40)], data_fim = data_inicio)
      identical(meses_caged_suspeitos(cortado, excecoes = x), sjc$data[40])
    })
    testar('CAGED: serie curta demais nao e avaliada', length(meses_caged_suspeitos(sjc[1:20, ])) == 0)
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
    testar('Covid-19: soma so as internacoes evitaveis, no pais e por estado', {
      cv <- tibble(data = as.Date('2020-05-01'), uf = c('SP', 'RJ'), internacoes_covid = c(5, 2))
      d  <- tidyr::expand_grid(serie = c(SERIE_COVID, 'internacoes_alcool'), data = as.Date(c('2020-05-01', '2023-01-01'))) |> mutate(valor = 10)
      identical(somar_covid(d, cv)$valor, c(17, 10, 10, 10)) && identical(somar_covid(mutate(d, uf = 'RJ'), cv)$valor, c(12, 10, 10, 10))
    })
    testar('Covid-19: arquivo com as 27 UFs em todos os meses de 04/2020 a 11/2022, e serie do cadastro', {
      cv <- read_csv(here('data', 'raw', 'uf_covid.csv'), show_col_types = FALSE)
      identical(sort(unique(cv$data)), meses('2020-04-01', 32)) && all(count(cv, data)$n == 27) && !anyDuplicated(cv[c('data', 'uf')]) &&
        !anyNA(cv) && all(cv$internacoes_covid >= 0) && SERIE_COVID %in% ind$serie
    })
    testar('cesta: capital de fora nao entra, mes isolado e interpolado, e a serie para no ultimo mes de todas', {
      d <- bind_rows(tibble(cidade = 'A', data = meses('2024-01-01', 24), valor = 100), tibble(cidade = 'B', data = meses('2024-01-01', 23), valor = 200)[-10, ],
                     tibble(cidade = 'Nova', data = meses('2025-04-01', 9), valor = 10))
      x <- agregar_cesta(d, c('A', 'B')); nrow(x) == 23 && all(abs(x$cesta_media - 150) < 1e-6) && all(x$n_cidades == 2)
    })
    testar('cesta: sem uma das capitais, para em vez de mudar a lista', da_erro(agregar_cesta(tibble(cidade = 'A', data = meses('2024-01-01', 3), valor = 1), c('A', 'B')), 'sem dado: B') &&
             nrow(CAPITAIS_CESTA) == 17 && !anyDuplicated(CAPITAIS_CESTA$codigo))
    testar('mes ausente interrompe', da_erro(exigir_meses_consecutivos(meses('2020-01-01', 5)[-3], 't'), '2020-03-01'))
    testar('faixas respeitam os cortes e vazio fica vazio',
           identical(as.character(classificar_faixa(c(-1.51, -1.5, -0.5, 0.49, 0.5, 1.5, NA))),
                     c('Muito baixo', 'Baixo', 'Normal', 'Normal', 'Elevado', 'Crítico', NA)))


    cat('\nIndice regional\n')
    source(here('R', 'comum', 'regional.R'), encoding = 'UTF-8', local = TRUE)
    reg <- carregar_regioes()
    testar('as 27 UFs estao em 9 regioes, sem repetir',
           nrow(reg) == 27 && n_distinct(reg$regiao) == 9 && setequal(unidades_regionais(reg)[[ESPELHO]], reg$uf))
    testar('UF repetida interrompe', {
      f <- file.path(pasta, 'reg.csv'); write_csv(mutate(reg, uf = replace(uf, 1, uf[2])), f)
      da_erro(carregar_regioes(f), '27 UFs')
    })
    testar('indeferidos: o DF sai do Cerrado, mas conta no espelho; as outras regioes nao mudam', {
      u <- unidades_regionais(reg); x <- lapply(u, ufs_indeferidos)
      setequal(x[['Cerrado Central']], c('GO', 'MS', 'MT', 'TO')) && 'DF' %in% x[[ESPELHO]] && identical(x[names(x) != 'Cerrado Central'], u[names(u) != 'Cerrado Central'])
    })
    testar('substitutos apontam para indicadores do cadastro',
           all(SUBSTITUTOS %in% ind$serie[ind$usar_pca == 'sim']) && !any(names(SUBSTITUTOS) %in% ind$serie))
    testar('trimestre vai para o mes central e e interpolado', {
      x <- mensalizar(tibble(data = mes_central(c(202501L, 202502L, 202503L)), valor = c(10, 13, NA)))
      identical(x$data, meses('2025-02-01', 4)) && max(abs(x$valor - 10:13)) < 0.1   # os meses nao tem o mesmo tamanho
    })
    testar('forca ampliada: 80 ocupados, 10 desocupados e 10 na forca potencial somam 100', abs(forca_ampliada(80, 20) - 100) < 1e-9)
    scr <- tibble(uf = c(reg$uf, 'SP', 'SP'), cliente = c(rep('PF', 27), 'PF', 'PJ'), cnae_ocupacao = 'PF - Aposentado/pensionista', modalidade = 'Empréstimos',
                  submodalidade = c(rep('Cheque especial', 27), 'Cartão de crédito - não migrado', 'Cheque especial'), origem = 'Sem destinação específica',
                  carteira_ativa = 100, carteira_inadimplencia = 10, ativo_problematico = 20, a_vencer_ate_90_dias = 30)
    testar('SCR por UF: soma as pessoas fisicas, e o cartao nao migrado conta como rotativo', {
      x <- resumir_scr(scr, as.Date('2026-01-01'))
      sum(x$ativa) == 2800 && x$ativa[x$uf == 'SP' & x$tipo == 'rotativo'] == 100 && all(x$aposentado == 1, x$livre == 1, x$divida == 1)
    })
    testar('SCR ou CAGED sem alguma UF, ou sem a coluna, e recusado, mas nao trava o nacional', {
      da_erro(resumir_scr(scr[-1, ], as.Date('2026-01-01')), 'UFs incompletas') && da_erro(resumir_scr(select(scr, -origem), as.Date('2026-01-01')), 'colunas ausentes') &&
        da_erro(contar_caged_uf(NULL, '1', '31', 31L, '2026-01-01'), 'ausente') && is.null(quieto(sem_travar(stop('x'), 't')))
    })
    testar('CAGED por UF: conta pelo codigo da UF ou do municipio', {
      cod <- c(paste0(reg$codigo_ibge, '0001'), '350001', '999999')
      x <- contar_caged_uf(cod, rep(c('-1', '1'), length.out = 29), rep('4', 29), 4L, '2019-01-01')
      nrow(x) == 28 && sum(x$sjc) == 29 && x$sjc[x$uf == 'SP'] == 2 && sum(x$admissoes) + sum(x$desligamentos) == 29 && 'ignorada' %in% x$uf
    })
    painel_e <- tidyr::expand_grid(cnpj = c('a', 'b', 'c'), data = meses('2014-01-01', 48)) |>
      mutate(consumidores = c(a = 100, b = 100, c = 10)[cnpj],
             valor = 20 + as.integer(format(data, '%Y')) - 2014 + ifelse(cnpj == 'b', 10, 0))
    testar('energia regional: media ponderada, e quem some por um ano nao vira queda', {
      x <- encadear_regiao(filter(painel_e, !(cnpj == 'b' & format(data, '%Y') == '2015')), 'media')
      nrow(x) == 48 && max(abs(x$valor - rep((100 * 20 + 100 * 30 + 10 * 20) / 210 + 0:3, each = 12))) < 1e-9
    })
    testar('energia regional: mes sem metade dos consumidores fica sem dado, e a serie retoma depois', {
      x <- encadear_regiao(filter(painel_e, !(cnpj != 'c' & format(data, '%Y') == '2015')), 'media')
      nrow(x) == 36 && !any(format(x$data, '%Y') == '2015')
    })
    testar('z movel compara com a janela e exige tres meses', {
      z <- zscore_movel(c(1, 2, 3, 100), 3)
      all(is.na(z[1:2])) && abs(z[3] - 1) < 1e-9 && abs(z[4] - 65 / sd(c(2, 3, 100))) < 1e-9
    })
    testar('ultimo mes regional respeita a cobertura', {
      x <- tibble(unidade = ESPELHO, serie = rep(letters[1:4], c(12, 12, 12, 10)),
                  data = c(rep(meses('2026-01-01', 12), 3), meses('2026-01-01', 10)), valor = 1)
      ultimo_mes_regional(x, 0.7) == as.Date('2026-12-01') && ultimo_mes_regional(x, 0.8) == as.Date('2026-10-01')
    })
    local({
      arqs <- file.path(pasta, 'pub', c('regional_iepb.csv', 'dados_regional.js'))
      dir.create(dirname(arqs[1]))
      falso <- function(falha = '') function(script, ...) {
        n <- basename(script)
        if (n == PROCESSAMENTO_REGIONAL[2]) writeLines('novo', arqs[1])
        if (n == PROCESSAMENTO_REGIONAL[4]) writeLines('novo', arqs[2])
        data.frame(script = n, status = if (n == falha) 'FALHA' else 'OK', minutos = 0)
      }
      for (a in arqs) writeLines('antigo', a)
      x <- quieto(executar_regional(pasta, TRUE, falso(PROCESSAMENTO_REGIONAL[3]), arqs))
      testar('falha no regional restaura a edicao anterior e nao segue adiante',
             readLines(arqs[1]) == 'antigo' && readLines(arqs[2]) == 'antigo' && nrow(x) == 4 && tail(x$status, 1) == 'MANTIDO' && !any(x$status == 'FALHA'))
      x <- quieto(executar_regional(pasta, FALSE, falso(), arqs))
      testar('regional sem falha publica a edicao nova', readLines(arqs[1]) == 'novo' && readLines(arqs[2]) == 'novo' && all(x$status == 'OK') && nrow(x) == 4)

      contraste <- file.path(pasta, 'pub', 'contrastes.csv')
      escreve   <- function(status) function(script, ...) { writeLines('novo', contraste); data.frame(script = basename(script), status = status, minutos = 0) }
      writeLines('antigo', contraste)
      um  <- list(a = list(script = '18_contrastes.R', usa_regional = TRUE, arquivos = 'pub/contrastes.csv'))
      y   <- quieto(executar_complementos(pasta, x, escreve('FALHA'), um, pasta))
      testar('falha num complemento restaura a edicao dele e nao mexe no regional',
             readLines(contraste) == 'antigo' && identical(y$status, 'MANTIDO') && readLines(arqs[1]) == 'novo')
      testar('regional mantido: quem depende dele nem roda; o catalogo roda', {
        parado <- data.frame(script = 'x', status = 'MANTIDO', minutos = 0)
        livre  <- list(b = list(script = '20_catalogo.R', usa_regional = FALSE, arquivos = 'pub/catalogo.csv'))
        sem    <- quieto(executar_complementos(pasta, parado, escreve('OK'), um, pasta)); antigo <- readLines(contraste) == 'antigo'
        com    <- quieto(executar_complementos(pasta, NULL, function(script, ...) data.frame(script = basename(script), status = 'OK', minutos = 0), c(um, livre), pasta))
        is.null(sem) && antigo && identical(com$script, '20_catalogo.R')
      })
      testar('um complemento com falha nao impede o seguinte', {
        dois <- c(um, list(b = list(script = '19_contribuicao.R', usa_regional = TRUE, arquivos = 'pub/outro.csv')))
        y <- quieto(executar_complementos(pasta, x, function(script, ...) data.frame(script = basename(script), status = if (grepl('18', script)) 'FALHA' else 'OK', minutos = 0), dois, pasta))
        identical(y$status, c('MANTIDO', 'OK'))
      })
      testar('complemento sem falha publica a edicao nova', {
        y <- quieto(executar_complementos(pasta, x, escreve('OK'), um, pasta)); y$status == 'OK' && readLines(contraste) == 'novo'
      })
    })
    f <- here('data', 'processed', 'regional_iepb.csv')
    if (file.exists(f)) testar('indice regional gravado: P e R recompoem o total, sem mes faltando', {
      x <- read_csv(f, show_col_types = FALSE); w <- tapply(ar$peso, ar$bloco, sum)
      max(abs(w[['P']] * x$iepb_p + w[['R']] * x$iepb_r - x$iepb), abs(w[['P']] * x$iepb_p_zm + w[['R']] * x$iepb_r_zm - x$iepb_zm)) < 1e-5 &&
        n_distinct(count(x, unidade)$n) == 1 && !anyNA(x)
    })


    cat('\nContrastes entre as regioes\n')
    source(here('R', 'comum', 'contrastes.R'), encoding = 'UTF-8', local = TRUE)
    cad <- carregar_contrastes()
    testar('cadastro dos contrastes e valido, e serie de outra area interrompe', {
      f <- file.path(pasta, 'contrastes.csv'); write_csv(mutate(cad, area = replace(area, 1, 'saude')), f)
      nrow(cad) == 31 && da_erro(carregar_contrastes(f), 'outra area')
    })
    testar('taxa: divide, tira a media de 12 meses e repete o ultimo valor', {
      d <- tibble(data = meses('2020-01-01', 24), valor = rep(c(10, 30), 12)); den <- tibble(data = as.Date('2020-07-01'), valor = 4)
      x <- taxa_movel(d, den, 100, meses('2021-06-01', 10))
      all(abs(x$taxa - 500) < 1e-9) && identical(which(x$repetido), 8:10)
    })
    testar('denominador ignora periodo sem as 27 UFs, e o pais e a soma das regioes', {
      d <- bind_rows(tibble(data = as.Date('2020-01-01'), uf = reg$uf, valor = 1), tibble(data = as.Date('2021-01-01'), uf = reg$uf[-1], valor = 1))
      x <- denominador_regional(d, unidades_regionais(reg))
      n_distinct(x$data) == 1 && x$valor[x$unidade == ESPELHO] == 27 && sum(x$valor) == 54
    })
    testar('nota: o Brasil e o zero, e o sentido negativo inverte', {
      t <- tidyr::expand_grid(serie = c('a', 'b'), data = meses('2020-01-01', 2), unidade = c('x', 'y', ESPELHO)) |>
        mutate(taxa = c(x = 3, y = 1, 2)[match(unidade, c('x', 'y', ESPELHO))], sentido = if_else(serie == 'a', 1, -1))
      x <- notas_contraste(t)
      !ESPELHO %in% x$unidade && all(abs(x$nota[x$serie == 'a'] - rep(c(1, -1) / sqrt(2), 2)) < 1e-9) && all(abs(x$nota[x$serie == 'a'] + x$nota[x$serie == 'b']) < 1e-9)
    })
    testar('pesos sorteados somam 1 e ficam entre a metade e o dobro antes da escala', {
      w <- sortear_pesos(c(a = .5, b = .3, c = .2), 500); r <- (w[, 'a'] / w[, 'b']) / (.5 / .3)
      max(abs(rowSums(w) - 1)) < 1e-12 && min(r) >= 1 / 4 && max(r) <= 4
    })
    testar('grupo: perto do Brasil quando a faixa cruza o zero', identical(grupo_contraste(c(.1, -.1, -.3), c(.3, .1, -.1)), GRUPOS))
    f <- here('data', 'processed', 'contrastes.csv')
    if (file.exists(f)) testar('contrastes gravados: as areas recompoem o total, com 9 regioes em todo mes', {
      x <- read_csv(f, show_col_types = FALSE)
      max(abs(as.matrix(x[ar$area]) %*% ar$peso - x$contraste)) < 1e-5 && all(count(x, data)$n == 9) && !anyNA(x) &&
        identical(x$grupo, grupo_contraste(x$minimo, x$maximo)) && all(x$minimo <= x$contraste & x$contraste <= x$maximo)
    })
    testar('mapa da pagina tem as mesmas regioes e estados do cadastro (senao, rode R/gerar_mapa_regioes.R)', {
      x <- jsonlite::fromJSON(sub(';$', '', sub('^[^{]*', '', paste(readLines(here('docs', 'mapa_regioes.js'), encoding = 'UTF-8', warn = FALSE), collapse = ''))))
      certo <- vapply(split(reg$uf, reg$regiao), function(u) paste(sort(u), collapse = ', '), '')
      setequal(names(x$regioes), names(certo)) && all(unlist(x$composicao)[names(certo)] == certo)
    })


    cat('\nContribuicao das regioes e catalogo\n')
    source(here('R', 'comum', 'contribuicao.R'),    encoding = 'UTF-8', local = TRUE)
    source(here('R', 'comum', 'catalogo_series.R'), encoding = 'UTF-8', local = TRUE)
    testar('peso em nivel soma 1, e em variacao e a parte no total de um ano antes', {
      m <- meses('2021-06-01', 3)
      a <- pesos_de_nivel(tibble(unidade = c('x', 'y'), data = as.Date('2020-01-01'), valor = c(3, 1)), m)
      d <- bind_rows(tibble(unidade = 'x', data = meses('2020-01-01', 24), valor = 10), tibble(unidade = 'y', data = meses('2020-01-01', 24), valor = 30))
      b <- pesos_de_variacao(d, m)
      all(a$peso[a$unidade == 'x'] == .75) && all(abs(b$peso[b$unidade == 'x'] - .25) < 1e-12)
    })
    testar('a contribuicao das regioes soma o indice do pais, e o que nao fecha e repartido pelos pesos', {
      set.seed(1); m <- meses('2020-01-01', 30)
      p <- tidyr::expand_grid(serie = c('a', 'b', 'c'), unidade = c('x', 'y'), data = m) |> mutate(area = if_else(serie == 'c', 'A2', 'A1'), x = rnorm(n()))
      w <- distinct(p, serie, unidade, data) |> mutate(peso = if_else(unidade == 'x', .4, .6))
      pais <- inner_join(p, w, by = c('serie', 'unidade', 'data')) |> group_by(serie, area, data) |> summarise(x = sum(x * peso) + if_else(serie[1] == 'b', .5 * as.integer(format(data[1], '%m')) / 12, 0), .groups = 'drop') |> mutate(unidade = ESPELHO)
      ars  <- tibble(area = c('A1', 'A2'), peso = c(.7, .3))
      certo <- pais |> group_by(serie) |> mutate(z = padronizar(x)) |> group_by(area, data) |> summarise(z = mean(z), .groups = 'drop') |> group_by(area) |> mutate(z = padronizar(z)) |>
        inner_join(ars, by = 'area') |> group_by(data) |> summarise(i = sum(z * peso)) |> mutate(i = padronizar(i))
      r <- dividir_indice(bind_rows(p, pais), w, ars); s <- r |> group_by(data) |> summarise(s = sum(contribuicao), aj = sum(abs(ajuste)))
      max(abs(s$s - certo$i)) < 1e-9 && sum(s$aj) > 0 && da_erro(dividir_indice(bind_rows(p, pais), w[-1, ], ars), 'Peso regional ausente')
    })
    f <- here('data', 'processed', 'regional_contribuicao.csv')
    # Só coerência interna: a soma com o índice é conferida pelo 19, e a edição gravada pode ser mais antiga que ele
    if (file.exists(f)) testar('contribuicao gravada: as areas somam o total, e a variacao e a diferenca de 12 meses', {
      x <- read_csv(f, show_col_types = FALSE)
      a <- x |> group_by(unidade, data) |> summarise(d = sum(contribuicao[area != 'total']) - contribuicao[area == 'total'], .groups = 'drop')
      v <- x |> group_by(unidade, area) |> arrange(data, .by_group = TRUE) |> mutate(d = contribuicao - lag(contribuicao, 12) - variacao_12m) |> ungroup() |> filter(!is.na(d))
      n_distinct(x$unidade) == 9 && max(abs(a$d)) < 1e-4 && max(abs(v$d)) < 1e-4
    })
    testar('catalogo: toda serie dos dados tem cadastro, e toda serie cadastrada tem dados e periodo', {
      k <- montar_catalogo(carregar_cadastro_series(), here())
      nrow(k) == nrow(carregar_cadastro_series()) && all(k$inicio <= k$fim, na.rm = TRUE) && identical(k$serie[is.na(k$inicio)], 'consumidores')
    })
    testar('catalogo: os codigos do Banco Central sao os do cadastro de indicadores', {
      k <- carregar_cadastro_series(); s <- filter(ind, !is.na(codigo_sgs))
      identical(k$codigo[match(s$serie, k$serie)], paste('SGS', s$codigo_sgs))
    })
    testar('serie sem cadastro ou sem dados interrompe o catalogo', {
      k <- carregar_cadastro_series(); q <- k[1, ]; q$serie <- 'inventada'
      da_erro(montar_catalogo(k[-1, ], here()), 'Serie fora') && da_erro(montar_catalogo(bind_rows(k, q), here()), 'sem dados')
    })


    cat('\nConferencia antes de publicar\n')
    source(here('R', 'comum', 'conferencia.R'), encoding = 'UTF-8', local = TRUE)
    fz <- function(z) as.character(classificar_faixa(z))
    pub <- tibble(data = meses('2020-01-01', 40), iepb_peso_arb = rep(c(-1, 0, 1, 0), 10), iepb_peso_arb_zm = 0,
                  iepb_faixa = fz(iepb_peso_arb), iepb_faixa_zm = 'Normal')
    bru <- tibble(data = pub$data, serie = 'suicidio', valor = 100 + 1:40)
    eta <- tibble(script = c('01.R', '08.R'), status = 'OK')
    mais_um <- function(z = 0.2) bind_rows(pub, tibble(data = as.Date('2023-05-01'), iepb_peso_arb = z, iepb_peso_arb_zm = 0, iepb_faixa = fz(z), iepb_faixa_zm = 'Normal'))
    conf <- function(novo = mais_um(), bruto = bru, etapas = eta) conferir_publicacao(pub, novo, bru, bruto, etapas)
    testar('mes novo normal e aprovado sem avisos', { x <- conf(); x$aprovado && length(x$avisos) == 0 })
    testar('script com falha bloqueia; parcial so avisa', {
      !conf(etapas = mutate(eta, status = c('FALHA', 'OK')))$aprovado &&
        { x <- conf(etapas = mutate(eta, status = c('PARCIAL', 'OK'))); x$aprovado && length(x$avisos) == 1 }
    })
    testar('regional mantido na edicao anterior avisa, mas nao bloqueia o nacional', {
      x <- conf(etapas = bind_rows(eta, tibble(script = '16_regional_validacao.R', status = 'MANTIDO')))
      x$aprovado && any(grepl('regional', x$avisos))
    })
    testar('contrastes mantidos avisam, sem dizer que o regional parou', {
      x <- conf(etapas = bind_rows(eta, tibble(script = '18_contrastes.R', status = 'MANTIDO')))
      x$aprovado && length(x$avisos) == 1 && grepl('^Página Contrastes', x$avisos)
    })
    testar('mes ou dado que some bloqueia', !conf(novo = mais_um()[-5, ])$aprovado && !conf(bruto = bru[-5, ])$aprovado)
    testar('revisao grande bloqueia em mes antigo, mas nao no preliminar', {
      muda <- function(i) { x <- mais_um(); x$iepb_peso_arb[i] <- x$iepb_peso_arb[i] + 0.7; x }
      !conf(novo = muda(10))$aprovado && conf(novo = muda(40))$aprovado
    })
    testar('indice implausivel bloqueia', !conf(novo = mais_um(9))$aprovado && !conf(novo = mais_um(NA))$aprovado)
    testar('dado antigo que muda muito gera aviso', {
      x <- conf(bruto = mutate(bru, valor = if_else(row_number() <= 3, valor * 1.2, valor)))
      x$aprovado && any(grepl('suicidio \\(3 meses\\)', x$avisos))
    })
    testar('mes cortado do CAGED gera aviso, mas nao bloqueia', {
      cortado <- sjc |> mutate(serie = 'caged_demissao_sjc'); cortado$valor[27] <- cortado$valor[27] * 0.82
      x <- conf(bruto = bind_rows(bru, cortado))
      x$aprovado && any(grepl('CAGED.*03/2016', x$avisos))
    })
    testar('salto em dado bruto gera aviso', {
      x <- conf(bruto = bind_rows(bru, tibble(data = as.Date('2023-05-01'), serie = 'suicidio', valor = 991)))
      x$aprovado && any(grepl('suicidio', x$avisos))
    })
    
    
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
