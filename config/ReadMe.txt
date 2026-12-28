ReadMe para pasta 'config/'

pipeline.yml              Parâmetros de execução. É o único arquivo que o uso comum precisa editar.

indicadores.csv           Cadastro das séries: área, arquivo, fonte, código no BCB, transformação
                          (nivel ou variacao_anual), polaridade (1 ou -1), uso na PCA (sim ou nao)
                          e atraso_max_meses (defasagem normal da fonte, usada nos alertas).

areas.csv                 Peso oficial e bloco (P ou R) de cada área. Os pesos precisam somar 1.

regioes.csv               As 27 UFs e as 9 regiões do índice regional. O nome mudado aqui muda na página.
                          Depois de mudar, rode R/gerar_mapa_regioes.R, que refaz o mapa.

contrastes.csv            Os indicadores usados para comparar as regiões entre si, com o denominador
                          (vazio = já é taxa), a escala, as casas decimais, o nome e a unidade da página.
                          sentido: 1 = mais é pior; -1 = mais é melhor.

catalogo_series.csv       Descrição, unidade, fonte, código, licença e link de cada série de entrada. O período
                          é preenchido sozinho em data/catalogo.csv. Ao criar uma série nova, inclua-a
                          aqui: o 20_catalogo.R para se faltar alguma.

excecoes_dados.csv        Meses com problema conhecido na fonte. Viram faltantes e são interpolados.
                          Apague a linha quando o dado correto for recuperado.

beps_catalogo.csv         Links dos arquivos do BEPS e do INSS. São atualizados sozinhos no início
indeferidos_catalogo.csv  de cada coleta. Para corrigir um link à mão, edite a linha e ponha
pendentes_catalogo.csv    origem = manual: ela não será sobrescrita.
concedidos_catalogo.csv   (O último só serve ao índice regional.)
                          Páginas de origem, se precisar conferir:
                          - BEPS: https://www.gov.br/previdencia/pt-br/assuntos/previdencia-social/Dados-estatisticos-previdencia-social-e-inss/boletins-da-previdencia-social
                          - INSS: https://dadosabertos.inss.gov.br

icsap_cids.csv            CIDs das causas evitáveis (ICSAP). Não precisa, a princípio, de atualização.
                          Se mudar a lista, apague os arquivos sih_uf_*.rds em
                          data/raw/input/04_saude/, para que as internações sejam recontadas.
                          A Covid-19 não está nesta lista: vem de data/raw/uf_covid.csv, um arquivo fixo.