# IEPB: Índice de Estresse Populacional Brasileiro

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25732342.svg)](https://doi.org/10.5281/zenodo.25732342)

Índice composto, com periodicidade mensal, que mede o estresse econômico-social da população brasileira a partir de registros administrativos e pesquisas mensais ou trimestrais. Não é um índice de pobreza estrutural (como o MPI-LA), mas um termômetro de **estresse conjuntural**: o quanto os mecanismos de proteção e absorção de choques (crédito, emprego formal, benefícios sociais, saúde) estão sendo acionados ou esgotados em relação ao histórico observado.

Este README documenta, com o máximo de detalhe possível, os detalhes metodológicos, a estrutura de resultados, e a arquitetura de pipeline construída até o momento, servindo tanto como manual de uso quanto como registro do processo de construção.

<br>

---

## 1. Painel de resultados

**[Brasil](https://dpierf.github.io/IEPB/)**: situação do último mês, série desde 2013, blocos, áreas e download dos dados.

**[Regiões](https://dpierf.github.io/IEPB/regional.html)**: o índice em nove regiões econômicas, desde 12/2015.

**[Contrastes](https://dpierf.github.io/IEPB/contrastes.html)**: cada região diante do Brasil e das demais, no mesmo mês, com mapa.

As páginas ficam em `docs/`. O `12_painel.R` (Brasil), o `17_painel_regional.R` e o `19_contribuicao.R` (regiões) e o `18_contrastes.R` (contrastes) atualizam os dados a cada execução, e a publicação acontece quando eles são enviados ao GitHub.

**Pode usar?** Sim, com citação: código em GPL 3.0, dados em ODbL 1.0, textos e gráficos em CC BY-SA 4.0. Ver [Licenças, fontes e citação](#16-licenças-fontes-e-citação).

<br>

---

## 2. Autoria

**Pier Francesco De Maria**  

[![Lattes](https://img.shields.io/badge/Lattes-CNPq-blue)](http://lattes.cnpq.br/8532403786219091)   [![ORCID](https://img.shields.io/badge/ORCID-0000--0003--1389--3082-green)](https://orcid.org/0000-0003-1389-3082)   [![Email](https://img.shields.io/badge/Email-dpierf%40gmail.com-red)](mailto:dpierf@gmail.com)   [![LinkedIn](https://img.shields.io/badge/LinkedIn-Pier%20F.%20De%20Maria-blue?logo=linkedin)](https://www.linkedin.com/in/dpierf)

<br>

---

## 3. Visão conceitual do índice

### 3.1. Elementos gerais

O IEPB não mede o estoque de privação de uma população em um dado momento (o que a literatura de pobreza e vulnerabilidade social chama de vulnerabilidade **estrutural**, que é o terreno de indicadores sociais como o MPI-LA, que mede educação, saneamento, trabalho como *status*, etc.). Em vez disso, mede vulnerabilidade **conjuntural**: a intensidade com que os mecanismos de proteção contra choques econômicos estão sendo esgotados *agora* em relação ao normal histórico.

Cada uma das 7 áreas do índice é, na prática, um sinal de erosão de algum tipo de "buffer":
1. **Crédito**: substituição de renda por endividamento ou crédito mais caro
2. **Inadimplência**: esgotamento da capacidade de honrar dívidas de diversos tipos
3. **Benefícios sociais**: acionamento da rede estatal porque os recursos próprios já não bastam
4. **Saúde**: efeitos da tensão conjuntural sobre internações (evitáveis e por Covid-19) e óbitos evitáveis, desnutrição, álcool e causas externas
5. **Trabalho/informalidade**: deterioração do vínculo formal de trabalho e suas proteções, e falta de trabalho suficiente
6. **Energia**: dificuldade de manter serviços básicos, medida por inadimplência e cortes de energia e pelo preço do gás de cozinha
7. **Custo de Vida**: erosão do poder de compra medida pelo custo de aluguel e cesta-básica

Essa distinção tem uma implicação metodológica importante, documentada como limitação: como o IEPB é construído em grande parte de proxies administrativas, ele capta estresse **na medida em que essa população interage com sistemas formais** (SCR, CAGED, CadÚnico, SUS, INSS). A vulnerabilidade mais extrema (da população totalmente fora desses sistemas) pode gerar *menos* sinal administrativo, pois essas pessoas podem não aparecer em algumas ou em todas as 7 áreas acima. O IEPB é um termômetro de estresse conjuntural para quem tem algum grau de inserção formal, não um substituto para medidas de privação direta (uni e multidimensional) na margem mais excluída.

<br>

### 3.2. As 7 áreas e seus indicadores

O cadastro completo das séries (fonte, código, transformação, polaridade e descrição) está em `config/indicadores.csv`. A variância explicada é a do primeiro componente de uma PCA por área, usada só como diagnóstico.

| Área | Indicadores | Variância explicada (PCA) | Origem (safra) |
|---|---|---|---|
| `credito` | cheque_especial_saldo, comprometimento_renda_familias, rotativo_cartao_saldo, concessoes_pessoal_nao_consignado, juros_cartao_rotativo, consignado_inss_saldo | 43,8% | 2005-03 |
| `inadimplencia` | inadimplencia_total_pf, scr_inadimplencia_pf_ratio, scr_ativo_problematico_pf_ratio, inadimplencia_pessoal_nao_consignado_pf, inadimplencia_desconto_cheques_pf, inadimplencia_cheque_especial_pf, inadimplencia_cartao_rotativo_pf | 69,7% | 2011-03 |
| `beneficios_sociais` | bpc_idosos, bpc_pcd, cadunico_familias_acima_meio_sm, auxilio_doenca_concedidos, bolsa_familia_familias, cadunico_familias_baixa_renda, bolsa_familia_valor, beneficios_indeferidos_contagem | 36,2% | 2006-01 |
| `saude` | internacoes_desnutricao, internacoes_causas_evitaveis, internacoes_alcool, mortalidade_infantil_evitaveis, obitos_causas_externas, suicidio | 35,1% | 2008-01 |
| `trabalho_informalidade` | caged_rotatividade_ratio, caged_demissao_sjc, pnad_massa_rendimento_real, pnad_taxa_informalidade, pnad_taxa_subutilizacao | 38,9% | 2003-01 |
| `energia_combustiveis` | energia_suspensoes, glp_p13_preco_medio, energia_inadimplencia_pct | 46,6% | 2005-05 |
| `custo_vida` | sm_necessario_ratio, cesta_basica_sm_ratio, cesta_basica_desvio_sm, aluguel_residencial_var | 64,8% | 2003-01 |

**Importante**: nem todos os indicadores de cada área estão disponíveis desde o início da cobertura temporal (por exemplo, o SCR contém dados públicos a partir de 2012-07). Para outras áreas, optou-se por iniciar a coleta de dados entre 2003 e 2008 (por exemplo, dados do DataSUS). Todos os indicadores existem a partir de 2012-08; como parte deles entra em variação anual, a série histórica do IEPB começa 12 meses depois, em **2013-08**.

<br>

#### 3.2.1. Internações por Covid-19

Durante a emergência sanitária, as internações evitáveis caíram, e o índice lia isso como **alívio**. A Covid-19 ocupava os leitos e afastava as pessoas dos hospitais. Por isso, as internações por Covid-19 no SUS são **somadas às evitáveis**, no mesmo indicador (`internacoes_causas_evitaveis`):

| Comparado aos mesmos meses de 2019 | Só evitáveis | Evitáveis + Covid-19 |
|---|---|---|
| Maio a dezembro de 2020 | -32% | 0% |
| Janeiro a julho de 2021 | -32% | +44% |
| Agosto a dezembro de 2021 | -16% | +9% |
| 2022 | -7% | -1% |

- **Fonte**: [TabNet do DataSUS](http://tabnet.datasus.gov.br/cgi/deftohtm.exe?sih/cnv/qiuf.def), procedimento 0303010223 (tratamento de infecção pelo coronavírus), por UF. São 1,79 milhão de internações.
- **Só a emergência sanitária**: todas ocorreram até 05/2022, mês em que ela terminou ([Portaria 913/2022](https://www.planalto.gov.br/CCIVIL_03/Portaria/PRT/Portaria-913-22-MS.htm)). A série vai de 04/2020 a 11/2022 porque conta o mês de processamento, como as demais internações. As de março de 2020 quase não aparecem nesse código.
- **Arquivo fixo**: `data/raw/uf_covid.csv` não é atualizado. A soma é feita no cálculo, e os dados brutos guardam as internações evitáveis sem a Covid-19.
- **A Covid-19 não é uma causa evitável** na lista oficial (ICSAP). A soma existe para medir a pressão sobre os hospitais.
- **E a rede privada?** O índice só usa internações do SUS. Para saber se isso distorce a Covid-19, a série foi comparada com o [SIVEP-Gripe](https://dadosabertos.saude.gov.br/dataset/srag-2019-a-2026), que reúne hospitais públicos e privados. De 04/2020 a 04/2022, por mês de internação, a correlação é de 0,99 no país e de 0,93 a 1,00 nas nove regiões.

<br>

#### 3.2.2. Subutilização, e não desemprego

A taxa de desemprego só conta quem procurou trabalho. A **subutilização** inclui também quem trabalha menos horas do que gostaria e quem gostaria de trabalhar, mas não procurou (inclusive por ter desistido) ou não estava disponível. O conceito e o cálculo estão na [Nota Técnica 02/2016 do IBGE](https://biblioteca.ibge.gov.br/visualizacao/livros/liv101820.pdf); aqui se usa a "taxa composta", a mais ampla. Na pandemia, muita gente deixou de procurar, e a diferença entre as duas cresceu: ela chegou a 30,7% em meados de 2020, a maior da série, e estava em 12,7% em 09/2026. As duas andam quase juntas (correlação de 0,97) e, nos testes, davam resultados muito parecidos no índice; por isso, só uma entra.

<br>

#### 3.2.3. Informalidade até 10/2015: ajuste da PME para a PNAD Contínua

**A série de informalidade junta duas pesquisas, com um fator de ajuste.** A taxa oficial, da PNAD Contínua, começa em 11/2015. Antes disso, só há a antiga Pesquisa Mensal de Emprego (PME), **multiplicada por 1,148** para chegar ao mesmo nível.

O ajuste é necessário porque a PME cobria só seis regiões metropolitanas (Recife, Salvador, Belo Horizonte, Rio de Janeiro, São Paulo e Porto Alegre), e porque a taxa oficial não conta como informal quem trabalha por conta própria com CNPJ, o que a PME não separa.

As duas pesquisas coexistiram de 2012 a 2015, e o fator sai desse período:

| Passo | Valor |
|---|---|
| 1. PNAD Contínua ÷ PME, com as mesmas ocupações: sem carteira, conta própria e auxiliares da família (1º tri/2012 a 3º tri/2015) | 1,34 em média |
| 2. Taxa oficial ÷ parcela das mesmas ocupações na PNAD Contínua (4º tri/2015 a 3º tri/2016) | 0,857 |
| **Fator**: passo 1 × passo 2, em média | **1,148** |

- **Margem**: nos 15 trimestres, o fator foi de 1,121 a 1,173. Com qualquer valor dessa margem, no lugar de 1,148, o índice histórico muda no máximo 0,05 e o de janela móvel, 0,14.
- **O que não dá para conferir**: antes de 2012, supõe-se que a relação entre as duas pesquisas era a mesma.
- **Onde aparece**: em `raw_grupo5_trabalho.csv`, os meses ajustados têm `PME` na coluna `fonte`. Para ter o valor original, divida por 1,148. O fator é `FATOR_PME_PNAD`, no `05_trabalho.R`.
- **Só no índice nacional**: o regional não usa a PME (ver [Como cada região é calculada](#62-como-cada-região-é-calculada)).
- **Tabelas do IBGE**: 2056 (PME), 4097 (ocupações) e 8529 (taxa oficial trimestral).

<br>

#### 3.2.4. Cesta básica: 17 capitais fixas

Os dois indicadores da cesta (preço médio e dispersão entre capitais) usam **sempre as mesmas 17 capitais**, nos índices nacional e regional: Aracaju, Belém, Belo Horizonte, Brasília, Campo Grande, Curitiba, Florianópolis, Fortaleza, Goiânia, João Pessoa, Natal, Porto Alegre, Recife, Rio de Janeiro, Salvador, São Paulo e Vitória.

**Por quê.** As outras dez entraram e saíram da pesquisa. Quando a lista muda, a média muda junto, mesmo que nenhum preço tenha mudado. Em 04/2025, quando elas voltaram, a média de todas as capitais caiu 0,6%, enquanto a das 17 subiu 2,4%.

| Capital | Com dado | Voltou em | Nota do DIEESE |
|---|---|---|---|
| Palmas, Rio Branco e Teresina | 01/2016 a 07/2017 | 04/2025 | [Agosto de 2017](https://www.dieese.org.br/analisecestabasica/2017/201708cestabasica.pdf) |
| Boa Vista, Macapá e Porto Velho | 01/2016 a 08/2017 | 04/2025 | [Agosto de 2017](https://www.dieese.org.br/analisecestabasica/2017/201708cestabasica.pdf) |
| Maceió | 01/2016 a 12/2017 | 04/2025 | [Janeiro de 2018](https://www.dieese.org.br/analisecestabasica/2018/201801cestabasica.pdf) |
| Manaus | 09/2008 a 08/2018 | 04/2025 | [Setembro de 2018](https://www.dieese.org.br/analisecestabasica/2018/201809cestabasica.pdf) |
| Cuiabá | 01/2016 a 08/2018 | 04/2025 | [Setembro de 2018](https://www.dieese.org.br/analisecestabasica/2018/201809cestabasica.pdf) |
| São Luís | 01/2016 a 04/2019 | 04/2025 | [Abril de 2019](https://www.dieese.org.br/analisecestabasica/2019/201904cestabasica.pdf) |

- **O motivo das interrupções** não aparece nessas notas. Em Boa Vista, a [imprensa local](https://www.folhabv.com.br/cotidiano/dieese-cancela-servicos-de-pesquisa-do-valor-da-cesta-basica-em-roraima/) noticiou, em 08/2017, o fim do contrato federal que pagava a logística. A volta veio com a [parceria entre a Conab e o DIEESE](https://pagliacci.dieese.org.br/analisecestabasica/2025/202507cestabasica.pdf).
- **O que se perde**: os estados dessas dez capitais, com 13% da população, ficam sem preço próprio. Desde 04/2025, as dez e as 17 se movem quase juntas (correlação de 0,98).
- **Exceções**: Campo Grande só tem dado desde 10/2012; antes, são 16 capitais. Belo Horizonte e Brasília têm um mês isolado sem dado cada, preenchido por interpolação.
- **Se uma das 17 parar**, a série também para e a rotina avisa, em vez de seguir com uma lista diferente. A lista é `CAPITAIS_CESTA`, em `R/comum/comum.R`.

<br>

#### 3.2.5. Por que 2020 aparece baixo

Mesmo com essas duas séries, a leitura histórica tem o seu **mínimo em 08/2020** (-1,69). De maio a dezembro de 2020, o que mais puxa para baixo é o **crédito**, com a queda no uso do cheque especial e do rotativo do cartão, seguido da **saúde**, porque as internações por álcool e desnutrição também caíram. O trabalho puxa para cima. O índice mede o que chega aos registros: medo, luto e isolamento não aparecem, e parte da queda reflete menos acesso aos serviços, e não menos estresse.

<br>

#### 3.2.6. Séries coletadas, mas fora do índice

| Série | Motivo |
|---|---|
| `nascimentos_maes_adolescentes` | Queda secular quase constante: é tendência demográfica, não sinal conjuntural |
| `requerimentos_pendentes_contagem` | Histórico curto (desde 2023-08) |
| `cadunico_familias_pobreza_pbf` | Redundante com outro indicador da área, `bolsa_familia_familias`: as duas contam quase as mesmas famílias, porque a pobreza no cadastro segue a linha do programa. A correlação é de 0,84 no nível e 0,75 na variação em 12 meses. Com `cadunico_familias_baixa_renda`, é de 0,53 e 0,30 |
| `mei_variacao_mensal` | A Receita cancela CNPJs em massa (ex.: -1,27 milhão em 2018-02), o que derruba a série sem relação com a economia; além disso, o sentido é ambíguo, pois mais MEI pode ser perda de emprego ou formalização |

<br>

#### 3.2.7. Por que não usar as notificações obrigatórias

Autolesão e violência doméstica, registradas no Sinan, têm relação forte com estresse. Ficaram fora desta versão porque uma notificação mede duas coisas ao mesmo tempo: o que aconteceu e o quanto o serviço de saúde registrou.

- **Mais registro não é, necessariamente, mais violência.** Pode ser melhora da vigilância.
- **Na pandemia, o registro caiu.** As notificações de autolesão recuaram 38,8% entre o 1º e o 2º trimestre de 2020 ([Ministério da Saúde](https://www.gov.br/saude/pt-br/centrais-de-conteudo/publicacoes/boletins/epidemiologicos/edicoes/2024/boletim-epidemiologico-volume-55-no-04.pdf)), o que o índice leria como alívio.
- **O preenchimento é irregular.** Em São Paulo, 49% dos registros de autolesão de 2020 tinham o tipo de violência preenchido corretamente ([BEPA](https://periodicos.saude.sp.gov.br/BEPA182/article/download/40945/38729/51984)).
- **Parte do fenômeno já entra** por uma medida mais estável: os óbitos por suicídio.

As duas são candidatas para a versão 2, primeiro como comparação externa.

<br>

### 3.3. Decomposição IEPB-P / IEPB-R

É possível decompor o resultado do IEPB em dois blocos relevantes de análise: Pressão de Custos (IEPB-P) e Risco Social (IEPB-R). No primeiro, constam os indicadores relacionados mais diretamente à pressão econômica: concessão de crédito, pressão de preços e custo de serviços (i.e. energia), infraestrutura (i.e. aluguel) e cesta-básica. No segundo, por sua vez, estão os indicadores relativos a questões sociais: acesso a mercado de trabalho, nível de informalidade, inadimplência, concessão de benefícios e indicadores de saúde.

O bloco e o peso de cada área estão em `config/areas.csv`:

| Bloco | Áreas (peso oficial) | Peso do bloco |
|---|---|---|
| **P** | custo_vida (25%), credito (17,5%), energia_combustiveis (7,5%) | 50% |
| **R** | trabalho_informalidade (15%), inadimplencia (12,5%), beneficios_sociais (12,5%), saude (10%) | 50% |

Cada bloco é a média das suas áreas com os pesos oficiais. **IEPB-P** e **IEPB-R** são padronizados com a **mesma** média e o **mesmo** desvio do índice bruto (não cada um com os seus), de forma que a recomposição `0,5 * iepb_p + 0,5 * iepb_r == iepb_peso_arb` seja exata. O código confere isso a cada execução, para o índice histórico e para a janela móvel, e interrompe se não bater.

**Importante**: essa divisão P/R deve ser tratada como uma *decomposição conceitual com validade de face*, não como um achado estatisticamente provado. O meta-PCA, que deveria servir de embasamento para este split, mostrou-se instável durante a construção do índice. Portanto, esta divisão não tem evidência estatística formal, mas sim base econômica-social para demostrar a decomposição de pressões por grupos explicativos teoricamente relevantes.

<br>

### 3.4. O que o IEPB acrescenta

Até onde foi possível identificar, não há outro índice brasileiro mensal que reúna, em recorte nacional e regional, custo de vida, crédito, inadimplência, trabalho, benefícios sociais, saúde e energia. A contribuição não está em uma técnica nova, mas na integração de fontes públicas dispersas em um sistema aberto, reprodutível e com sensibilidade documentada.

| Índice | O que já faz | Diferença para o IEPB |
|---|---|---|
| [IDC](https://eaesp.fgv.br/producao-intelectual/indice-desconforto-credito-idc), FGVcemif | Desconforto das famílias brasileiras com crédito | Só crédito, sem regiões |
| [IVF](https://blogdoibre.fgv.br/posts/vulnerabilidade-financeira-das-familias-ivf-piora-em-22-dos-27-estados-brasileiros-no-2o-tri), FGV IBRE | Vulnerabilidade financeira nas 27 UFs | Trimestral; sem preços, saúde, benefícios e energia |
| [American](https://americandefault.org/methodology/adi/) e [State Distress Index](https://americandefault.org/methodology/sdi/), EUA | Comparam com o próprio passado e entre estados, com dados abertos | Trimestrais e centrados em finanças e trabalho |
| [Census Well-Being Index](https://www2.census.gov/library/working-papers/2026/demo/sehsd-wp2026-11.pdf), EUA | Mensal, em cinco domínios | Sem regiões; usa também percepção |
| [HOSI](https://github.com/bcorfman/hosi-dashboard), EUA | Mensal, aberto e automático | Sem regiões, benefícios e energia |

O levantamento foi feito em 28/12/2026, com apoio de IA, em português, inglês e espanhol. Não é uma revisão sistemática: não ter encontrado não prova que não exista.

<br>

---

## 4. Construção estatística

### 4.1. Processo básico

1. **Score por área**: média simples dos indicadores padronizados da área, já transformados (nível ou variação anual) e com a polaridade ajustada para que mais seja sempre mais estresse. É a mesma regra no índice histórico e na janela móvel.
2. **Padronização**: dois esquemas paralelos: z-score **histórico** (toda a série) e z-score em **janela móvel de 30 meses** (a qual parte da premissa da existência de um "normal recente", o qual muda após 24-36 meses).
3. **Combinação em índice único**: três métodos calculados em paralelo:
   - **Peso igual**: média simples dos 7 z-scores de área;
   - **Peso arbitrário**: pesos definidos a priori (este é o **método oficial**, usado como `iepb_peso_arb`/`iepb_final`);
   - **Meta-PCA**: PCA sobre os 7 scores de área, usado **apenas como diagnóstico**, nunca como peso oficial.

   Os pesos oficiais estão em `config/areas.csv`.
4. **Robustez**: `cor(peso_igual, peso_arb)` é de 0,99 no índice histórico e 0,96 na janela móvel. Ou seja, o resultado depende pouco da escolha dos pesos.

<br>

### 4.2. Por que a janela móvel é padronizada duas vezes

Na janela móvel, cada **indicador** é comparado com os seus 30 meses mais recentes, e as notas viram a média de cada área e, depois, o índice. No fim, o **índice** é padronizado outra vez, sobre toda a sua série. É intencional:

- **O motivo é a escala.** Uma média de muitas notas varia menos do que cada uma: antes desse passo, o desvio do índice é de 0,38, e a faixa seria "Normal" em 152 dos 186 meses calculados. Na edição de 28/12/2026, por exemplo, o valor de 10/2026 passa de 0,38 para 1,01.
- **O nível quase não muda**, porque a média antes do passo já é próxima de zero.
- **A consequência**: a janela móvel também usa a série inteira, mas só para definir a escala. Por isso, um mês novo pode mudar um pouco os valores passados.
- **A média publicada não é exatamente zero** (0,10 na edição de 28/12/2026), porque a conta usa os meses desde 05/2011, e a série publicada começa em 08/2013.

As notas das áreas não passam por esse segundo passo. O índice regional segue a mesma regra, com a série de cada região desde 12/2015.

<br>

### 4.3. Por que média simples, e não PCA, em cada área

Até 12/2026, o score histórico de cada área era o primeiro componente de uma PCA. O método foi trocado porque a PCA escolhia, em algumas áreas, um sentido contrário ao teórico:

- **O caso da informalidade**: ela entrava com loading de -0,58, ou seja, mais informalidade *reduzia* o estresse.
- **A causa**: os quatro indicadores de trabalho usados até então não andavam juntos. O primeiro componente explicava 31% da variância e o segundo, 30%, de modo que a direção escolhida era quase arbitrária. Quem desempatava era a pandemia: em 04/2020 a razão entre desligamentos e admissões disparou, enquanto a informalidade caiu, provavelmente porque os informais perderam o trabalho primeiro.
- **Tirar a informalidade não resolveria**: sem 2020 e 2021, o sinal dela se corrigia, mas o das demissões se invertia.
- **Com a subutilização**, incluída depois, o sinal da informalidade se corrige, mas o das demissões e o da rotatividade ficam invertidos. A PCA continua inadequada.

A média simples respeita o sinal definido para cada indicador e iguala o método do índice histórico ao da janela móvel, que já a usava. A PCA continua sendo calculada como diagnóstico (`iepb_diagnostico_pca.csv` e `iepb_loadings_pca.csv`). Para voltar ao método anterior, use `metodo_area: pca` em `config/pipeline.yml`.

<br>

### 4.4. Transformações (nível vs. variação anual)

Regra geral aplicada: séries cuja **variação** carrega sinal cíclico relevante (ex.: `suicidio`, cujos picos de aceleração variam de fato ao longo do tempo) usam variação anual (YoY). Séries cuja variação é praticamente constante e não-informativa (ex.: `nascimentos_maes_adolescentes`, queda secular de taxa quase fixa) foram excluídas do índice por esse motivo. Séries que já são razão/percentual (ex.: `pnad_taxa_informalidade`) usam **nível direto**, não YoY — aplicar variação percentual sobre uma razão já normalizada tem sensibilidade não-linear ao nível de base, o que foi investigado e evitado.

<br>

### 4.5. Meses sem dado e meses com problema na fonte

- **Lacunas no meio da série** são interpoladas com sazonalidade (`forecast::na.interp`). Hoje são duas entre os indicadores do índice, ambas sem dado na própria fonte: CadÚnico em 2025-04 e gás de cozinha em 2020-09.
- **Meses finais ainda não publicados** são projetados por SARIMA. O último mês do índice é o mais recente em que ao menos 70% das séries têm dado observado (`cobertura_minima`).
- **Meses com problema conhecido** ficam em `config/excecoes_dados.csv`, com o motivo. São anulados e interpolados:

| Série | Período | Por quê |
|---|---|---|
| `bolsa_familia_valor` | 2020-04 a 2020-12 e 2021-04 a 2021-10 | O Auxílio Emergencial substituiu o benefício para a maioria das famílias, e só o resíduo aparece (de R$ 2,5 bi para R$ 0,1 bi). A interpolação estima quanto teria sido o Bolsa Família |
| `energia_suspensoes` | 2020-04 a 2021-09 | Cortes proibidos ou restritos na pandemia. A queda foi real, mas zeraria a base de comparação, e a volta ao normal pareceria uma explosão |
| `caged_demissao_sjc` e `caged_rotatividade_ratio` | 2011-03 | O arquivo do mês está corrompido no site do Ministério do Trabalho, e só parte dele pode ser lida. Anterior ao índice publicado; afeta só a janela móvel |
| `mei_variacao_mensal` | 2018-02, 2024-01, 2025-01 e 2026-01 | Cancelamento em massa de CNPJs (série fora do índice) |

A coluna `pct_estimado` do arquivo final informa, em cada mês, quanto do índice é interpolado ou projetado.

<br>

### 4.6. Fontes com número variável de informantes

As **suspensões** e a **inadimplência de energia** vêm de distribuidoras que entram e saem da base: 12 informavam no fim de 2013, 95 no início de 2014. Agregar todas faria a entrada de empresas parecer uma mudança real: os cortes subiriam cerca de 500%, e a inadimplência cairia de 26% para 21%, quando entre as mesmas empresas ela subiu. Por isso as duas séries são **encadeadas**: cada mês é comparado ao mesmo mês do ano anterior só entre as distribuidoras presentes nos dois. O nível de 2014 é o observado, e os demais anos são calculados a partir dele.

*Limitação*: até 2014, a comparação se apoia em poucas empresas (4 a 17).

Taxas de inadimplência acima de 100% são descartadas como erro da fonte (há um caso: Celesc em 2020-06, com 990,93%).

Os meses finais em que menos de 80% das distribuidoras já informaram ficam de fora até completar.

<br>

### 4.7. Percentil empírico e faixas de score

O z-score final (tanto o global quanto o de janela móvel) varia, na grande maioria dos meses, entre -2 e +2, o que tem baixo poder de comunicação para público amplo, se comparado a escalas como Gini (0 a ~1) ou MPI-LA (0 a 1). Para tal, foram adotadas duas estratégias de comunicação para ampliar a compreensão dos resultados obtidos.
- Construção de **percentil empírico** (`ecdf()`, sem suposição de forma) em vez da CDF normal (`Φ(z)`), que assumiria unimodalidade
- Elaboração de **faixas de score** a partir de cortes fixos em z, sendo inspirada no SPI (*Standardized Precipitation Index*), o índice padronizado de precipitação de McKee, Doesken e Kleist (1993), recomendado pela Organização Meteorológica Mundial ([guia do SPI](https://digitalcommons.unl.edu/droughtfacpub/209/)). Os cortes daqui são próprios do IEPB

| z-score | Faixa |
|---|---|
| menor que -1,5 | Muito baixo |
| de -1,5 a menos de -0,5 | Baixo |
| de -0,5 a menos de 0,5 | Normal |
| de 0,5 a menos de 1,5 | Elevado |
| 1,5 ou mais | Crítico |

<br>

### 4.8. Produto final

O output, para além dos gráficos, é um CSV chamado `iepb_final.csv`, que contém as seguintes colunas:

| **Nome** | **Significado** | **Destaque** |
|---|---|---|
| `data` | Safra analisada | *Coluna relevante* |
| ——————— | **GRUPO A1:** z-score geral | ——————— |
| `iepb_peso_igual` | IEPB com pesos iguais. Z-score sobre período total | -- |
| `iepb_peso_arb` | IEPB com pesos arbitrários. Z-score sobre período total | *Coluna relevante* |
| `iepb_meta_pca` | IEPB com pesos por meta-PCA. Z-score sobre período total | *Uso diagnóstico* |
| ——————— | **GRUPO B1:** médias móveis (z-score geral) | ——————— |
| `iepb_peso_igual_mm3` | Média móvel de 3 meses de `iepb_peso_igual` | -- |
| `iepb_peso_igual_mm6` | Média móvel de 6 meses de `iepb_peso_igual` | -- |
| `iepb_peso_arb_mm3` | Média móvel de 3 meses de `iepb_peso_arb` | -- |
| `iepb_peso_arb_mm6` | Média móvel de 6 meses de `iepb_peso_arb` | -- |
| `iepb_meta_pca_mm3` | Média móvel de 3 meses de `iepb_meta_pca` | -- |
| `iepb_meta_pca_mm6` | Média móvel de 6 meses de `iepb_meta_pca` | -- |
| ——————— | **GRUPO A2:** z-score em janela | ——————— |
| `iepb_peso_igual_zm` | IEPB com pesos iguais. Z-score sobre janela móvel de NN meses | -- |
| `iepb_peso_arb_zm` | IEPB com pesos arbitrários. Z-score sobre janela móvel de NN meses | *Coluna relevante* |
| `iepb_meta_pca_zm` | IEPB com pesos por meta-PCA. Z-score sobre janela móvel de NN meses | -- |
| ——————— | **GRUPO C1:** decomposições (z-score geral) | ——————— |
| `iepb_p` | IEPB - Pressão de Custo (componente do `iepb_peso_arb`) | *Coluna relevante* |
| `iepb_r` | IEPB - Risco Social (componente do `iepb_peso_arb`) | *Coluna relevante* |
| `iepb_p_mm3` | Média móvel de 3 meses de `iepb_p` | -- |
| `iepb_r_mm3` | Média móvel de 3 meses de `iepb_r` | -- |
| `iepb_p_mm6` | Média móvel de 6 meses de `iepb_p` | -- |
| `iepb_r_mm6` | Média móvel de 6 meses de `iepb_r` | -- |
| `iepb_percentil` | Percentil empírico de `iepb_peso_arb` em relação ao período total | -- |
| `iepb_faixa` | Faixa do z-score `iepb_peso_arb` em relação ao período total | *Coluna relevante* |
| ——————— | **GRUPO C2:** decomposições (z-score em janela) | ——————— |
| `iepb_p_zm` | IEPB - Pressão de Custo (componente do `iepb_peso_arb_zm`) | *Coluna relevante* |
| `iepb_r_zm` | IEPB - Risco Social (componente do `iepb_peso_arb_zm`) | *Coluna relevante* |
| `iepb_percentil_zm` | Percentil empírico de `iepb_peso_arb_zm` em relação à janela móvel de NN meses | -- |
| `iepb_faixa_zm` | Faixa do z-score `iepb_peso_arb_zm` em relação à janela móvel de NN meses | *Coluna relevante* |
| ——————— | **GRUPO D:** qualidade do dado | ——————— |
| `pct_estimado` | % dos indicadores do índice sem dado observado no mês (interpolados ou projetados) | *Coluna relevante* |

Para uso final, recomendam-se os indicadores abaixo:
- O indicador de janela completa (`iepb_peso_arb`) narra a situação observada em relação a todo o período coberto, comparando períodos entre si de forma absoluta.
- O indicador de janela móvel (`iepb_peso_arb_zm`) narra a situação percebida comparando conjuntura relevante, dando mais ênfase a momentos críticos conjunturais.
- A coluna `pct_estimado`, para saber quanto do mês é estimativa antes de tirar conclusões dele.
- Os respectivos sub-indicadores (`iepb_r`, `iepb_p`, `iepb_r_zm` e `iepb_p_zm`) que facilitam a avaliação conjuntural conjunta das duas áreas socioeconômicas.
- Os resultados por faixa (`iepb_faixa` e `iepb_faixa_zm`) que permitem observar a percepção categórica do nível de estresse percebido em cada safra.

Sugere-se a utilização conjunta dos indicadores de janela completa e de janela móvel, pois cada um compensa o ponto cego do outro: o indicador de janela completa dilui choques passados frente a eventos futuros de maior magnitude absoluta (um choque forte em termos absolutos, mas comparativamente pequeno perto de crises maiores ocorridas depois, aparece esmaecido no z-score histórico); o indicador de janela móvel, por sua vez, pode "normalizar" choques que se prolongam além da própria janela de referência, passando a tratar como normal aquilo que já dura tempo suficiente para ser absorvido na régua de comparação local. Não são duas leituras redundantes do mesmo fenômeno, mas dois instrumentos com vieses opostos e complementares: de um lado, o histórico é a leitura correta para comparar magnitude de estresse entre períodos distantes; de outro, a janela móvel é a leitura correta para captar a conjuntura tal como vivida no momento, sem o benefício retrospectivo de saber que choques maiores viriam depois.

**Importante:** Por *default*, a janela móvel tem tamanho de 30 meses. Este valor pode ser alterado no campo `janela_movel_meses` do arquivo `config/pipeline.yml`, para refletir a análise de janela desejada; recomenda-se utilizar janelas de no mínimo 24 e no máximo 36 meses, para capturar efeitos conjunturais se propagando e dissipando no médio-prazo. Valores muito baixos deixam a janela mais cega se ocorrerem eventos de maior duração, enquanto valores muito altos deixam a janela mais próxima do indicador global.

<br>

### 4.9. Revisão de meses já publicados

O índice histórico é padronizado sobre toda a série, então **cada mês novo altera um pouco os anteriores**. Por isso cada edição diferente é guardada em `data/edicoes/`, e o relatório de cada execução mostra o tamanho da revisão. Ao citar um valor, informe a data da edição. A janela móvel é bem menos sujeita a isso.

<br>

---

## 5. Validação externa

Feita em `10_validacao.R`, separado de `11_visualizacao.R`.

Um índice de estresse deveria se mover **contra** a atividade econômica e **junto** com o pessimismo do consumidor. Correlações até 2026-10:

| Comparador | Esperado | Histórico | Janela móvel |
|---|---|---|---|
| **IBC-Br**, nível (BCB, série 24363) | negativo | 0,30 | -0,22 |
| **IBC-Br**, variação em 12 meses | negativo | 0,37 | -0,12 |
| **ICC invertido** (Fecomercio-SP, BCB série 4393) | positivo | -0,13 | **0,39** |

- **Janela móvel**: tem os sinais esperados, embora as correlações sejam fracas a moderadas. É a versão mais indicada para leituras de conjuntura.
- **Índice histórico**: os sinais são contrários ao esperado. Ele não deve ser apresentado como validado por esses comparadores; seu uso é comparar a magnitude do estresse entre períodos.
- **Antecipação**: a correlação cruzada com o IBC-Br não tem pico definido entre -12 e +12 meses, então não há evidência de que o IEPB antecipe a atividade econômica.

<br>

---

## 6. Índice regional

O IEPB também é calculado para **nove regiões econômicas**, com as mesmas 7 áreas, 39 indicadores (quatro deles substituídos) e os mesmos pesos do nacional. Resultados na página **[Regiões](https://dpierf.github.io/IEPB/regional.html)**.

Cada região é comparada **com o próprio histórico**. Um valor alto quer dizer "acima do normal desta região", e não "pior que as outras". Por isso, as regiões não somam o índice nacional. Para compará-las entre si, ver [Contrastes entre as regiões](#8-contrastes-entre-as-regiões).

<br>

### 6.1. As regiões

| Região | UFs |
|---|---|
| Amazônia | AC, AM, AP, PA, RO, RR |
| Cerrado Central | DF, GO, MS, MT, TO |
| Nordeste Setentrional | CE, MA, PI |
| Nordeste Oriental | AL, PB, PE, RN |
| Nordeste Meridional | BA, SE |
| Minas Gerais | MG |
| Sudeste Atlântico | ES, RJ |
| São Paulo | SP |
| Sul | PR, RS, SC |

A divisão é uma adaptação própria, com estados inteiros, e fica em `config/regioes.csv`. Inspira-se nas áreas de influência dos polos econômicos de [Lemos et al. (2003)](https://doi.org/10.1590/S0101-41612003000400003) e, quanto ao Tocantins no Centro-Oeste, na regionalização de Santos e Silveira, como apresentada em [Silveira (2007)](https://www.ub.edu/geocrit/sn/sn-244.htm). No estudo original, as áreas de influência cortam estados: o Triângulo Mineiro e o Mato Grosso do Sul, por exemplo, ficam com São Paulo.

**Por que regiões, e não estados.** Em estados pequenos, há poucos casos por mês, e o ruído encobre o sinal. Num teste com os dados de saúde, feito antes da soma da Covid-19, a confiabilidade do score (1 = só sinal, 0 = só ruído de contagem) ia de 0,50 a 0,86 entre as UFs, mês a mês, e só 10 das 27 passavam de 0,7. Nas nove regiões, com a média de 3 meses, a menor é 0,82.

**A divisão faz sentido nos dados?** Descontado o movimento nacional, as demissões de UFs da mesma região andam mais juntas do que em grupos sorteados (correlação média de 0,24 contra 0,06; p = 0,001) e mais do que nas cinco macrorregiões do IBGE (0,17). Há exceções: Rio de Janeiro com Espírito Santo e Bahia com Sergipe não andam juntos no emprego.

<br>

### 6.2. Como cada região é calculada

| Tipo de dado | Regra |
|---|---|
| Contagens e valores (internações, óbitos, famílias, demissões) | Soma das UFs |
| Razões e percentuais (inadimplência, rotatividade, informalidade, subutilização) | Soma dos numeradores dividida pela soma dos denominadores |
| Inadimplência de energia | Média das distribuidoras, ponderada pelos consumidores na região e encadeada entre as mesmas empresas |
| Suspensões de energia | Soma encadeada; a distribuidora que atende duas regiões é repartida pelos consumidores |
| Cesta, aluguel, alimentos e gás | Média das UFs, ponderada pela população |

Nunca se usa a média simples das taxas das UFs. Depois disso, o método é o do nacional, com três diferenças:

- **Média de 3 meses.** Cada série é a média dos três últimos meses, antes da variação anual e da padronização, para reduzir o ruído. O índice nacional não usa essa média e, por isso, oscila mais.
- **PNAD trimestral.** Por UF, rendimento, informalidade e subutilização só existem por trimestre. Cada trimestre vai para o seu mês central, e os meses entre dois trimestres são interpolados. Essas três séries não passam pela média de 3 meses.
- **Início em 12/2015.** A taxa de informalidade por UF começa no 4º trimestre de 2015. Antes disso, para os cálculos que olham para trás, ela é aproximada pela parcela de trabalhadores sem carteira, por conta própria e auxiliares familiares, ajustada ao primeiro ano com taxa oficial.

As duas leituras são mantidas: **histórica** (toda a série da região) e **janela móvel** (os mesmos 30 meses do nacional).

<br>

### 6.3. Indicadores trocados

Quatro indicadores nacionais não existem por região. São substituídos, com o mesmo peso:

| Nacional | Regional | Correlação* | Por quê |
|---|---|---|---|
| Salário mínimo necessário / nominal | Cesta básica da região / rendimento médio do trabalho na região | 0,95 | O salário necessário só existe para o país. A troca mede o poder de compra de quem vive na região |
| Comprometimento de renda | Parcelas a vencer em 90 dias (SCR), por mês / massa de rendimento | 0,95 | Quanto da renda já está prometido a dívidas |
| Juros do cartão rotativo | Juro nacional x saldo do rotativo / massa de rendimento | 0,88 | Não há juro por UF. Varia entre regiões só o peso dessa dívida na renda |
| Dispersão da cesta entre capitais | **Inflação de alimentos no domicílio em 12 meses (INPC)** | 0,35 | Ver abaixo |

\* Entre o indicador oficial e o substituto calculado para o país inteiro, na leitura histórica.

**A dispersão da cesta foi trocada por outro conceito, de propósito.** Ela mede a diferença de preço entre capitais, o que não existe dentro de uma região que às vezes só tem uma. No nacional, ela acompanha em boa parte o próprio nível da cesta (correlação de 0,78), então copiá-la acrescentaria pouco. A inflação de alimentos completa o que o nível não mostra: a cesta diz se a comida **está cara**; a inflação diz se ela **está encarecendo rápido**.

As demais séries de crédito e inadimplência vêm do SCR, por UF e modalidade, no lugar das séries nacionais do SGS. Duas são aproximações fracas: o consignado de aposentados (0,44 com a série do INSS) e o saldo de crédito pessoal no lugar das concessões (0,55). O auxílio-doença vem dos microdados de benefícios concedidos do INSS, que diferem do boletim nacional em seis meses isolados.

<br>

### 6.4. Difusão: o estresse está espalhado ou concentrado?

A página [Regiões](https://dpierf.github.io/IEPB/regional.html) mostra, mês a mês, **quantas das nove regiões estão em cada faixa**, de muito baixo a crítico. A linha por cima é o Brasil espelho, com eixo próprio, fixo de -3 a 3. As faixas são as da própria região: a coluna diz quantas estão acima ou abaixo do normal **delas**.

Na leitura histórica, o estresse alto é quase sempre de poucas regiões ou de todas. Em 131 meses (12/2015 a 10/2026), 0 ou 1 região estava em elevado ou crítico em 91; de 2 a 7, em 13; e 8 ou 9, em 27. As grandes ondas são nacionais, e os meses intermediários mostram um estresse que ainda não se espalhou ou que está recuando. A difusão acompanha o índice, mas não o antecipa.

<br>

### 6.5. Validação: o "Brasil espelho"

O script `16_regional_validacao.R` refaz o índice do país com as regras e os substitutos regionais e o compara ao nacional, tratado com a mesma média de 3 meses. Assim se separa o que muda por causa do método do que muda por causa da região.

| | Histórico | Janela móvel |
|---|---|---|
| **IEPB** | **0,96** | **0,95** |
| Saúde, benefícios, inadimplência e trabalho | 1,00 | 0,99 a 1,00 |
| Energia | 0,96 | 0,90 |
| Custo de vida | 0,94 | 0,95 |
| Crédito | 0,91 | 0,87 |

Correlações de 12/2015 a 10/2026. Se a do índice cair abaixo de 0,85, a edição nova não é publicada.

<br>

### 6.6. Um download só para os dois índices

Os arquivos grandes do SCR (cerca de 150 a 180 MB por ano) e do CAGED (cerca de 50 MB por mês) são baixados uma única vez. O `02` e o `05` fazem a conta nacional como sempre e, com o mesmo arquivo aberto, guardam em cache os totais por UF, que o `13` aproveita. Se essa parte extra falhar, a coleta nacional continua. No CAGED, o `13` confere se a soma das UFs é igual ao total nacional.

<br>

### 6.7. O regional não trava o nacional

Os scripts 13 a 17 rodam **depois** do índice nacional, quando `rodar_regional: true`. Se uma fonte por UF ou uma etapa falhar, o nacional sai normalmente, e **toda a edição regional anterior é mantida**, com um aviso no relatório e no pull request. O mesmo vale se o índice regional terminasse antes do último mês já publicado. A rotina mensal do GitHub atualiza os dois.

<br>

### 6.8. Limitações do índice regional

- **Custo de vida na Amazônia e no Nordeste Setentrional** depende de uma única capital com série contínua de cesta básica: Belém e Fortaleza. Manaus, por exemplo, ficou sem pesquisa de 09/2018 a 03/2025 ([detalhes](#324-cesta-básica-17-capitais-fixas)).
- **Energia no Norte e no Nordeste**: várias distribuidoras deixaram de informar à ANEEL a partir de 07/2018, algumas até 2023. Elas continuaram operando, com o mesmo CNPJ; os meses faltam na própria base. São interpolados, e testes com regiões completas indicam erro médio de 4 a 7 pontos percentuais na inadimplência. A área de energia dessas regiões não deve ser lida isoladamente nesses meses; no índice, o efeito médio é de até 0,08.
- **Local do registro**: a UF das internações é a do atendimento, e a dos benefícios do INSS, a da agência. Os óbitos são por residência.
- **Benefícios indeferidos no Distrito Federal**: o DF tinha 1,5% dos indeferidos do país em 2016-2017 e passou a ter de 8% a 16% por ano desde 2019, muito acima do que a população explicaria. A causa provável é o registro centralizado: nos arquivos recentes, há no DF unidades como a "APS de Automatização de Processos". O INSS não informa o estado de origem desses pedidos.
  - **Cerrado Central**: os indeferidos somam só GO, MS, MT e TO, em toda a série. O índice muda 0,04 em média e 0,17 no máximo. O Brasil espelho mantém o DF, porque o total do país não depende do local do registro.
  - **Outras regiões**: podem ter indeferidos a menos, e isso não é corrigido, porque qualquer divisão seria arbitrária. Em duas simulações, uma devolvendo os pedidos em proporção e outra mantendo a parte de cada região em 2016-2017, a diferença máxima foi de 0,03 e 0,13.
- **Auxílio-doença no Distrito Federal em 2020**: de maio a dezembro de 2020, o DF registrou de 9% a 15% das concessões do país, contra cerca de 2% antes e depois. A série não foi alterada. Sem o DF, o índice do Cerrado Central mudaria até 0,20 em meados de 2020 e 0,03 em 10/2026.
- **Rendimento, informalidade e subutilização** vêm de amostra e oscilam mais nas regiões menores.
- **Bolsa Família** quase não diferencia as regiões (correlação de 0,98 com o país), porque cada uma é comparada consigo mesma e as mudanças do programa são nacionais.
- **Choques locais**: o score de saúde não reagiu às enchentes de 2024 no Rio Grande do Sul nem ao apagão de 2020 no Amapá.
- Os consumidores de 12 distribuidoras extintas foram estimados em ordem de grandeza (`data/raw/uf_distribuidoras.csv`).

<br>

### 6.9. Fontes e citação

Os totais por UF ficam em `data/raw/uf_*.csv`. A cesta básica por capital é do **DIEESE** e fica só no cache local; aqui são publicadas as razões calculadas com ela. As condições de cada fonte estão em [Licenças, fontes e citação](#16-licenças-fontes-e-citação).

<br>

---

## 7. Contribuição de cada região

A seção "Quem puxou a mudança?", na página [Regiões](https://dpierf.github.io/IEPB/regional.html), divide a **variação do índice do país em 12 meses** entre as nove regiões. A soma das partes é exatamente a variação do total.

<br>

### 7.1. Por que não basta somar os índices regionais

Cada índice regional tem a sua própria régua: compara a região com o passado dela. Somados, eles não formam o índice do país. O que se pode dividir é **cada indicador**, antes de virar nota, porque o valor do país é a soma dos valores das regiões, cada uma com o seu peso.

O país aqui é o **Brasil espelho**, calculado com as regras e os substitutos regionais. Ele acompanha o índice oficial, mas não é igual. Na variação em 12 meses, a correlação entre os dois é de 0,95 (o oficial com a mesma média de 3 meses); a diferença pode ser relevante em alguns meses. A maior é a de 09/2017 (-2,04 no espelho e -1,08 no oficial).

<br>

### 7.2. O cálculo, passo a passo

**1. Peso da região em cada indicador.** É a parte dela no que está por trás do número do país:

| Tipo de indicador | Peso da região |
|---|---|
| Taxas e razões (inadimplência, informalidade, subutilização, comprometimento, rotatividade) | Parte dela no denominador: carteira de crédito, ocupados, força de trabalho ampliada, massa de rendimento, admissões |
| Contagens e valores em variação anual (demissões, benefícios, internações, óbitos, saldos) | Parte dela no total de 12 meses antes |
| Preços (cesta, aluguel, alimentos) | População. No gás, população vezes o preço de 12 meses antes. Na cesta sobre a renda, população vezes a renda por ocupado |
| Inadimplência de energia | Consumidores |

**2. A nota do país dividida.** Para o indicador $i$, no mês $t$, com $w$ o peso da região $r$, $x$ o valor dela (já transformado e com o sinal), e $\mu_i$ e $\sigma_i$ a média e o desvio **do país**:

$$z_{i,t} = \frac{X_{i,t} - \mu_i}{\sigma_i} = \sum_{r} w_{r,i,t}\,\frac{x_{r,i,t} - \mu_i}{\sigma_i}$$

**3. Do indicador ao índice.** O resto da conta só soma e multiplica por números que não dependem da região: média simples dos $n_a$ indicadores da área, divisão pelo desvio da área ($s_a$), peso oficial da área ($P_a$) e divisão pelo desvio do índice ($S$). A divisão por região se mantém até o fim:

$$C_{r,t} = \sum_{a} \frac{P_a}{n_a\, s_a\, S} \sum_{i \in a} w_{r,i,t}\,\frac{x_{r,i,t} - \mu_i}{\sigma_i}, \qquad \sum_r C_{r,t} = \text{índice do país}$$

**4. A variação.** O que a página mostra é $C_{r,t} - C_{r,t-12}$. Assim, uma região com um problema antigo não "contribui" todo mês só por tê-lo: conta o que mudou.

**Exemplo.** Se uma região tem 25% dos ocupados do país e a informalidade dela sobe 2 pontos, a do país sobe 0,5 ponto por causa dela.

<br>

### 7.3. O ajuste

Nem todo indicador fecha com exatidão. Os de energia são encadeados, os meses finais são estimados em separado para cada região e para o país, e os indeferidos do DF contam no país, mas em nenhuma região. A sobra é repartida entre as regiões com os mesmos pesos. Ela equivale a 6% do tamanho médio das contribuições (edição de 28/12/2026). Se passar de 10%, ou se a soma não fechar com o índice, a edição nova não é publicada.

<br>

### 7.4. O traço: o esperado pelo tamanho

Regiões maiores pesam mais. A população explica cerca de 85% das diferenças entre as contribuições. O traço em cada barra mostra quanto caberia à região se a variação do país fosse repartida só pela população: o que interessa é **passar do traço ou ficar aquém**.

<br>

### 7.5. O que levar em conta

- A contribuição diz **onde a mudança apareceu**, e não o que a causou.
- Valores de até **0,02** são do tamanho do ajuste e não sustentam conclusão. Em meses de variação pequena, como 10/2026 (+0,04 no total), isso vale para boa parte das regiões.
- Só existe na leitura **histórica**. Na janela móvel, a régua muda a cada mês, e a divisão não seria comparável.
- Os meses recentes são preliminares, como no índice.

O `19_contribuicao.R` grava `regional_contribuicao.csv`, com a contribuição e a variação em 12 meses por região e área.

<br>

---

## 8. Contrastes entre as regiões

A página **[Contrastes](https://dpierf.github.io/IEPB/contrastes.html)** mostra **cada região diante do Brasil e das demais, no mesmo mês**. É uma leitura à parte, porque o índice regional não serve para ordenar regiões:

| | Pergunta | Compara com |
|---|---|---|
| Índice regional | A região está pior que o normal dela? | O próprio histórico |
| Contrastes | A região está pior que as outras? | O Brasil, no mesmo mês |

As respostas podem ser opostas. Em 10/2026, o Sul tinha o maior índice regional na leitura histórica e o menor contraste: estava acima da sua própria média, mas ainda em situação melhor que as outras.

<br>

### 8.1. Como é calculado

1. **Taxas.** O que é contagem ou valor vira taxa, com um denominador que faça sentido (tabela abaixo), e cada série é a média de 12 meses, que tira o efeito da época do ano.
2. **Nota.** É a diferença entre a região e o Brasil, dividida pelo desvio típico entre as regiões. Esse desvio é a média de todos os meses desde 12/2015, então a régua não muda com o tempo. Zero é o Brasil.
3. **Áreas e pesos.** Média simples dos indicadores em cada área e os mesmos pesos do índice nacional (`config/areas.csv`).
4. **Fonte atrasada.** Vale o último valor conhecido, sem projeção. Mortalidade e suicídio são os mais atrasados. Os denominadores trimestrais e anuais do IBGE também repetem o último período.

| Indicador | Dividido por | Fonte do denominador |
|---|---|---|
| Internações, óbitos, Bolsa Família, BPC, CadÚnico, massa de rendimento | População | IBGE, tabela 6579 |
| Demissões sem justa causa | Empregados do setor privado com carteira | PNAD Contínua, tabela 4097 |
| Auxílio-doença | Contribuintes da previdência | PNAD Contínua, tabela 5947 |
| Crédito pessoal | Massa de rendimento do trabalho | PNAD Contínua, tabela 6474 |
| Consignado de aposentados | Renda de aposentadorias e pensões | PNAD Contínua anual, tabelas 7426 e 7437 |
| Cortes de energia | Consumidores | `uf_distribuidoras.csv` |

<br>

### 8.2. Os oito indicadores que ficam fora

Entram 31 dos 39 indicadores, listados em `config/contrastes.csv`. Comparada consigo mesma, uma região quase não sofre com diferenças permanentes, como ter mais bancos ou mais hospitais. Comparada com outra, sofre, e em alguns indicadores "mais" não quer dizer "pior":

| Fica fora | Por quê |
|---|---|
| Saldo do cheque especial | Mede também acesso a banco, mesmo dividido pela renda |
| Saldo do rotativo do cartão | Já entra no peso dos juros, calculado com o rotativo sobre a renda |
| CadÚnico acima de meio salário mínimo | Mede também o alcance do cadastro |
| Benefícios indeferidos | O registro está concentrado no DF (ver limitações do índice regional) |
| Internações por álcool | Vão de 1 por milhão de habitantes na Amazônia a 37 no Sul, provável efeito da oferta de leitos |
| Aluguel | Só há a variação do preço por região, e não o nível |
| Alimentos em 12 meses | Também mede a alta, e não o nível, que a cesta básica já mostra |
| Inadimplência de energia | Foi de 24% a 56% entre as regiões, na média de 12 meses até 10/2026, diferença que pode vir da forma de informar de cada distribuidora |

O peso de quem sai se divide entre os que ficam na mesma área.

**Dois casos no limite.** O crédito pessoal e o consignado de aposentados continuam, divididos pela renda, mas também podem refletir acesso a banco. Sem os dois, em 10/2026, a ordem das nove regiões seria a mesma, e só o Cerrado Central mudaria de grupo (de 0,16 para 0,09, "perto do Brasil"). Foram mantidos porque, sem eles, a área de crédito ficaria com dois indicadores.

<br>

### 8.3. O traço: até onde os pesos mudam o resultado

Os pesos das áreas são uma escolha. Para medir o quanto ela importa, o peso de cada área é sorteado entre a metade e o dobro do oficial, 10 mil vezes. O traço em cada barra cobre os 90% centrais dos resultados e define os três grupos:

- **mais estresse que o Brasil**: o traço inteiro fica acima de zero;
- **perto do Brasil**: o traço cruza o zero;
- **menos estresse que o Brasil**: o traço inteiro fica abaixo de zero.

O traço só trata dos pesos. Ele não inclui o erro das pesquisas por amostra nem a escolha dos indicadores. Em 10/2026, a ordem quase não mudou com o peso do custo de vida entre 0% e 40%: as três primeiras e Minas Gerais (6º) ficaram onde estavam, Cerrado Central e Nordeste Oriental trocaram entre si, e São Paulo, Sudeste Atlântico e Sul também.

<br>

### 8.4. O que levar em conta

- A comparação reflete, em boa parte, **desigualdades antigas**, e muda devagar.
- **Benefícios sociais**: mais famílias atendidas contam como mais estresse, como no índice nacional, porque indicam mais gente que precisa de proteção. Não é uma avaliação dos programas.
- **Internações** dependem também de haver hospital. A mortalidade infantil evitável está dividida pela população total, e não pelos nascimentos.
- **Cortes de energia**: a distribuidora do DF informa zero, o que reduz um pouco o valor do Cerrado Central.
- **Custo de vida** se apoia em um só preço, o da cesta básica, medido nas capitais e comparado ao salário mínimo e à renda.
- Os grupos no limite podem mudar com uma revisão pequena dos dados. Em 10/2026, é o caso do Nordeste Oriental e do Cerrado Central, cujos traços começam em 0,02.

O `18_contrastes.R` roda depois do regional. Se falhar, os índices nacional e regional saem normalmente, e a página fica na edição anterior. O mapa (`docs/mapa_regioes.js`) vem da malha de estados do IBGE e só precisa ser refeito, com `R/gerar_mapa_regioes.R`, se `config/regioes.csv` mudar.

<br>

---

## 9. Estrutura de pastas do projeto
```
IEPB/
├── IEPB.Rproj                      # cria a 'âncora' do projeto para RStudio/here/renv
├── .Rprofile                       # ativa o renv automaticamente ao abrir o projeto
├── .here                           # âncora explícita para here::here()
├── .renvignore                     # pastas que o renv não precisa escanear
├── .gitignore
├── LICENSE                         # GPL 3.0 (código)
├── LICENSE-DADOS.txt               # ODbL 1.0 (dados)
├── LICENSE-TEXTOS.txt              # CC BY-SA 4.0 (textos e gráficos)
├── CITATION.cff                    # como citar, para o GitHub e programas de referência
├── renv.lock                       # manifesto de dependências (versões exatas)
├── renv/
│   ├── activate.R
│   ├── settings.json
│   └── library/                    # NÃO versionado
├── .github/                        # rotina mensal e teste de acesso às fontes (GitHub Actions)
├── config/
│   ├── pipeline.yml                # interface de parametrização do pipeline
│   ├── indicadores.csv             # cadastro das séries: área, fonte, código, transformação, polaridade, uso na PCA, defasagem normal
│   ├── areas.csv                   # peso oficial e bloco (P/R) de cada área
│   ├── regioes.csv                 # as 27 UFs e as 9 regiões do índice regional
│   ├── contrastes.csv              # indicadores, denominadores e unidades da página Contrastes
│   ├── catalogo_series.csv         # descrição, fonte, licença e link de cada série de entrada
│   ├── beps_catalogo.csv           # links do BEPS (Previdência), atualizado automaticamente
│   ├── indeferidos_catalogo.csv    # links de benefícios indeferidos (INSS), atualizado automaticamente
│   ├── pendentes_catalogo.csv      # links de requerimentos pendentes (INSS), atualizado automaticamente
│   ├── concedidos_catalogo.csv     # links de benefícios concedidos (INSS), só para o índice regional, atualizado automaticamente
│   ├── excecoes_dados.csv          # meses com problema na fonte, tratados como faltantes no 08 (série, período, motivo)
│   └── icsap_cids.csv              # CIDs de causas evitáveis (ICSAP) para 04_saude.R
├── data/
│   ├── catalogo.csv                # versionado: catálogo das séries de entrada, com o período de cada uma
│   ├── raw/                        # versionado: raw_*.csv (totais nacionais, um por grupo) e uf_*.csv (totais por UF)
│   │   └── input/                  # NÃO versionado: cache .rds por script
│   │       ├── 02_inadimplencia/
│   │       ├── 03_beneficios/
│   │       ├── 04_saude/
│   │       ├── 05_trabalho/
│   │       ├── 06_servicos/
│   │       ├── 07_custos/
│   │       ├── 10_validacao/       # última coleta dos comparadores (ICC e IBC-Br)
│   │       └── 13_uf/              # cesta básica por capital (DIEESE) e indicadores regionais transformados
│   ├── edicoes/                    # versionado: uma cópia do iepb_final.csv a cada edição diferente da anterior
│   └── processed/                  # versionado: CSVs finais (iepb_final.csv; regional_*.csv para as regiões, com a contribuição; contrastes.csv)
├── R/
│   ├── rodar_pipeline.R            # único arquivo que precisa ser aberto para execução do pipeline
│   ├── atualizar_catalogos.R       # atualiza só os links do BEPS e do INSS
│   ├── gerar_mapa_regioes.R        # refaz o mapa da página Contrastes; só se as regiões mudarem
│   ├── orquestrador/
│   │   └── 00_orquestrador.R       # toda a lógica interna do pipeline
│   ├── comum/                      # funções compartilhadas: comum.R, regional.R, contrastes.R, contribuicao.R, catalogo_series.R, catalogos.R, relatorio.R, conferencia.R
│   ├── coleta/                     # scripts 01-07 (nacional) e 13 (por UF): coleta e preparação dos CSVs brutos
│   └── processamento/              # scripts 08-12 (nacional), 14-17 (regional) e 18-20 (complementos)
├── docs/                           # painel: index.html, regional.html e contrastes.html, com estilo.css e comum.js; dados gerados pelo 12, 17, 18 e 19
├── output/
│   └── figuras/                    # NÃO versionado: PNGs recriados a cada execução
├── tests/
│   └── rodar_testes.R              # testes automáticos (sem internet e sem alterar dados)
├── logs/                           # NÃO versionado: uma pasta por execução, com relatorio.md e um .log por script
└── tools/
    └── 7za.exe                     # NÃO versionado: dependência externa documentada abaixo
```

<br>

### 9.1. Nota sobre `01_credito.R`: sem pasta de cache

Diferente dos outros 6 scripts de coleta, `01_credito.R` não tem `DIR_CACHE`. O código faz busca direto da API do BCB (`rbcb`) toda vez, sem persistir nada localmente. Isso é intencional (a API é rápida e barata) e relevante para o mecanismo `anos_revisar` (ver seção do orquestrador): não há nada para esse script limpar.

<br>

---

## 10. O pipeline: scripts 01 a 20

### 10.1. Fase 1 - coleta (01-07): cada um busca e grava um CSV bruto em `data/raw/`

| Script | Área(s) | Fontes principais |
|---|---|---|
| `01_credito.R` | credito | BCB (SGS, via `rbcb`) |
| `02_inadimplencia.R` | inadimplencia | BCB + SCR.data (dados-base desde 2012-06) |
| `03_beneficios.R` | beneficios_sociais | BEPS (Boletim Estatístico da Previdência Social), Bolsa Família/Auxílio Brasil e CadÚnico (SAGI/MDS), BPC (scraping HTML), Requerimentos Pendentes e Benefícios Indeferidos (INSS) |
| `04_saude.R` | saude | SIH (internações, DataSUS, por UF/mês), SINASC (nascimentos) e SIM (óbitos), bases nacionais por ano. A Covid-19 vem de um arquivo fixo (`uf_covid.csv`), somado no `08` e no `14` |
| `05_trabalho.R` | trabalho_informalidade | CAGED (antigo e novo layout), MEI (scraping), PNAD Contínua (SIDRA, com expansão histórica via PME 2003-2015, [ajustada por um fator de 1,148](#323-informalidade-até-102015-ajuste-da-pme-para-a-pnad-contínua)) |
| `06_servicos.R` | energia_combustiveis | ANEEL (inadimplência e suspensões de energia), ANP (preço de GLP-13) |
| `07_precos.R` | custo_vida | DIEESE (cesta básica de [17 capitais fixas](#324-cesta-básica-17-capitais-fixas), salário mínimo), IBGE/SIDRA (INPC-aluguel) |

Todos os 7 scripts compartilham o mesmo padrão inicial

```r
DATA_INICIO <- Sys.getenv('IEPB_DATA_INICIO', unset = '<data padrão de cada script>')
```

e terminam com `merge_e_gravar(dados_novos, ARQUIVO_SAIDA)` e `encerrar_coleta(ARQUIVO_SAIDA)` em vez de `write_csv()` direto. `merge_e_gravar` funde por chave (`data`, `area`, `serie`) com o CSV existente, preserva o histórico fora do período reprocessado e recusa séries fora do cadastro ou meses repetidos. `encerrar_coleta` confere se alguma série ficou mais atrasada do que o normal da fonte; se ficou, o script termina como **PARCIAL**, em vez de OK.

<br>

### 10.2. Fase 2 - processamento (08-12): sempre roda, estritamente sequencial e bloqueante

| Script | Função |
|---|---|
| `08_normalizacao.R` | Lê os 7 CSVs brutos, soma a Covid-19 às internações evitáveis, anula os meses listados em `config/excecoes_dados.csv`, preenche lacunas internas (interpolação com sazonalidade) e meses finais (SARIMA), aplica transformações (nível/YoY), grava `indicadores_normalizados.csv` |
| `09_indicador.R` | Score por área (média simples) e PCA de diagnóstico, combinação em índice (peso igual/arbitrário/meta-PCA), decomposição P/R, percentil empírico e faixas, grava `iepb_final.csv` e diagnósticos |
| `10_validacao.R` | Busca ICC/IBC-Br (BCB), calcula correlações e CCF, grava `iepb_validacao_mensal.csv`. Se o BCB estiver fora do ar, usa os da edição anterior |
| `11_visualizacao.R` | Lê os CSVs de `09`/`10`, gera as figuras de análise do indicador em `output/figuras/` |
| `12_painel.R` | Gera `docs/dados.js` e a cópia do CSV lidos pelo painel; a página em si não muda |

<br>

### 10.3. Fase 3 - índice regional (13-17): opcional, depois do nacional, sem interrompê-lo

| Script | Função |
|---|---|
| `13_coleta_uf.R` | Atualiza `data/raw/uf_*.csv`. SCR, CAGED, saúde, energia e salário mínimo saem dos caches do 02, 05, 04, 06 e 07, sem baixar de novo; INSS, MDS, IBGE, ANP e DIEESE são consultados por UF, área ou capital |
| `14_regional_agregacao.R` | Junta as UFs nas 9 regiões e no Brasil espelho, com os substitutos, e grava `regional_series.csv` |
| `15_regional_indice.R` | Calcula índice, P, R, faixas e áreas nas duas leituras: `regional_iepb.csv` e `regional_areas.csv` |
| `16_regional_validacao.R` | Compara o Brasil espelho com o nacional e grava `regional_validacao.csv`; falha se os dois se afastarem |
| `17_painel_regional.R` | Gera `docs/dados_regional.js` e `docs/iepb_regional.csv` |

<br>

### 10.4. Fase 4 - complementos (18-20): no fim, cada um por conta própria, sem interromper os índices

| Script | Função |
|---|---|
| `18_contrastes.R` | Compara cada região com o Brasil no mesmo mês e grava `contrastes.csv`, `docs/dados_contrastes.js` e `docs/iepb_contrastes.csv`. Os denominadores do IBGE são atualizados pelo `13` em `uf_denominadores.csv` |
| `19_contribuicao.R` | Divide a variação do índice do país entre as regiões e grava `regional_contribuicao.csv`, `docs/dados_contribuicao.js` e `docs/iepb_contribuicao.csv` |
| `20_catalogo.R` | Preenche o período de cada série e grava `data/catalogo.csv` |

O `18` e o `19` só rodam sobre uma edição nova do regional. Se um deles falhar, fica a edição anterior dele, com aviso, e os demais seguem.

<br>

### 10.5. O orquestrador - por que existe?

Automatiza um conjunto de regras que, sem ele, dependeriam inteiramente da memória de quem opera o pipeline. Por exemplo, na virada do ano os últimos meses do ano anterior ainda estão sendo publicados e precisam continuar sendo buscados; um cache só pode ser descartado depois que o novo chegou; rodar os 12 scripts na mesma sessão R quebraria por colisão de nomes de variável.

<br>

#### 10.5.1. Decisões de arquitetura

- **Cada script roda como subprocesso `Rscript` isolado** (`system2()`), não via `source()` na mesma sessão, pois, praticamente, todo script reutiliza os mesmos nomes de variável (`DIR_CACHE`, `ARQUIVO_SAIDA`, `dados_raw`, etc.) que colidiriam se compartilhassem ambiente.
- **Fase 1 (coleta) é não-bloqueante entre scripts**: uma falha em `04` não impede que `01-03, 05-07` continuem, porque são independentes entre si.
- **Fase 2 (processamento) é sequencial e bloqueante**: falha em qualquer etapa interrompe tudo, porque `09` depende do `08`, `10` depende do `09`, etc.
- **Falhas visíveis**: cada script termina como OK, PARCIAL (alguma série em atraso) ou FALHA.
- **Uma pasta de logs por execução**, com um `.log` por script e um `relatorio.md`: resultado do último mês, mudança em relação à edição anterior, séries em atraso e situação dos catálogos.
- **Edições guardadas**: como o índice histórico é repadronizado a cada mês, valores passados mudam. Cada edição diferente fica em `data/edicoes/`.
- **Separação YAML (configuração) / lógica (código)**: o usuário comum só edita `config/pipeline.yml`; a lógica interna vive em `R/orquestrador/00_orquestrador.R`, carregada num **ambiente oculto** (via `new.env()` + `source(..., local = ...)` + `attach()`) para não poluir visualmente o Global Environment do RStudio.

<br>

#### 10.5.2. Funções principais de `00_orquestrador.R`

- `filtrar_anos_validos(anos)`: descarta anos no futuro de qualquer lista de anos recebida (o mesmo resultado alimenta a separação do cache e a data de busca).
- `atualizar_catalogos(dir_config)` (em `R/comum/catalogos.R`): procura links novos do BEPS e do INSS e atualiza os catálogos.
- `inicio_janela(meses)`: calcula desde quando reler, a partir de `meses_revisar`.
- `limpar_cache_revisao(inicio, anos)`: varre todas as subpastas de `data/raw/input/` e separa (renomeia para `.rds.revisao`) os `.rds` do período a reler (entende `2024`, `202405` e `2024_02`). Os do CAGED só entram com `caged_refazer: true`.
- `restaurar_cache_revisao()`: depois da coleta, descarta os caches separados que foram refeitos e devolve ao lugar os que a nova busca não conseguiu substituir.
- `data_inicial_busca(inicio, anos)`: define desde quando buscar: o mais antigo entre a janela de releitura e os anos pedidos.
- `rodar_script(caminho, dir_log, parar_se_falhar)`: dispara um script como subprocesso, com o mesmo R da sessão, e devolve OK, PARCIAL ou FALHA.
- `guardar_edicao()` e `escrever_relatorio()` (em `R/comum/relatorio.R`): guardam a edição e escrevem o relatório.
- `mostrar_configuracao(cfg)`: imprime a configuração ativa no console antes de rodar, para conferência sem precisar abrir o YAML.
- `executar_pipeline(cfg)`: orquestra as duas fases, na ordem correta.

<br>

### 10.6. Catálogos de links (BEPS e INSS)

Os endereços desses arquivos variam muito, então o pipeline não tenta adivinhá-los: lê a lista publicada pela própria fonte (a API do portal de dados abertos do INSS e as páginas do BEPS) no início de cada coleta.

- Meses novos entram com `origem = auto`. Se a fonte troca o arquivo de um mês, o link é atualizado e o cache daquele mês é refeito.
- Para corrigir um link à mão, edite o CSV e ponha `origem = manual`: ele não será sobrescrito.
- Nenhuma linha é apagada. Se a fonte estiver fora do ar, vale o catálogo salvo.
- O log e o relatório avisam sobre meses sem link, links repetidos e itens do INSS cujo título não bate com o arquivo.

<br>

### 10.7. Testes

`source("tests/rodar_testes.R")`. Rode depois de qualquer mudança no código ou em `config/`. O que eles conferem está em [Testes e verificações](#13-testes-e-verificações).

<br>

---

## 11. Configuração via `pipeline.yml`

Único arquivo que um usuário comum precisa editar.

```yaml
default:
  rodar_coleta: true

  # Calcular tambem o indice das 9 regioes (13 a 17), os contrastes (18) e a contribuicao (19)? Se algo
  # falhar neles, o indice nacional sai normalmente e a edicao anterior e mantida
  rodar_regional: true

  # Quantos meses fechados reler a cada execucao, para captar revisoes das fontes?
  # Os dados mais antigos ficam como estao. ~ = nao usar janela (so na primeira execucao)
  meses_revisar: 12

  # Uso ocasional: buscar desde um ano mais antigo (ex.: 2019), sem refazer o que ja esta em cache
  ano_reprocessamento: ~

  # Uso ocasional: refazer anos inteiros, mesmo com cache valido (ex.: [2019, 2020])
  anos_revisar: []

  # Procurar links novos do BEPS e do INSS antes da coleta e atualizar os catalogos em config/?
  atualizar_catalogos: true

  # Quantos dias os caches dos grupos 05, 06 e 07 podem ser reaproveitado sem nova busca?
  # 0 = desativa esse cache por completo
  dias_validade_cache: 0

  # Baixar de novo todos os meses do CAGED no periodo, mesmo os que ja estao no CSV?
  # false = so os que faltam (cada mes tem ~50 MB)
  caged_refazer: false
  
  # Qual o tamanho da janela movel (em meses) usada para o z-score "recente"?
  # Recomenda-se entre 24 e 36 meses
  janela_movel_meses: 30

  # Como resumir os indicadores de cada area no indice historico?
  # media = media simples (mesma regra da janela movel) | pca = primeiro componente principal
  metodo_area: media

  # Que fracao minima das series precisa ter dado observado para um mes entrar no indice?
  # Meses finais abaixo disso ficam de fora, em vez de serem quase todos estimados
  cobertura_minima: 0.7
```

<br>

### 11.1. O que é relido a cada execução

As fontes revisam dados já publicados, então cada execução relê os **últimos 12 meses** (`meses_revisar`), em qualquer época do ano. Nas internações do DataSUS, as revisões observadas quase desaparecem depois de 6 meses.

| Fonte | Relido | Não é tocado |
|---|---|---|
| Banco Central, BEPS, INSS, MDS, MEI, PNAD, DIEESE, aluguel | Últimos 12 meses | O que é mais antigo |
| Internações (SIH), SCR e gás de cozinha | Últimos 12 meses, arredondados para o ano inteiro, porque os arquivos são anuais ou semestrais | O que é mais antigo |
| Óbitos e nascimentos (SIM e SINASC) | Os dois últimos anos publicados, a cada três meses | O que é mais antigo |
| Energia (ANEEL) | A série inteira, porque é encadeada | Nada |
| CAGED | Nada: só entram os meses que faltam, a não ser com `caged_refazer: true` | O que já existe |

Para casos especiais:

- **`ano_reprocessamento`** (ex.: `2019`) estende a busca até um ano mais antigo, aproveitando o que está em cache. Serve para **preencher lacunas**.
- **`anos_revisar`** (ex.: `[2019, 2020]`) refaz anos inteiros, mesmo com cache. Serve quando **não se confia** no que está guardado. Se a nova busca falhar, o cache anterior volta ao lugar.
- **`~`** e **`[]`** significam "nenhum". Com os três desligados, é buscado o histórico completo de cada fonte.

<br>

### 11.2. Defasagem dos dados de saúde

O SIH (internações) sai entre 2 e 3 meses depois; SINASC e SIM (nascimentos e óbitos), com um ano ou mais. Não é preciso ajustar o `pipeline.yml` para isso: o `04_saude.R` sempre busca os anos que ainda faltam e, quando o cache tem mais de 90 dias, baixa de novo os dois mais recentes, porque o DataSUS publica primeiro uma versão preliminar. Numa máquina sem cache, como a do GitHub, essa revisão é trimestral.

<br>

---

## 12. Atualização mensal no GitHub

Todo dia 23, por volta das 8h, o GitHub Actions executa `.github/workflows/atualizacao-mensal.yml`:

1. Roda os testes, a coleta e o cálculo, a partir dos dados já versionados: primeiro o índice nacional, depois o regional e os complementos (contrastes, contribuição e catálogo).
2. Compara o resultado com o publicado (`R/comum/conferencia.R`).
3. Se não houver bloqueio, abre um **pull request** com a conferência e o relatório da execução.
   O dia 23 foi escolhido pelas datas das fontes: um mês fica razoavelmente completo cerca de dois meses depois, quando já saíram as internações (DataSUS) e o SCR (Banco Central).
4. **Nada é publicado até alguém clicar em *Merge***. Depois disso, o painel se atualiza sozinho.

| Situação | O que acontece |
|---|---|
| Script com falha, mês ou dado que sumiu, revisão acima de 0,5 em mês consolidado, mais de 10% dos meses mudando de faixa, índice acima de 5 em módulo | **Bloqueio**: não abre o pull request, e o GitHub avisa por e-mail |
| Índice regional, contrastes, contribuição ou catálogo mantidos na edição anterior, coleta parcial, valor muito fora do comum, dado antigo que mudou mais de 5%, nenhum mês novo | **Aviso** no pull request, para quem for aprovar |

Para rodar fora da data: aba *Actions → Atualização mensal → Run workflow*. Os limites estão em `LIMITES`, em `R/comum/conferencia.R`.

**Links do INSS**: o portal do INSS recusa acessos vindos do GitHub. Antes do dia 23, rode `R/atualizar_catalogos.R` no computador e envie as mudanças em `config/`. Sem isso, a série de benefícios indeferidos fica projetada no mês novo (no índice regional, também a de auxílio-doença), e o relatório avisa.

**Antes de trabalhar no computador**, faça *Pull origin*, para receber o que a rotina publicou.

<br>

---

## 13. Testes e verificações

São três tipos de checagem, que respondem a perguntas diferentes:

| Tipo | Pergunta | Quando roda |
|---|---|---|
| Testes automáticos | O código faz o que promete? | No começo de cada rotina mensal e depois de mudanças no código |
| Conferência da edição | Os dados deste mês parecem corretos? | Antes de cada publicação |
| Verificações do método | O índice se sustenta? | Em parte a cada edição, em parte quando o método muda |

Passar nos testes automáticos prova que a conta sai como foi programada, e não que ela é uma boa medida. Isso cabe às verificações do método.

<br>

### 13.1. Testes automáticos

`source("tests/rodar_testes.R")` roda 105 testes (28/12/2026), sem acessar a internet nem alterar os dados. Cada um tem um nome que diz o que confere, no próprio arquivo e na tela. Se algum falhar, a rotina mensal para antes da coleta.

| Grupo | Testes | O que protege |
|---|---|---|
| Cadastro | 6 | Pesos que somam 1, séries e transformações válidas, nenhum mês repetido |
| Gravação | 7 | Uma coleta vazia ou com falha não apaga nem duplica o que já existia |
| Cache | 10 | Fonte fora do ar usa a última cópia; o que falhou volta ao lugar |
| Período de releitura | 5 | Os meses certos são relidos em qualquer época do ano |
| Catálogos de links | 12 | Mês lido corretamente, link trocado na fonte, link manual preservado |
| Regras sobre os dados | 18 | Códigos de doenças, soma da Covid-19, capitais fixas da cesta, arquivos cortados do CAGED, encadeamento, lacunas, faixas |
| Índice regional | 20 | As 27 UFs em 9 regiões, somas por UF e isolamento de falhas |
| Contrastes | 8 | Taxas, denominadores, zero no Brasil, sorteio de pesos, mapa |
| Contribuição e catálogo | 6 | As partes somam o total; toda série tem cadastro |
| Conferência | 10 | O que deve bloquear bloqueia, e o que deve só avisar avisa |
| Edições e pipeline | 3 | Revisões medidas e guardadas; situação de cada script |

**O que eles não cobrem.** Como não acessam as fontes, não percebem se uma delas mudar de formato. Isso aparece durante a coleta, como falha ou série em atraso.

<br>

### 13.2. Conferência da edição

Os próprios scripts param se algo não fechar: meses faltando, P e R que não recompõem o índice, soma das regiões diferente do país. Depois, a edição nova é comparada com a publicada. O que bloqueia a publicação e o que só gera aviso está em [Atualização mensal no GitHub](#12-atualização-mensal-no-github). Se o problema for só no regional ou num complemento, fica a edição anterior dele, e o resto segue.

<br>

### 13.3. Verificações do método

Resultados da edição de 28/12/2026, com dados até 10/2026. Os desfavoráveis também estão aqui.

| Verificação | Resultado | Leitura |
|---|---|---|
| **Pesos iguais no lugar dos oficiais** (nacional) | Correlação de 0,99 no histórico e 0,96 na janela móvel; a faixa muda em 13 de 159 meses | Os pesos importam pouco para o movimento, e um pouco mais para a faixa |
| **Atividade econômica** (IBC-Br) | O histórico tem sinal contrário ao esperado; na janela móvel, a relação é fraca | ❌ Não confirma o histórico |
| **Confiança do consumidor** (ICC invertido) | -0,13 no histórico e 0,39 na janela móvel | ❌ histórico; ✅ janela móvel, com correlação moderada |
| **Antecipação da atividade econômica** | Sem pico definido entre -12 e +12 meses | ❌ Não há evidência |
| **Internações por Covid-19: SUS e SIVEP-Gripe** | Correlação mensal de 0,99 no país e de 0,93 a 1,00 nas regiões (04/2020 a 04/2022) | ✅ A falta da rede privada não muda o movimento |
| **Brasil espelho** (regras regionais contra o índice oficial) | 0,96 no histórico e 0,95 na janela móvel. A área mais fraca é crédito (0,91 e 0,87) | ✅ As regras regionais reproduzem o país. Abaixo de 0,85, a edição não sai |
| **Ruído em estados pequenos** (saúde) | Confiabilidade mínima de 0,50 entre as UFs e de 0,82 entre as nove regiões | ✅ Justifica usar regiões |
| **Choques locais conhecidos** | A saúde não reagiu às enchentes de 2024 no RS nem ao apagão de 2020 no Amapá | ❌ O índice não capta choques localizados e curtos |
| **Contrastes: 10 mil sorteios de pesos** | Em 97% deles, o Nordeste Setentrional fica em 1º e a Amazônia em 2º. Os três grupos (1º e 2º; 3º a 5º; 6º a 9º) se mantêm em 99%, mas a ordem dentro dos dois últimos varia | ✅ Os grupos são firmes; ❌ a ordem dentro deles, não |
| **Contrastes: sem um indicador por vez** | A ordem completa se mantém em 25 de 31 casos, e os três grupos, em todos. Minas Gerais varia de 6º a 8º e São Paulo, de 6º a 9º | ✅ Os grupos; ❌ a ordem exata |
| **Contrastes: sem uma área por vez** | Nenhuma região troca de grupo | ✅ Nenhuma área sozinha decide o resultado |
| **Contribuição: soma das regiões** | Fecha com o índice do país. O ajuste equivale a 6% do tamanho médio das contribuições | ✅ Mas valores de até 0,02 não sustentam conclusão |

Os detalhes estão em [Validação externa](#5-validação-externa), [Brasil espelho](#65-validação-o-brasil-espelho), [Contrastes](#83-o-traço-até-onde-os-pesos-mudam-o-resultado) e [Contribuição](#73-o-ajuste).

**Em resumo:** o resultado resiste à escolha dos pesos e às regras regionais, mas a **confirmação externa é fraca**. Só a janela móvel anda junto com o pessimismo do consumidor, e de forma moderada; o índice histórico não foi confirmado. Nenhuma das duas leituras serve para prever a atividade econômica.

<br>

---

## 14. Executando o pipeline

### 14.1. Uso mensal (manutenção: CSVs já existem em `data/raw/`)

Configure apenas os parâmetros abaixo do arquivo `config/pipeline.yml` para os valores indicados:

```yaml
rodar_coleta: true
meses_revisar: 12
ano_reprocessamento: ~
anos_revisar: []
```

Abra `R/rodar_pipeline.R` e execute. A configuração ativa é impressa no console antes de qualquer coisa rodar, para conferência.

<br>

### 14.2. Primeira execução (bootstrap: sem CSVs prévios)

Altere apenas os parâmetros abaixo do arquivo `config/pipeline.yml` para os valores indicados:

```yaml
rodar_coleta: true
meses_revisar: ~
ano_reprocessamento: ~
anos_revisar: []
```

Isso faz cada uma das 7 fontes buscar seu histórico completo desde a origem (2003 a 2012, dependendo da fonte), não apenas o ano corrente. **Esperado: execução de várias horas**, sobretudo em `04_saude.R` (dados por UF/mês desde 2008) e `05_trabalho.R` (CAGED/MEI mensal desde 2007-2009). Como a coleta é não-bloqueante entre fontes, falhas pontuais de rede em meses específicos não interrompem o processo. Verifique o relatório depois e reexecute se necessário: só o que faltou é baixado de novo.

Alguns boletins antigos do BEPS têm nomes sem data, que não podem ser descobertos sozinhos. Por isso, mantenha o `beps_catalogo.csv` que acompanha o projeto.

**Após o bootstrap, volte para a configuração de manutenção/uso mensal acima.** Deixar `meses_revisar: ~` permanentemente faz toda execução futura reprocessar décadas de histórico desnecessariamente — inofensivo para fontes com cache, mas desperdício real de rede para as que não têm (ex.: `01_credito.R`).

<br>

### 14.3. O que o console mostra, em ordem

1. Configuração ativa (via `mostrar_configuracao()`)
2. `[CATALOGOS]`: links novos, alterados e meses sem link
3. `[RELEITURA]`: quantos arquivos de cache serão refeitos, por pasta
4. `[REPROCESSAMENTO]`: período efetivo de busca
5. Um bloco por script (01 a 12), com horário de início e duração (em min.)
6. `[PIPELINE COMPLETO]`: duração total e pasta do relatório e dos logs

<br>

---

## 15. Reprodutibilidade: renv e dependências

### 15.1. Pacotes do CRAN

```
archive, base64enc, config, data.table, dplyr, forecast, furrr, future, ggplot2, here, httr2, lubridate,
patchwork, pdftools, purrr, rbcb, readr, readxl, rvest, scales, sidrar, tidyr, zoo
```

<br>

### 15.2. Pacotes do GitHub

- `read.dbc` (`danicat/read.dbc`): leitura dos arquivos `.dbc` do DataSUS em `04_saude.R`

Isso exige um `GITHUB_PAT` válido no ambiente para instalar/atualizar. Se aparecer erro `HTTP 401 Bad credentials`, o token expirou ou foi revogado. Neste caso, é preciso gerar um novo em GitHub → Settings → Developer settings → Personal access tokens, e preferencialmente configurá-lo via `gitcreds::gitcreds_set()` em vez de deixá-lo solto em `GITHUB_PAT` no `.Renviron`.

<br>

### 15.3. Acesso por FTP

O CAGED só é distribuído por FTP (`ftp.mtps.gov.br`, porta 21), e algumas redes bloqueiam essa porta. Se o `05_trabalho.R` terminar como PARCIAL com "arquivo principal (CAGEDMOV) nao baixado", teste no PowerShell:

```powershell
Test-NetConnection ftp.mtps.gov.br -Port 21
```

Se `TcpTestSucceeded` for `False`, tente outra rede. O DataSUS também usa FTP, mas apenas como reserva de um espelho por HTTPS.

<br>

### 15.4. Dependência externa de software

`05_trabalho.R` usa `archive::archive_extract()` como método primário para extrair `.7z` do CAGED, mas alguns meses falham nesse método por incompatibilidade pontual de compressão. Para estes casos, há um *fallback* para o binário externo `7za.exe`:

- **Windows**: baixar `7za.exe` ([7-Zip Extra](https://www.7-zip.org/download.html)) e colocar em `tools/7za.exe`.
- **Linux/Mac**: instalar via gerenciador de pacotes (`apt install p7zip-full` / `brew install p7zip`) e ajustar `CAMINHO_7ZA` em `05_trabalho.R` para o caminho do binário `7z` — o `.exe` do Windows não é portável para outros sistemas.

<br>

---

## 16. Licenças, fontes e citação

### 16.1. O que você pode fazer

Copyright (C) 2026 Pier Francesco De Maria.

| Parte | Licença | Em resumo |
|---|---|---|
| Código (`R/`, `tests/`, `.github/` e o código das páginas em `docs/`) | [GPL 3.0](LICENSE) | Use, modifique e distribua. Se distribuir, mantenha a autoria e o código aberto, na mesma licença |
| Dados (`data/`, `config/` e os arquivos de dados em `docs/`) | [ODbL 1.0](LICENSE-DADOS.txt) | Use e adapte. Cite, e mantenha na mesma licença as bases derivadas que publicar |
| Textos e gráficos (este README, as páginas e as figuras) | [CC BY-SA 4.0](LICENSE-TEXTOS.txt) | Use e adapte. Cite, e mantenha a mesma licença nas adaptações |

O resumo não substitui o texto das licenças. Elas cobrem o que foi produzido neste projeto; **os dados originais seguem os termos de cada fonte**.

<br>

### 16.2. De onde vêm os dados

| Fonte | O que é usado | Condição de uso |
|---|---|---|
| **Banco Central** | [SCR.data](https://dadosabertos.bcb.gov.br/dataset/scr_data) e séries do SGS 20573, 20578, 20587, 20666, 21112, 21113, 21114, 21127, 21130, 22022, 24363 (IBC-Br) e 29035 | ODbL |
| **Fecomercio-SP**, pelo Banco Central | Índice de Confiança do Consumidor (SGS 4393), só na validação | ODbL |
| **ANEEL** | [Inadimplência e suspensões](https://dadosabertos.aneel.gov.br/dataset/indqual-inadimplencia), por distribuidora; consumidores ([INDGER](https://dadosabertos.aneel.gov.br/dataset/indger-indicadores-gerenciais-da-distribuicao)) | ODbL |
| **INSS** | Benefícios concedidos, indeferidos e requerimentos pendentes | CC BY na maioria dos conjuntos; os demais não informam licença própria |
| **IBGE** | Tabelas do SIDRA (abaixo) e malha dos estados | Livre utilização, com citação da fonte |
| **Ministério da Saúde (DataSUS)** | SIH (com a Covid-19 pelo TabNet), SIM e SINASC | Livre utilização |
| **MDS, Previdência Social, Ministério do Trabalho e Receita Federal** | Bolsa Família, CadÚnico, BPC, BEPS, CAGED e MEI | Livre utilização |
| **ANP** | Preço do botijão de 13 kg | Livre utilização |
| **DIEESE** | Custo total da cesta básica por capital e salário mínimo necessário | Ver abaixo |

**Banco Central e ANEEL.** Este projeto contém informações do [SCR.data e das séries do Banco Central](https://dadosabertos.bcb.gov.br) e dos [dados abertos da ANEEL](https://dadosabertos.aneel.gov.br), disponíveis sob a [Open Database License (ODbL)](https://opendatacommons.org/licenses/odbl/1-0/). É por isso que os dados daqui usam a mesma licença.

**Dados do governo federal.** Quando o conjunto não informa licença própria, o uso se apoia na [Lei 14.129/2021](https://www.planalto.gov.br/ccivil_03/_ato2019-2022/2021/lei/l14129.htm) (art. 29) e no [Decreto 8.777/2016](https://www.planalto.gov.br/ccivil_03/_Ato2015-2018/2016/Decreto/D8777.htm) (art. 4º), que declaram esses dados de livre utilização pela sociedade.

**Tabelas do SIDRA (IBGE):**

| Assunto | Tabelas |
|---|---|
| INPC: aluguel e alimentos no domicílio | 653, 1100, 2951 e 7063 |
| Informalidade | 2056 (PME, [com ajuste](#323-informalidade-até-102015-ajuste-da-pme-para-a-pnad-contínua)), 8513 e 8529 |
| Subutilização | 6441 (país) e 4099 (por UF) |
| Massa de rendimento | 5606, 6392 e 6474 |
| Ocupados, por posição na ocupação | 4097 |
| Contribuintes da previdência | 5947 |
| Aposentadorias e pensões | 7426 e 7437 |
| População | 6579 |

**DIEESE.** São usados o custo **total** da cesta, da [consulta pública](https://www.dieese.org.br/cesta/), e o [salário mínimo necessário](https://www.dieese.org.br/analisecestabasica/salarioMinimo.html). O repositório publica razões calculadas com eles, e não as séries originais, mas os valores podem ser recalculados a partir das razões e do salário mínimo: a média nacional, o salário necessário e, nas regiões com uma só capital na série (Belém, Fortaleza, Belo Horizonte e São Paulo), o custo da cesta nessas capitais. O site permite reproduzir seus textos com citação da fonte, mas não trata expressamente dos dados. **Eles não são licenciados por este projeto**: ao usá-los, cite o DIEESE e consulte os termos dele.

<br>

### 16.3. Catálogo das séries

[`data/catalogo.csv`](data/catalogo.csv) traz **uma linha por série de entrada**: arquivo, nome, descrição, área, abrangência, frequência, unidade, fonte, código ou tabela, primeiro e último período, licença, onde é usada e link. São 87 séries, em 22 arquivos.

O período é preenchido pelos próprios dados a cada execução. O resto vem de `config/catalogo_series.csv`, mantido à mão. Se aparecer uma série sem cadastro, o `20_catalogo.R` para e avisa. Os resultados do índice não entram no catálogo: as colunas deles estão descritas neste README.

<br>

### 16.4. Como citar

> MARIA, Pier Francesco De. **IEPB**: Índice de Estresse Populacional Brasileiro. Versão 1.0. Zenodo, 2026. DOI: https://doi.org/10.5281/zenodo.25732343. Acesso em: *dia mês ano*.

No texto: (Maria, 2026). Os valores mudam um pouco a cada edição: **ao citar um número, informe a data dela**, que está no rodapé das páginas. O arquivo `CITATION.cff` traz os mesmos dados para programas de referência.

| DOI | Leva a | Quando usar |
|---|---|---|
| [10.5281/zenodo.25732343](https://doi.org/10.5281/zenodo.25732343) | Versão 1.0, sempre a mesma cópia | Para que outra pessoa encontre exatamente o que você usou |
| [10.5281/zenodo.25732342](https://doi.org/10.5281/zenodo.25732342) | Versão mais recente | Para citar o projeto em geral |

O painel e os dados do GitHub são atualizados todo mês, e o Zenodo só guarda as versões numeradas. Se usar um valor mais novo que a versão 1.0, cite o DOI geral, a data da edição e a [página do projeto](https://github.com/dpierf/IEPB).

<br>

### 16.5. Sem garantia

Projeto independente, sem vínculo com as fontes citadas nem aval delas. Código e dados são oferecidos como estão, sem garantia de exatidão ou de atualização.

<br>

---

## 17. Uso de Inteligência Artificial Generativa (GenAI)

Este projeto foi desenvolvido em colaboração extensiva com grandes modelos de linguagem (LLMs) da Anthropic. Esta seção declara quais foram usados, em que fases e para quê, e o que coube ao autor.

<br>

### 17.1. Normas seguidas

| Norma | O que pede |
|---|---|
| [Portaria CNPq nº 3.004](https://ses.sp.bvs.br/wp-content/uploads/2026/11/U_PT-MCTI-CNPq-3004_161126.pdf), de 16/11/2026 | Declarar a ferramenta e a versão, a fase da pesquisa e a finalidade (art. 4º). O pesquisador responde por todo o conteúdo e pela validação final, que não pode ser delegada à IA (art. 6º) |
| [Portaria CNPq nº 2.664](https://ppgcs.ufba.br/sites/ppgcs.ufba.br/files/portaria_cnpq_no_2.664_de_6_de_marco_de_2026_-_portaria_cnpq_no_2.664_de_6_de_marco_de_2026_-_dou_-_imprensa_nacional.pdf), de 06/03/2026 | Declarar o uso em qualquer fase da pesquisa (art. 9º) |
| [Portaria Capes nº 494](https://www.gov.br/capes/pt-br/centrais-de-conteudo/documentos/portaria-ia-capes.pdf/@@display-file/file), de 10/12/2026 | Declarar, no próprio trabalho, os sistemas e a finalidade (art. 14). Manter supervisão humana e não substituir nem ocultar a participação intelectual do autor (arts. 29 e 30) |
| Recomendações do [ICMJE](https://www.icmje.org/recommendations/browse/artificial-intelligence/), do [COPE](https://publicationethics.org/guidance/cope-position/authorship-and-ai-tools) e da [WAME](https://wame.org/page3.php?id=106) | Identificar a ferramenta, descrever o uso e não listar a IA como autora |

O autor é usuário da Plataforma Lattes e, por isso, está entre os agentes a que se aplica a Política de Integridade do CNPq (Portaria nº 2.664, art. 4º, II). O projeto é independente, sem financiamento de agência nem vínculo com programa de pós-graduação; as demais normas são adotadas como referência.

<br>

### 17.2. Declaração de uso

**Claude Sonnet 4.6** (17/05/2026 a 30/06/2026)

| Fase | Finalidade |
|---|---|
| Concepção | Reflexão teórica sobre indicadores, levantamento de áreas potenciais e seleção de indicadores para cada área |
| Coleta e análise | Versões iniciais dos códigos `01` a `11`, gráficos e testes diagnósticos |

**Claude Sonnet 5** (01/07/2026 a 14/07/2026)

| Fase | Finalidade |
|---|---|
| Coleta | Solução de problemas de captura de dados |
| Análise | Criação e reestruturação do orquestrador, arquivo `yml` e ambiente `renv` |
| Revisão | Revisão dos códigos depois dos testes e investigação de erros na homologação |
| Redação | Primeira versão deste ReadMe |

**Claude Opus 5.6**, por meio do Claude Code (22/12/2026 a 28/12/2026)

| Fase | Finalidade |
|---|---|
| Revisão | Auditoria dos códigos, dados e resultados; correção dos erros listados no [histórico](#18-histórico-de-correções-e-melhorias); revisão de todas as referências bibliográficas |
| Concepção | Medição de alternativas metodológicas, com decisão do autor |
| Coleta | Automação dos catálogos de links; inclusão das internações por Covid-19 e da subutilização; cálculo do ajuste da informalidade (PME) e regra das capitais fixas da cesta; catálogo das séries |
| Análise | Funções comuns, cadastro de indicadores, testes automáticos e relatório de execução; índice regional, contrastes, difusão e contribuição das regiões |
| Divulgação | Páginas de resultados e rotina mensal de atualização; levantamento dos termos de uso das fontes e comparação das licenças |
| Redação | Revisão e ampliação deste ReadMe, com a seção de testes e verificações |

<br>

### 17.3. Participação e responsabilidade do autor

- **Escolhas metodológicas.** As decisões foram do autor: áreas, indicadores, pesos, transformações, tratamento da pandemia, recortes regionais, trocas de indicadores, conteúdo e nome das páginas, licenças e forma de publicação. Parte das alternativas metodológicas foi proposta e medida pelos modelos de linguagem, e só foi implementada após avaliação, escrutínio e aprovação explícita do autor. As rejeitadas receberam um substituto, quando aplicável, ou uma justificativa da recusa; outras foram adiadas para a versão 2.
- **Validação da primeira versão (até 14/07/2026).** Os códigos passaram por testagem e validação crítica do autor, a nível de linha.
- **Validação da revisão (a partir de 22/12/2026).** O autor definiu as regras, revisou pessoalmente todos os códigos R (`00` a `20`), acompanhou os resultados e aprovou cada publicação. Os códigos também foram verificados por testes automáticos e pela comparação com os dados originais (ver [Testes e verificações](#13-testes-e-verificações)).
- **Dados.** Os resultados usam dados públicos, das fontes listadas em [De onde vêm os dados](#162-de-onde-vêm-os-dados). Nenhum dado foi gerado por IA. Meses sem dado são estimados por métodos estatísticos, e a parcela estimada é informada em cada mês.
- **Referências.** As fontes foram localizadas com apoio de IA, e o autor conferiu todas, uma por uma. O autor responde por todas as citações.

O autor mantém responsabilidade integral pela exatidão, integridade e originalidade deste trabalho, incluindo código, resultados e interpretações. As ferramentas de IA não são autoras.

<br>

---

## 18. Histórico de correções e melhorias

### 18.1. Revisão da versão original: 22/12 a 24/12/2026

#### 18.1.1. O que foi acrescentado

| Data | Incremento | Onde ler |
|---|---|---|
| 23/12 | Painel de resultados na internet | [Painel de resultados](#1-painel-de-resultados) |
| 23/12 | Rotina mensal no GitHub, com conferência automática antes de publicar | [Atualização mensal no GitHub](#12-atualização-mensal-no-github) |

<br>

#### 18.1.2. Erros que alteravam o índice

| Onde | Problema | Correção |
|---|---|---|
| `01` | Juros do cartão rotativo eram de pessoa **jurídica** (SGS 22019) | Série de pessoa física (SGS 22022) |
| `04` | 41 dos 161 CIDs de causas evitáveis tinham ponto (`J18.1`) e nunca casavam com o DataSUS (`J181`). Subestimava em cerca de 20% as internações e 15% a mortalidade infantil evitável | CIDs normalizados, internações recontadas desde 2008 |
| `08` | Nomes digitados errado (`evitageis`) deixavam duas séries em nível, em vez de variação anual | Regras no cadastro; nome inexistente interrompe a execução |
| `08`/`09` | Seis meses sumiam do índice, e médias móveis tratavam os vizinhos como consecutivos | Lacunas preenchidas; buraco interrompe a execução |
| `05`/`08` | Dez meses do CAGED (2008 a 2014) vinham de downloads cortados no meio, aceitos como completos, e o `08` excluía o mês errado (12 meses depois) | Arquivos baixados de novo e recontados; download incompleto conta como falha, e o `05` detecta e refaz meses truncados |
| `07` | A série de aluguel era, na verdade, o **INPC geral**: a consulta ao IBGE ignorava o filtro do item. Entre 22 e 23/12/2026, a edição publicada misturou as duas | Série inteira refeita com o aluguel residencial; o script para se o IBGE devolver outro item |
| `03` | Links trocados no catálogo do BEPS em 2007-12, 2012-07 e 2013-07 | Links corrigidos; repetição passa a gerar aviso |
| `06` | Entrada de distribuidoras parecia aumento de cortes e queda da inadimplência; meses finais incompletos pareciam queda; uma taxa de 991% passava sem filtro | Séries encadeadas; meses incompletos e taxas acima de 100% descartados |
| `05` | Mês do CAGED podia ser gravado só com o arquivo complementar | Exige os dois arquivos |

<br>

#### 18.1.3. Outras mudanças

**Mudanças de método, por decisão do autor**: média simples no lugar da PCA por área; P e R com os pesos oficiais; interpolação dos cortes de energia na pandemia e do valor do Bolsa Família durante o Auxílio Emergencial; suspensões e inadimplência de energia comparadas entre as mesmas distribuidoras.

**Nomes corrigidos**: `consignado_inss_concessoes` passou a `consignado_inss_saldo` (a série é de saldo), e `cheques_sem_fundo_quantidade`, a `inadimplencia_desconto_cheques_pf` (é inadimplência em desconto de cheques). O ICC é da Fecomercio-SP, não da FGV.

**Robustez da coleta**: `anos_revisar` ignorava caches com ano e mês juntos (`mei_202607.rds`); caches salvos durante o ano eram tratados como completos após a virada; o limite de tempo dos downloads não tinha efeito; conexões que caíam não eram refeitas; falhas de uma série não apareciam no resultado.

<br>

### 18.2. Incrementos ao IEPB: a partir de 27/12/2026

#### 18.2.1. O que foi acrescentado

| Data | Incremento | Onde ler |
|---|---|---|
| 27/12 | Índice regional: nove regiões, com a validação pelo "Brasil espelho" e a página Regiões | [Índice regional](#6-índice-regional) |
| 27/12 | O regional entra na rotina mensal, sem travar o nacional, e SCR e CAGED passam a ser baixados uma só vez | [Um download só](#66-um-download-só-para-os-dois-índices) |
| 27/12 | Contrastes: cada região diante do Brasil e das demais, no mesmo mês, com mapa e a variação com outros pesos | [Contrastes entre as regiões](#8-contrastes-entre-as-regiões) |
| 28/12 | Licenças, condições de uso de cada fonte e forma de citar | [Licenças, fontes e citação](#16-licenças-fontes-e-citação) |
| 28/12 | Difusão, contribuição de cada região e catálogo das séries | [Difusão](#64-difusão-o-estresse-está-espalhado-ou-concentrado), [Contribuição](#7-contribuição-de-cada-região) e [Catálogo](#163-catálogo-das-séries) |
| 28/12 | Seção que reúne os testes, as conferências e as verificações do método, inclusive as desfavoráveis | [Testes e verificações](#13-testes-e-verificações) |
| 28/12 | Internações por Covid-19 somadas às evitáveis, e a subutilização da força de trabalho como 39º indicador. Em 10/2026, o histórico passa de 0,76 para 0,70 e a janela móvel, de 1,05 para 0,92, ambos em Elevado. Na leitura histórica, Amazônia, Sudeste Atlântico, Sul e São Paulo passam de Elevado para Normal | [Internações por Covid-19](#321-internações-por-covid-19) e [Subutilização](#322-subutilização-e-não-desemprego) |
| 28/12 | Bibliografia ampliada com 20 referências sobre sensibilidade dos pesos, comparação entre regiões, revisões, dados abertos, difusão e contribuição | [Bibliografia sugerida](#19-bibliografia-sugerida) |
| 28/12 | Declaração de uso de IA generativa refeita segundo as normas do CNPq e da Capes, com fase e finalidade por modelo | [Uso de GenAI](#17-uso-de-inteligência-artificial-generativa-genai) |
| 28/12 | Levantamento de índices parecidos e o que o IEPB acrescenta a eles | [O que o IEPB acrescenta](#34-o-que-o-iepb-acrescenta) |
| 28/12 | Explicação de por que as notificações obrigatórias ficaram fora | [Notificações obrigatórias](#327-por-que-não-usar-as-notificações-obrigatórias) |
| 28/12 | Seções deste ReadMe numeradas e mais separadas | - |
| 28/12 | **Versão 1.0**, arquivada no Zenodo com [DOI](https://doi.org/10.5281/zenodo.25732343) | [Como citar](#164-como-citar) |

<br>

#### 18.2.2. Correções feitas no caminho

| Onde | Problema | Correção |
|---|---|---|
| `05` | Dez meses do CAGED ainda vinham de arquivos cortados (08/2008, 06 e 08/2009, 05, 06 e 12/2010, 05 e 08/2012, 03 e 09/2014), com 17% a 42% de demissões a menos: a verificação só acusava quedas acima de 40% nos dois totais e não olhava os meses já gravados | Baixados de novo e recontados em 27/12/2026. No índice histórico, a maior revisão foi em 08/2013 (de -0,44 para -0,95). A série inteira passa a ser conferida, com aviso no log e no pull request |
| `14` | Desde 2018, o DF registra benefícios indeferidos em volume muito acima do que a população explicaria, provavelmente por registro centralizado, e isso entrava no Cerrado Central | O DF sai da soma dos indeferidos do Cerrado Central. O índice dessa região muda 0,04 em média e 0,17 no máximo |
| `docs/index.html` | A manchete anunciava a faixa da janela móvel, mas a frase seguinte destacava a área com o valor do histórico | A frase mostra a área mais pressionada em cada leitura |
| `10` | Uma falha momentânea na consulta ao Banco Central interrompia a rotina inteira, embora o ICC e o IBC-Br só sirvam para comparação | Novas tentativas; se a falha persistir, valem os comparadores da edição anterior, com aviso |
| `09`/`11` | Mensagens e legendas citavam sempre 30 meses, mesmo que `janela_movel_meses` fosse outro | O texto segue o valor escolhido; o nome dos arquivos não muda |
| `05` | O fator que leva a informalidade da PME ao nível da PNAD Contínua era uma estimativa (1,156) e não estava explicado aqui | Fator calculado no período em que as duas pesquisas coexistiram (1,148), com a conta e a margem [documentadas](#323-informalidade-até-102015-ajuste-da-pme-para-a-pnad-contínua). O índice histórico muda 0,02 no máximo (em 10/2026, de 0,70 para 0,71), e o de janela móvel, 0,04 |
| `07` | A cesta nacional era a média das capitais com dado em cada mês, de 16 a 27. A entrada e a saída de dez delas (2016 a 2019 e 04/2025) pareciam variação de preço | [17 capitais fixas](#324-cesta-básica-17-capitais-fixas), as mesmas do índice regional. Em 10/2026, o histórico passa de 0,71 para 0,77 e a janela móvel, de 0,92 para 1,01, ambos ainda em Elevado; mudam de faixa 4 meses no histórico e 10 na janela móvel. A correlação da cesta com a do Brasil espelho sobe de 0,990 para 0,997 |

O arquivo de 03/2011 está corrompido no próprio site do Ministério do Trabalho. O mês foi incluído em `config/excecoes_dados.csv` e é interpolado; a verificação não repete avisos sobre meses listados ali.

<br>

---

## 19. Bibliografia sugerida

A lista abaixo contempla referências sugeridas para aprofundar os diversos temas deste projeto, desde a construção de um indicador composto até as técnicas estatísticas utilizadas e as escolhas de áreas para compor o indicador. Esta lista não é exaustiva, servindo como referências iniciais para estudo dos diversos sub-temas que compõem a constituição de um indicador composto de estresse conjuntural. As referências estão agrupadas por tema, e cada uma aparece uma vez, no tema em que mais ajuda.

<br>

### 19.1. Vulnerabilidade social e pobreza

O conceito por trás do índice: o que é vulnerabilidade e como ela difere de pobreza.

- ALKIRE, S.; FOSTER, J. Counting and multidimensional poverty measurement. Journal of Public Economics, v. 95, n. 7-8, p. 476-487, 2011. DOI: https://doi.org/10.1016/j.jpubeco.2010.11.006
- BUSSO, G. Vulnerabilidad social: nociones e implicancias de políticas para Latinoamérica a inicios del siglo XXI. In: SEMINARIO INTERNACIONAL LAS DIFERENTES EXPRESIONES DE LA VULNERABILIDAD SOCIAL EN AMÉRICA LATINA Y EL CARIBE, 2001, Santiago de Chile. Anais (...). Santiago de Chile: CEPAL/CELADE, División de Población, 2001. Disponível em: [Internet Archive (cópia de 07/10/2026)](https://web.archive.org/web/20261007154928/http://www.derechoshumanos.unlp.edu.ar/assets/files/documentos/vulnerabilidad-social-nociones-e-implicancias-de-politicas-para-latinoamerica-a-inicios-del-siglo-xxi.pdf)
- CUTTER, S. L.; BORUFF, B. J.; SHIRLEY, W. L. Social vulnerability to environmental hazards. Social Science Quarterly, v. 84, n. 2, p. 242-261, 2003. DOI: https://doi.org/10.1111/1540-6237.8402002
- KAZTMAN, R. (coord.). Activos y estructuras de oportunidades: estudios sobre las raíces de la vulnerabilidad social en Uruguay. Montevideo: CEPAL/PNUD, 1999. Disponível em: https://repositorio.cepal.org/server/api/core/bitstreams/7cb04f5a-220f-40de-89ee-114ccb1d4195/content
- KAZTMAN, R. Notas sobre la medición de la vulnerabilidad social. Santiago: CEPAL, 2000. Disponível em: https://repositorio.cepal.org/server/api/core/bitstreams/d203624a-eb5f-440b-ab9f-86c5db0fafb7/content
- KAZTMAN, R.; FILGUEIRA, C. Marco conceptual sobre activos, vulnerabilidad y estructuras de oportunidades. Montevideo: CEPAL, 1999. (LC/MVD/R.176/Rev.1). Disponível em: https://repositorio.cepal.org/handle/11362/28663
- LUSTIG, N. Economic shocks, inequality and poverty: the need for safety nets. Washington, D.C.: Inter-American Development Bank, 1998. DOI: https://dx.doi.org/10.18235/0006886
- MOSER, C. O. N. The asset vulnerability framework: reassessing urban poverty reduction strategies. World Development, v. 26, n. 1, p. 1-19, jan. 1998. DOI: https://doi.org/10.1016/S0305-750X(97)10015-8
- PIZARRO, R. La vulnerabilidad social y sus desafíos: una mirada desde América Latina. Santiago: CEPAL, División de Estadística y Proyecciones Económicas, 2001. (Serie Estudios Estadísticos y Prospectivos, n. 6). Disponível em: https://repositorio.cepal.org/handle/11362/4762
- ROWNTREE, B. S. Poverty: a study of town life. London: Macmillan, 1901. Disponível em: https://archive.org/details/povertyastudyto02rowngoog

<br>

### 19.2. O "normal" que muda: adaptação e ponto de referência

Por que comparar com um "normal recente", e não só com a série inteira: a base da janela móvel.

- CRETTAZ, E.; SUTER, C. The impact of adaptive preferences on subjective indicators: an analysis of poverty indicators. Social Indicators Research, v. 114, n. 1, p. 139-152, 2013. Disponível em: https://www.jstor.org/stable/24719530
- ELSTER, J. Sour grapes: studies in the subversion of rationality. Cambridge: Cambridge University Press, 2016. DOI: https://doi.org/10.1017/CBO9781316494172
- KŐSZEGI, B.; RABIN, M. A model of reference-dependent preferences. The Quarterly Journal of Economics, v. 121, n. 4, p. 1133-1165, nov. 2006. DOI: https://doi.org/10.1093/qje/121.4.1133
- PAULY, D. Anecdotes and the shifting baseline syndrome of fisheries. Trends in Ecology and Evolution, v. 10, n. 10, p. 430, 1995. DOI: https://doi.org/10.1016/S0169-5347(00)89171-5

<br>

### 19.3. Indicadores compostos: pesos, robustez e ordenação

Como juntar indicadores, escolher pesos e testar o quanto eles mudam o resultado, inclusive ao ordenar regiões.

- DAWES, R. M. The robust beauty of improper linear models in decision making. American Psychologist, v. 34, n. 7, p. 571-582, 1979. DOI: https://doi.org/10.1037/0003-066X.34.7.571
- GOLDSTEIN, H.; SPIEGELHALTER, D. J. League tables and their limitations: statistical issues in comparisons of institutional performance. Journal of the Royal Statistical Society: Series A, v. 159, n. 3, p. 385-443, 1996. DOI: https://doi.org/10.2307/2983325
- GRECO, S.; ISHIZAKA, A.; TASIOU, M.; TORRISI, G. On the methodological framework of composite indices: a review of the issues of weighting, aggregation, and robustness. Social Indicators Research, v. 141, n. 1, p. 61-94, 2019. DOI: https://doi.org/10.1007/s11205-017-1832-9
- JOLLIFFE, I. T. Principal component analysis. 2. ed. New York: Springer, 2002. (Springer Series in Statistics). DOI: https://doi.org/10.1007/b98835
- OECD/EUROPEAN UNION/EC-JRC. Handbook on constructing composite indicators: methodology and user guide. Paris: OECD Publishing, 2008. DOI: https://doi.org/10.1787/9789264043466-en
- PARUOLO, P.; SAISANA, M.; SALTELLI, A. Ratings and rankings: voodoo or science? Journal of the Royal Statistical Society: Series A, v. 176, n. 3, p. 609-634, 2013. DOI: https://doi.org/10.1111/j.1467-985X.2012.01059.x
- SAISANA, M.; SALTELLI, A.; TARANTOLA, S. Uncertainty and sensitivity analysis techniques as tools for the quality assessment of composite indicators. Journal of the Royal Statistical Society: Series A, v. 168, n. 2, p. 307-323, 2005. DOI: https://doi.org/10.1111/j.1467-985X.2005.00350.x
- SALTELLI, A. Composite indicators between analysis and advocacy. Social Indicators Research, v. 81, n. 1, p. 65-77, 2007. DOI: https://doi.org/10.1007/s11205-006-0024-9

<br>

### 19.4. Índices de estresse e de monitoramento

Índices parecidos em outras áreas (finanças, clima e atividade econômica). O SPI, usado para medir secas, inspirou as faixas de score.

- BILLIO, M.; GETMANSKY, M.; LO, A. W.; PELIZZON, L. Econometric measures of connectedness and systemic risk in the finance and insurance sectors. Journal of Financial Economics, v. 104, n. 3, p. 535-559, 2012. DOI: https://doi.org/10.1016/j.jfineco.2011.12.010
- CHETTY, R.; FRIEDMAN, J. N.; STEPNER, M.; OPPORTUNITY INSIGHTS TEAM. The economic impacts of COVID-19: evidence from a new public database built using private sector data. The Quarterly Journal of Economics, v. 139, n. 2, p. 829-889, 2024. DOI: https://doi.org/10.1093/qje/qjad048
- HAKKIO, C. S.; KEETON, W. R. Financial stress: what is it, how can it be measured, and why does it matter? Federal Reserve Bank of Kansas City, Economic Review, v. 94, n. 2, p. 5-50, 2009. Disponível em: https://www.kansascityfed.org/documents/1392/2009-Financial%20Stress:%20What%20Is%20It,%20How%20Can%20It%20Be%20Measured,%20and%20Why%20Does%20It%20Matter%3F.pdf
- HOLLÓ, D.; KREMER, M.; LO DUCA, M. CISS - a composite indicator of systemic stress in the financial system. Frankfurt: European Central Bank, 2012. (ECB Working Paper, n. 1426). Disponível em: https://www.ecb.europa.eu/pub/pdf/scpwps/ecbwp1426.pdf
- MCKEE, T. B.; DOESKEN, N. J.; KLEIST, J. The relationship of drought frequency and duration to time scales. In: CONFERENCE ON APPLIED CLIMATOLOGY, 8., 1993, Anaheim. Proceedings (...). Boston: American Meteorological Society, 1993. p. 179-184. Disponível em: https://www.droughtmanagement.info/literature/AMS_Relationship_Drought_Frequency_Duration_Time_Scales_1993.pdf
- SVOBODA, M.; HAYES, M.; WOOD, D. Standardized Precipitation Index: user guide. Geneva: World Meteorological Organization, 2012. (WMO-No. 1090). Disponível em: https://digitalcommons.unl.edu/droughtfacpub/209/

<br>

### 19.5. Séries temporais e revisão de dados

Projeção dos meses sem dado, valores fora do comum e revisão do que já foi publicado.

- BOX, G. E. P.; JENKINS, G. M.; REINSEL, G. C.; LJUNG, G. M. Time series analysis: forecasting and control. 5. ed. Hoboken: Wiley, 2015.
- CHEN, C.; LIU, L.-M. Joint estimation of model parameters and outlier effects in time series. Journal of the American Statistical Association, v. 88, n. 421, p. 284-297, 1993. DOI: https://doi.org/10.1080/01621459.1993.10594321
- CROUSHORE, D.; STARK, T. A real-time data set for macroeconomists. Journal of Econometrics, v. 105, n. 1, p. 111-130, 2001. DOI: https://doi.org/10.1016/S0304-4076(01)00072-0
- HAMILTON, J. D. A new approach to the economic analysis of nonstationary time series and the business cycle. Econometrica, v. 57, n. 2, p. 357-384, 1989. DOI: https://doi.org/10.2307/1912559
- HYNDMAN, R. J.; KHANDAKAR, Y. Automatic time series forecasting: the forecast package for R. Journal of Statistical Software, v. 27, n. 3, p. 1-22, 2008. DOI: https://doi.org/10.18637/jss.v027.i03

<br>

### 19.6. As áreas do índice

Referências sobre as áreas do IEPB. A área de cada uma está no fim, entre parênteses.

- ALFRADIQUE, M. E. et al. Internações por condições sensíveis à atenção primária: a construção da lista brasileira como ferramenta para medir o desempenho do sistema de saúde (Projeto ICSAP - Brasil). Cadernos de Saúde Pública, v. 25, n. 6, p. 1337-1349, 2009. DOI: https://doi.org/10.1590/S0102-311X2009000600016 (**Saúde**)
- BOARDMAN, B. Fuel poverty: from cold homes to affordable warmth. London: Belhaven Press, 1991. (**Energia**)
- CASE, A.; DEATON, A. Rising morbidity and mortality in midlife among white non-Hispanic Americans in the 21st century. Proceedings of the National Academy of Sciences, v. 112, n. 49, p. 15078-15083, 2015. DOI: https://doi.org/10.1073/pnas.1518393112 (**Saúde**)
- DIEESE. Metodologia da Pesquisa Nacional da Cesta Básica de Alimentos: janeiro de 2016. São Paulo: DIEESE, 2016. Disponível em: https://www.dieese.org.br/metodologia/metodologiaCestaBasica2016.pdf (**Custo de vida**)
- LAGI, M.; BERTRAND, K. Z.; BAR-YAM, Y. The food crises and political instability in North Africa and the Middle East. arXiv:1108.2455, 2011. DOI: https://doi.org/10.48550/arXiv.1108.2455 (**Custo de vida**)
- LUSARDI, A.; SCHNEIDER, D. J.; TUFANO, P. Financially fragile households: evidence and implications. Cambridge, MA: National Bureau of Economic Research, 2011. (NBER Working Paper, n. 17072). DOI: 10.3386/w17072. Disponível em: https://www.nber.org/papers/w17072 (**Crédito e inadimplência**)
- RUHM, C. J. Are recessions good for your health? The Quarterly Journal of Economics, v. 115, n. 2, p. 617-650, 2000. DOI: https://doi.org/10.1162/003355300554872 (**Saúde**)
- SOARES, F. V.; RIBAS, R. P.; OSÓRIO, R. G. Evaluating the impact of Brazil's Bolsa Família: cash transfer programs in comparative perspective. Latin American Research Review, v. 45, n. 2, p. 173-190, 2010. Disponível em: https://www.jstor.org/stable/27919200 (**Benefícios sociais**)
- ULYSSEA, G. Firms, informality, and development: theory and evidence from Brazil. American Economic Review, v. 108, n. 8, p. 2015-2047, 2018. DOI: https://doi.org/10.1257/aer.20141745 (**Trabalho**)

<br>

### 19.7. Regiões e comparação entre territórios

A divisão em nove regiões e os cuidados ao comparar territórios, na página Contrastes.

- AZZONI, C. R. Economic growth and regional income inequality in Brazil. The Annals of Regional Science, v. 35, n. 1, p. 133-152, 2001. DOI: https://doi.org/10.1007/s001680000038
- CROCCO, M.; FARIA-SILVA, F.; PAULO-REZENDE, L.; RODRÍGUEZ-FUENTES, C. J. Banks and regional development: an empirical analysis on the determinants of credit availability in Brazilian regions. Regional Studies, v. 48, n. 5, p. 883-895, 2014. DOI: https://doi.org/10.1080/00343404.2012.697141
- FOTHERINGHAM, A. S.; WONG, D. W. S. The modifiable areal unit problem in multivariate statistical analysis. Environment and Planning A, v. 23, n. 7, p. 1025-1044, 1991. DOI: https://doi.org/10.1068/a231025
- LEMOS, M. B.; DINIZ, C. C.; GUERRA, L. P.; MORO, S. A nova configuração regional brasileira e sua geografia econômica. Estudos Econômicos, v. 33, n. 4, p. 665-700, 2003. DOI: https://doi.org/10.1590/S0101-41612003000400003
- RAO, J. N. K.; MOLINA, I. Small area estimation. 2. ed. Hoboken: Wiley, 2015. DOI: https://doi.org/10.1002/9781118735855
- SILVEIRA, M. L. Diferencias regionales en el territorio brasileño: perspectiva diacrónica y sincrónica. Scripta Nova, v. XI, n. 244, 2007. Disponível em: https://www.ub.edu/geocrit/sn/sn-244.htm
- WENNBERG, J.; GITTELSOHN, A. Small area variations in health care delivery. Science, v. 182, n. 4117, p. 1102-1108, 1973. DOI: https://doi.org/10.1126/science.182.4117.1102

<br>

### 19.8. Difusão e contribuição

Como medir se um movimento está espalhado e como dividir a mudança de um total entre as suas partes.

- ANG, B. W. Decomposition analysis for policymaking in energy: which is the preferred method? Energy Policy, v. 32, n. 9, p. 1131-1139, 2004. DOI: https://doi.org/10.1016/S0301-4215(03)00076-4 (**Contribuição**)
- MOORE, G. H. Diffusion indexes, rates of change, and forecasting. In: MOORE, G. H. (ed.). Business cycle indicators, volume 1. Princeton: Princeton University Press, 1961. p. 282-293. Disponível em: https://www.nber.org/books-and-chapters/business-cycle-indicators-volume-1/diffusion-indexes-rates-change-and-forecasting (**Difusão**)
- OWYANG, M. T.; PIGER, J.; WALL, H. J. Business cycle phases in U.S. states. The Review of Economics and Statistics, v. 87, n. 4, p. 604-616, 2005. DOI: https://doi.org/10.1162/003465305775098198 (**Difusão**)
- SHORROCKS, A. F. Inequality decomposition by factor components. Econometrica, v. 50, n. 1, p. 193-211, 1982. DOI: https://doi.org/10.2307/1912537 (**Contribuição**)

<br>

### 19.9. Dados abertos e citação

Boas práticas para publicar dados e código de forma que possam ser reutilizados e citados.

- SMITH, A. M.; KATZ, D. S.; NIEMEYER, K. E.; FORCE11 SOFTWARE CITATION WORKING GROUP. Software citation principles. PeerJ Computer Science, v. 2, e86, 2016. DOI: https://doi.org/10.7717/peerj-cs.86
- WILKINSON, M. D. et al. The FAIR Guiding Principles for scientific data management and stewardship. Scientific Data, v. 3, 160018, 2016. DOI: https://doi.org/10.1038/sdata.2016.18
