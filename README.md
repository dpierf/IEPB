# IEPB: Índice de Estresse Populacional Brasileiro

Índice composto, com periodicidade mensal, que mede o estresse econômico-social da população brasileira a partir de registros administrativos de alta frequência. Não é um índice de pobreza estrutural (como o MPI-LA), mas um termômetro de **estresse conjuntural**: o quanto os mecanismos de proteção e absorção de choques (crédito, emprego formal, benefícios sociais, saúde) estão sendo acionados ou esgotados em relação ao histórico observado.

Este README documenta, com o máximo de detalhe possível, os detalhes metodológicos, a estrutura de resultados, e a arquitetura de pipeline construída até o momento, servindo tanto como manual de uso quanto como registro do processo de construção.

---

## Autoria

**Pier Francesco De Maria**  

[![Lattes](https://img.shields.io/badge/Lattes-CNPq-blue)](http://lattes.cnpq.br/8532403786219091)   [![ORCID](https://img.shields.io/badge/ORCID-0000--0003--1389--3082-green)](https://orcid.org/0000-0003-1389-3082)   [![Email](https://img.shields.io/badge/Email-dpierf%40gmail.com-red)](mailto:dpierf@gmail.com)   [![LinkedIn](https://img.shields.io/badge/LinkedIn-Pier%20F.%20De%20Maria-blue?logo=linkedin)](https://www.linkedin.com/in/dpierf)

---

## Visão conceitual do índice

### Elementos gerais 

O IEPB não mede o estoque de privação de uma população em um dado momento (o que a literatura de pobreza e vulnerabilidade social chama de vulnerabilidade **estrutural**, que é o terreno de indicadores sociais como o MPI-LA, que mede educação, saneamento, trabalho como *status*, etc.). Em vez disso, mede vulnerabilidade **conjuntural**: a intensidade com que os mecanismos de proteção contra choques econômicos estão sendo esgotados *agora* em relação ao normal histórico.

Cada uma das 7 áreas do índice é, na prática, um sinal de erosão de algum tipo de "buffer":
1. **Crédito**: substituição de renda por endividamento ou crédito mais caro
2. **Inadimplência**: esgotamento da capacidade de honrar dívidas de diversos tipos
3. **Benefícios sociais**: acionamento da rede estatal porque os recursos próprios já não bastam
4. **Saúde**: efeitos da tensão conjuntural em condições com causas externas
5. **Trabalho/informalidade**: deterioração do vínculo formal de trabalho e suas proteções
6. **Energia**: encarecimento do uso de serviços básicos como energia e gás de cozinha
7. **Custo de Vida**: erosão do poder de compra medida pelo custo de aluguel e cesta-básica

Essa distinção tem uma implicação metodológica importante, documentada como limitação: como o IEPB é construído inteiramente de proxies administrativas, ele capta estresse **na medida em que essa população interage com sistemas formais** (SCR, CAGED, CadÚnico, SUS, INSS). A vulnerabilidade mais extrema (da população totalmente fora desses sistemas) pode gerar *menos* sinal administrativo, pois essas pessoas podem não aparecer em algumas ou em todas as 7 áreas acima. O IEPB é um termômetro de estresse conjuntural para quem tem algum grau de inserção formal, não um substituto para medidas de privação direta (uni e multidimensional) na margem mais excluída.

### As 7 áreas e seus indicadores

| Área | Indicadores | Variância explicada (PCA) | Origem (safra) |
|---|---|---|---|
| `credito` | cheque_especial_saldo, comprometimento_renda_familias, rotativo_cartao_saldo, concessoes_pessoal_nao_consignado, juros_cartao_rotativo, consignado_inss_concessoes | 39,8% | 2005-03 |
| `inadimplencia` | inadimplencia_total_pf, scr_inadimplencia_pf_ratio, scr_ativo_problematico_pf_ratio, inadimplencia_pessoal_nao_consignado_pf, cheques_sem_fundo_quantidade, inadimplencia_cheque_especial_pf, inadimplencia_cartao_rotativo_pf | 66,3% | 2011-03 |
| `beneficios_sociais` | bpc_idosos, bpc_pcd, cadunico_familias_acima_meio_sm, auxilio_doenca_concedidos, bolsa_familia_familias, cadunico_familias_baixa_renda, bolsa_familia_valor, beneficios_indeferidos_contagem | 31,7% | 2006-01 |
| `saude` | internacoes_desnutricao, internacoes_causas_evitaveis, internacoes_alcool, mortalidade_infantil_evitaveis, obitos_causas_externas, suicidio | 35,7% | 2008-01 |
| `trabalho_informalidade` | caged_rotatividade_ratio, caged_demissao_sjc, pnad_massa_rendimento_real, pnad_taxa_informalidade | 31,5% | 2003-01 |
| `energia_combustiveis` | energia_suspensoes, glp_p13_preco_medio, energia_inadimplencia_pct | 49,2% | 2005-05 |
| `custo_vida` | sm_necessario_ratio, cesta_basica_sm_ratio, cesta_basica_desvio_sm, aluguel_residencial_var | 66,9% | 2003-01 |

**Importante**: nem todos os indicadores de cada área estão disponíveis desde o início da cobertura temporal (por exemplo, o SCR contém dados públicos a partir de 2012-07). Para outras áreas, optou-se por iniciar a coleta de dados entre 2003 e 2008 (por exemplo, dados do DataSUS). Todos os indicadores têm coleta concomitante a partir de 2013-08, safra na qual se inicia a série história do IEPB.

### Decomposição IEPB-P / IEPB-R

É possível decompor o resultado do IEPB em duas áreas relevantes de análise: Pressão de Custos (IEPB-P) e Risco Social (IEPB-R). Na primeira área, constam os indicadores relacionados mais diretamente à pressão econômica: concessão de crédito, pressão de preços e custo de serviços (i.e. energia), infraestrutura (i.e. aluguel) e cesta-básica. Na segunda, por sua vez, estão os indicadores relativos a questões sociais: acesso a mercado de trabalho, nível de informalidade, inadimplência, concessão de benefícios e indicadores de saúde.

```r
AREAS_PRESSAO_CUSTO <- c('custo_vida', 'energia_combustiveis', 'credito')
AREAS_RISCO_SOCIAL  <- c('trabalho_informalidade', 'inadimplencia', 'beneficios_sociais', 'saude')
```

**IEPB-P (Pressão de Custo)** e **IEPB-R (Risco Social)** são padronizados com a **mesma** média/desvio do `iepb_peso_igual` bruto (não cada um com a sua), de forma que a decomposição `(iepb_p*3 + iepb_r*4)/7 == iepb_peso_igual` seja exata (verificado em código, diferença de ordem de `1e-16`, i.e., ruído de ponto flutuante).

**Importante**: essa divisão P/R deve ser tratada como uma *decomposição conceitual com validade de face*, não como um achado estatisticamente provado. O meta-PCA, que deveria servir de embasamento para este split, mostrou-se instável a cada execução. Portanto, esta divisão não tem evidência estatística formal, mas sim base econômica-social para demostrar a decomposição de pressões por grupos explicativos teoricamente relevantes.

---

## Construção estatística

### Processo básico

1. **PCA por área** (PC1): feito independentemente para cada uma das 7 áreas, sobre os indicadores já transformados (nível ou variação anual, conforme a série), tem por objetivo mostrar a importância de cada indicador para explicar a área da qual ele participa.
2. **Padronização**: dois esquemas paralelos: z-score **histórico** (toda a série) e z-score em **janela móvel de 30 meses** (a qual parte da premissa da existência de um "normal recente", o qual muda após 24-36 meses).
3. **Combinação em índice único**: três métodos calculados em paralelo:
   - **Peso igual**: média simples dos 7 z-scores de área;
   - **Peso arbitrário**: pesos definidos a priori (este é o **método oficial**, usado como `iepb_peso_arb`/`iepb_final`);
   - **Meta-PCA**: PCA sobre os 7 scores de área, usado **apenas como diagnóstico**, nunca como peso oficial (ver nota de instabilidade acima).
4. **Robustez confirmada**: `cor(peso_igual, peso_arb)` permanece extremamente estável em todas as execuções de teste, mesmo quando o meta-PCA mudava de composição. Isto evidencia que o índice oficial não depende da fragilidade do meta-PCA.

### Transformações (nível vs. variação anual)

Regra geral aplicada: séries cuja **variação** carrega sinal cíclico relevante (ex.: `suicidio`, cujos picos de aceleração variam de fato ao longo do tempo) usam variação anual (YoY). Séries cuja variação é praticamente constante e não-informativa (ex.: `nascimentos_maes_adolescentes`, queda secular de taxa quase fixa) foram excluídas da PCA por esse motivo. Séries que já são razão/percentual (ex.: `pnad_taxa_informalidade`) usam **nível direto**, não YoY — aplicar variação percentual sobre uma razão já normalizada tem sensibilidade não-linear ao nível de base, o que foi investigado e evitado (ver histórico de bugs, caso do CAGED/PME).

### Percentil empírico e faixas de score

O z-score final (tanto o global quanto o de janela móvel) varia, na grande maioria dos meses, entre -2 e +2, o que tem baixo poder de comunicação para público amplo, se comparado a escalas como Gini (0 a ~1) ou MPI-LA (0 a 1). Para tal, foram adotadas duas estratégias de comunicação para ampliar a compreensão dos resultados obtidos.
- Construção de **percentil empírico** (`ecdf()`, sem suposição de forma) em vez da CDF normal (`Φ(z)`), que assumiria unimodalidade
- Elaboração de **faixas de score** a partir de cortes fixos em z, sendo inspirada no SPI (Standardized Precipitation Index)

```r
faixa_IEPB = case_when(
  z_score < -1.5 ~ 'Estresse muito baixo',
  z_score < -0.5 ~ 'Estresse baixo',
  z_score <  0.5 ~ 'Estresse normal',
  z_score <  1.5 ~ 'Estresse elevado',
  TRUE           ~ 'Estresse crítico'
)
```

### Produto final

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

Para uso final, recomendam-se os indicadores abaixo:
- O indicador de janela completa (`iepb_peso_arb`) narra a situação observada em relação a todo o período coberto, comparando períodos entre si de forma absoluta.
- O indicador de janela móvel (`iepb_peso_arb_zm`) narra a situação percebida comparando conjuntura relevante, dando mais ênfase a momentos críticos conjunturais.
- Os respectivos sub-indicadores (`iepb_r`, `iepb_p`, `iepb_r_zm` e `iepb_p_zm`) que facilitam a avaliação conjuntural conjunta das duas áreas socioeconômicas.
- Os resultados por faixa (`iepb_faixa` e `iepb_faixa_zm`) que permitem observar a percepção categórica do nível de estresse percebido em cada safra.

Sugere-se a utilização conjunta dos indicadores de janela completa e de janela móvel, pois cada um compensa o ponto cego do outro: o indicador de janela completa dilui choques passados frente a eventos futuros de maior magnitude absoluta (um choque forte em termos absolutos, mas comparativamente pequeno perto de crises maiores ocorridas depois, aparece esmaecido no z-score histórico); o indicador de janela móvel, por sua vez, pode "normalizar" choques que se prolongam além da própria janela de referência, passando a tratar como normal aquilo que já dura tempo suficiente para ser absorvido na régua de comparação local. Não são duas leituras redundantes do mesmo fenômeno, mas dois instrumentos com vieses opostos e complementares: de um lado, o histórico é a leitura correta para comparar magnitude de estresse entre períodos distantes; de outro, a janela móvel é a leitura correta para captar a conjuntura tal como vivida no momento, sem o benefício retrospectivo de saber que choques maiores viriam depois.

**Importante:** Por *default*, a janela móvel tem tamanho de 30 meses. Este valor pode ser alterado no campo `janela_movel_meses` do arquivo `config/pipeline.yml`, para refletir a análise de janela desejada; recomenda-se utilizar janelas de no mínimo 24 e no máximo 36 meses, para capturar efeitos conjunturais se propagando e dissipando no médio-prazo. Valores muito baixos deixam a janela mais cega se ocorrerem eventos de maior duração, enquanto valores muito altos deixam a janela mais próxima do indicador global.

---

## Validação externa

Feita em `10_validacao.R`, separado de `11_visualizacao.R`.

- **Validação convergente**: correlação com **IBC-Br** (BCB, série 24363): `cor ≈ 0,58`. CCF mostra pico de antecipação em **lag -3** (IEPB antecipa o IBC-Br em ~3 meses) de forma consistente entre rodadas.
- **Validação discriminante**: correlação com **ICC invertido** (FGV, série 4393, polaridade invertida para avaliar "estresse"): `cor ≈ -0,26`. Padrão mais achatado (sem pico destacado de lag), mas direção consistente — o IEPB é independente do sentimento subjetivo do consumidor, como esperado de um índice baseado em dado administrativo, não em pesquisa de opinião.

---

## Estrutura de pastas do projeto

```
IEPB/
├── IEPB.Rproj                      # cria a 'âncora' do projeto para RStudio/here/renv
├── .Rprofile                       # ativa o renv automaticamente ao abrir o projeto
├── .here                           # âncora explícita para here::here()
├── .renvignore                     # pastas que o renv não precisa escanear
├── .gitignore
├── renv.lock                       # manifesto de dependências (versões exatas)
├── renv/
│   ├── activate.R
│   ├── settings.json
│   └── library/                    # NÃO versionado
├── config/
│   ├── pipeline.yml                # interface de parametrização do pipeline
│   ├── beps_catalogo.csv           # catálogo manual de links do BEPS (Previdência) para 03_beneficios.R
│   ├── indeferidos_catalogo.csv    # catálogo manual de links de benefícios indeferidos INSS (Previdência) para 03_beneficios.R
│   └── icsap_cids.csv              # CIDs de causas evitáveis (ICSAP) para 04_saude.R
├── data/
│   ├── raw/                        # NÃO versionado: contém CSVs brutos + cache .rds por script
│   │   └── input/
│   │       ├── 02_inadimplencia/
│   │       ├── 03_beneficios/
│   │       ├── 04_saude/
│   │       ├── 05_trabalho/
│   │       ├── 06_servicos/
│   │       └── 07_custos/
│   └── processed/                  # versionado: CSVs finais (iepb_final.csv, etc.) para análise de resultados
├── R/
│   ├── 00_rodar_pipeline.R         # único arquivo que precisa ser aberto para execução do pipeline
│   ├── orquestrador/
│   │   └── 00_orquestrador.R       # toda a lógica interna do pipeline
│   ├── coleta/                     # scripts 01-07: coleta de dados, preparação de arquivos CSVs brutos
│   └── processamento/              # scripts 08-11: tratamento de dados, normalização, testagem e visualização
├── output/
│   └── figuras/                    # NÃO versionado: PNGs recriados a cada execução
├── logs/                           # NÃO versionado: um .log por script, por execução
└── tools/
    └── 7za.exe                     # NÃO versionado: dependência externa documentada abaixo
```

### Nota sobre `01_credito.R`: sem pasta de cache

Diferente dos outros 6 scripts de coleta, `01_credito.R` não tem `DIR_CACHE`. O código faz busca direto da API do BCB (`rbcb`) toda vez, sem persistir nada localmente. Isso é intencional (a API é rápida e barata) e relevante para o mecanismo `anos_revisar` (ver seção do orquestrador): não há nada para esse script limpar.

---

## O pipeline: scripts 01 a 11

### Fase 1 - coleta (01-07): cada um busca e grava um CSV bruto em `data/raw/`

| Script | Área(s) | Fontes principais |
|---|---|---|
| `01_credito.R` | credito | BCB (SGS, via `rbcb`) |
| `02_inadimplencia.R` | inadimplencia | BCB + SCR.data (dados-base desde 2012-06) |
| `03_beneficios.R` | beneficios_sociais | BEPS (Boletim Estatístico da Previdência Social), Bolsa Família/Auxílio Brasil e CadÚnico (SAGI/MDS), BPC (scraping HTML), Requerimentos Pendentes e Benefícios Indeferidos (INSS) |
| `04_saude.R` | saude | SIH (internações, DataSUS, por UF/mês), SINASC (nascimentos, DataSUS, por UF/ano), SIM (óbitos, DataSUS, por UF/ano) |
| `05_trabalho.R` | trabalho_informalidade | CAGED (antigo e novo layout), MEI (scraping), PNAD Contínua (SIDRA, com expansão histórica via PME 2003-2015) |
| `06_servicos.R` | energia_combustiveis | ANEEL (inadimplência de energia), ANP (preço de GLP-13) |
| `07_precos.R` | custo_vida | DIEESE (cesta básica por cidade, salário mínimo), IBGE/SIDRA (INPC-aluguel) |

Todos os 7 scripts compartilham o mesmo padrão inicial

```r
DATA_INICIO <- Sys.getenv('IEPB_DATA_INICIO', unset = '<data padrão de cada script>')
```

e terminam com `merge_e_gravar(dados_novos, ARQUIVO_SAIDA)` em vez de `write_csv()` direto. Foi desenvolvida a função `merge_e_gravar`, que funde por chave (`data`, `area`, `serie`) com o CSV existente, preservando o histórico fora do período reprocessado (ver histórico de bugs, "sobrescrita vs. merge").

### Fase 2 - processamento (08-11): sempre roda, estritamente sequencial e bloqueante

| Script | Função |
|---|---|
| `08_normalizacao.R` | Lê os 7 CSVs brutos, remove safras com dados excepcionais, aplica transformações (nível/YoY), imputa meses faltantes via SARIMA, grava `indicadores_normalizados.csv` |
| `09_indicador.R` | PCA por área, combinação em índice (peso igual/arbitrário/meta-PCA), decomposição P/R, percentil empírico e faixas, grava `iepb_final.csv` e diagnósticos |
| `10_validacao.R` | Busca ICC/IBC-Br (BCB), calcula correlações e CCF, grava `iepb_validacao_mensal.csv` |
| `11_visualizacao.R` | Lê os CSVs de `09`/`10`, gera as figuras de análise do indicador em `output/figuras/` |

### O orquestrador - por que existe?

Automatiza um conjunto de regras que, sem ele, dependeriam inteiramente da memória de quem opera o pipeline. Por exemplo, `04_saude.R` não pode processar um ano além do que sua defasagem permite sem quebrar; os catálogos manuais em `config/` ficam silenciosamente incompletos se não forem atualizados; a saúde tem defasagem de até 2 anos, então "atualizar 2026" de fato exige pedir a partir de 2024; rodar os 11 scripts na mesma sessão R quebraria por colisão de nomes de variável.

#### Decisões de arquitetura

- **Cada script roda como subprocesso `Rscript` isolado** (`system2()`), não via `source()` na mesma sessão, pois, praticamente, todo script reutiliza os mesmos nomes de variável (`DIR_CACHE`, `ARQUIVO_SAIDA`, `dados_raw`, etc.) que colidiriam se compartilhassem ambiente.
- **Fase 1 (coleta) é não-bloqueante entre scripts**: uma falha em `04` não impede que `01-03, 05-07` continuem, porque são independentes entre si.
- **Fase 2 (processamento) é sequencial e bloqueante**: falha em qualquer etapa interrompe tudo, porque `09` depende do `08`, `10` depende do `09`, etc.
- **Logs individuais por script**, com timestamp e duração, gravados em `logs/`.
- **Separação YAML (configuração) / lógica (código)**: o usuário comum só edita `config/pipeline.yml`; a lógica interna vive em `R/orquestrador/00_orquestrador.R`, carregada num **ambiente oculto** (via `new.env()` + `source(..., local = ...)` + `attach()`) para não poluir visualmente o Global Environment do RStudio.

#### Funções principais de `00_orquestrador.R`

- `filtrar_anos_validos(anos)`: descarta anos no futuro de qualquer lista de anos recebida (usado tanto por `limpar_cache_revisao` quanto por `calcular_data_reprocessamento_efetiva`, para que os dois nunca discordem sobre o que é válido).
- `verificar_configs(limite_dias)`: confere a idade dos 3 catálogos manuais; alerta e pede confirmação interativa se estiverem desatualizados.
- `limpar_cache_revisao(anos_validos)`: varre todas as subpastas de `data/raw/input/` e apaga qualquer `.rds` cujo nome contenha um dos anos (regex com bordas, para não confundir "2024" com parte de um número maior).
- `calcular_data_reprocessamento_efetiva(data_config, anos_validos)`: deriva o piso efetivo de reprocessamento como o menor entre a data configurada e `1º de janeiro do menor ano em anos_revisar`. Isto evita que o cache seja apagado sem que o laço de busca volte a cobri-lo.
- `rodar_script(caminho, parar_se_falhar)`: dispara um script como subprocesso, capturando log e código de saída.
- `mostrar_configuracao(cfg)`: imprime a configuração ativa no console antes de rodar, para conferência sem precisar abrir o YAML.
- `executar_pipeline(cfg)`: orquestra as duas fases, na ordem correta.

---

## Configuração via `pipeline.yml`

Único arquivo que um usuário comum precisa editar.

```yaml
default:
  rodar_coleta: true

  # A partir de que ano os dados devem ser comparados para eventual substituicao?
  # 0 = ano corrente
  ano_reprocessamento: 0

  # Que anos precisam ser apagados e refeitos por inteiro, mesmo com cache valido?
  # Colocar todos os anos necessários em uma lista. [0] = ano corrente
  anos_revisar: [0]

  # Quantos dias desde a última atualizacao dos CSV de configuracao para que sejam aceitos sem revisar?
  limite_dias_config: 7

  # Quantos dias os caches dos grupos 05, 06 e 07 podem ser reaproveitado sem nova busca?
  # 0 = desativa esse cache por completo
  dias_validade_cache: 0
  
  # Qual o tamanho da janela movel (em meses) usada para o z-score "recente"?
  # Recomenda-se entre 24 e 36 meses
  janela_movel_meses: 30
```

### Convenção de valores

- Um ano específico (ex.: `2024`) refere-se literalmente àquele ano.
- **`0`** (para `ano_reprocessamento`) e **`[0]`** (para `anos_revisar`) são resolvidos como o ano corrente **no momento da execução**. Isto permite uma rotina recorrente (mensal, por exemplo) sem precisar editar o YAML a cada virada de ano.
- **`~`** (para `ano_reprocessamento`) e **`[]`** (para `anos_revisar`) significam "nenhum". Isto não tem efeito sobre a coleta, fazendo com que tudo seja coletado, desde a data inicial existente em cada script de `01` a `07`.

### Distinção conceitual entre `ano_reprocessamento` e `anos_revisar`

- **`ano_reprocessamento`** é um **piso de busca**: "a partir de quando devo procurar". Não apaga nada: para fontes com cache já bem-sucedido, o cache continua sendo usado (exceto para o ano corrente, que algumas fontes sempre rebuscam por regra própria). Serve principalmente para **preencher lacunas**.
- **`anos_revisar`** é uma lista de anos em que **não se confia** no que já está guardado: apaga o `.rds` correspondente e força rebusca real, mesmo do que já tinha dado certo antes. É a única ferramenta que captura revisão retroativa silenciosa de uma fonte externa.
- **Composição**: como o piso efetivo de `ano_reprocessamento` é sempre puxado para baixo pelo menor valor em `anos_revisar`, configurar `anos_revisar` com um ano isolado e distante (ex.: `[2019]`) amplia a janela de busca de **todas** as fontes que respeitam `data_reprocessamento` até hoje. Isto é inofensivo para fontes com cache (os anos intermediários já estão salvos), mas gera rebusca real nas poucas fontes sem cache algum (a API do BCB).

### Lembrete automático de defasagem de saúde

Se a data efetiva de reprocessamento ficar a menos de 2 anos do presente, o orquestrador imprime um aviso: SIH tem defasagem de ~3 meses, SINASC e SIM de ~2 anos calendários (em 2026, temos dados até 12/2024). Pedir "só o ano corrente" faz SINASC/SIM não processarem **nada** daquele ano (proteção contra sequência invertida, ver histórico de bugs) — para capturar revisões recentes em saúde, a configuração precisa cobrir pelo menos `ano_atual - 2`.

---

## Executando o pipeline

### Uso mensal (manutenção: CSVs já existem em `data/raw/`)

Configure apenas os parâmetros abaixo do arquivo `config/pipeline.yml` para os valores indicados:

```yaml
rodar_coleta: true
ano_reprocessamento: 0
anos_revisar: [0]
```

Abra `R/00_rodar_pipeline.R` e execute. A configuração ativa é impressa no console antes de qualquer coisa rodar, para conferência.

### Primeira execução (bootstrap: sem CSVs prévios)

Altere apenas os parâmetros abaixo do arquivo `config/pipeline.yml` para os valores indicados:

```yaml
rodar_coleta: true
ano_reprocessamento: ~
anos_revisar: []
```

Isso faz cada uma das 7 fontes buscar seu histórico completo desde a origem (2003 a 2012, dependendo da fonte), não apenas o ano corrente. **Esperado: execução de várias horas**, sobretudo em `04_saude.R` (dados por UF/mês desde 2008) e `05_trabalho.R` (CAGED/MEI mensal desde 2007-2009). Como a coleta é não-bloqueante entre fontes, falhas pontuais de rede em meses específicos não interrompem o processo. Verifique os logs depois e reexecute se necessário.

**Após o bootstrap, volte para a configuração de manutenção/uso mensal acima.** Deixar `~`/`[]` permanentemente faz toda execução futura reprocessar décadas de histórico desnecessariamente — inofensivo para fontes com cache, mas desperdício real de rede para as que não têm (ex.: `01_credito.R`).

### O que o console mostra, em ordem

1. Configuração ativa (via `mostrar_configuracao()`)
2. `[CONFIG]`: idade dos 3 catálogos manuais (pode pedir confirmação)
3. `[ANOS_REVISAR]`: quantos arquivos de cache foram removidos, por pasta
4. `[REPROCESSAMENTO]`: período efetivo de busca, e se foi ajustado por `anos_revisar`
5. `[LEMBRETE]`: se aplicável, aviso sobre defasagem de saúde
6. Um bloco por script (01 a 11), com horário de início e duração (em min.)
7. `[PIPELINE COMPLETO]`: duração total da Fase 2, caminho dos logs

---

## Reprodutibilidade: renv e dependências

### Pacotes do CRAN

```
archive, base64enc, config, data.table, dplyr, forecast, furrr, future, ggplot2, here, httr2, lubridate,
microdatasus, patchwork, pdftools, purrr, rbcb, readr, readxl, remotes, rvest, sidrar, tidyr, zoo
```

### Pacotes do GitHub

- `microdatasus` (`rfsaldanha/microdatasus`)
- `read.dbc` (`danicat/read.dbc`): dependência transitiva do `microdatasus`

Isso exige um `GITHUB_PAT` válido no ambiente para instalar/atualizar. Se aparecer erro `HTTP 401 Bad credentials`, o token expirou ou foi revogado. Neste caso, é preciso gerar um novo em GitHub → Settings → Developer settings → Personal access tokens, e preferencialmente configurá-lo via `gitcreds::gitcreds_set()` em vez de deixá-lo solto em `GITHUB_PAT` no `.Renviron`.

### Dependência externa de software

`05_trabalho.R` usa `archive::archive_extract()` como método primário para extrair `.7z` do CAGED, mas alguns meses falham nesse método por incompatibilidade pontual de compressão. Para estes casos, há um *fallback* para o binário externo `7za.exe`:

- **Windows**: baixar `7za.exe` (7-Zip Extra, [7-zip.org](https://www.7-zip.org/download.html)) e colocar em `tools/7za.exe`.
- **Linux/Mac**: instalar via gerenciador de pacotes (`apt install p7zip-full` / `brew install p7zip`) e ajustar `CAMINHO_7ZA` em `05_trabalho.R` para o caminho do binário `7z` — o `.exe` do Windows não é portável para outros sistemas.

---

## Uso de Inteligência Artificial Generativa (GenAI)

Este projeto foi desenvolvido em colaboração extensiva com grandes modelos de linguagem (LLMs) da Anthropic (entre 17/05/2026 e 30/06/2026, **Claude Sonnet 4.6** e, a partir de 01/07/2026, **Claude Sonnet 5**) ao longo de múltiplas sessões de trabalho. Esta seção documenta essa colaboração seguindo os princípios de divulgação adotados por órgãos como ICMJE, COPE e WAME: identificação da ferramenta e versão, descrição de como e em que extensão foi usada, e reafirmação de que a responsabilidade final pelo conteúdo é exclusivamente do autor. 

As duas versões do LLM da Anthropic foram utilizadas conforme descrito a seguir:
- **Claude Sonnet 4.6**:
  - Sessões iniciais de reflexão teórica sobre indicadores;
  - Levantamento de áreas potenciais;
  - Seleção de indicadores para cada área;
  - Elaboração de versões iniciais de códigos `01` a `11`;
  - Preparação de gráficos e testes diagnósticos.
- **Claude Sonnet 5**:
  - Criação e reestruturação do orquestrador;
  - Revisão de todos os códigos pós-testagens;
  - Solução de problemas de captura de dados;
  - Investigação de bugs na homologação;
  - Preparação de arquivo `yml` e ambiente `renv`;
  - Preparação (a partir de todo o histórico) deste ReadMe.

O desenho de todos os códigos passou por etapas sequenciais de construção entre o autor e a GenAI. Cada versão de código desenvolvida pela GenAI passou por testagem e validação crítica (a nível de linha) do autor. Cada questão e crítica levou ao desenvolvimento das estratégias de construção do indicador final, bem como suas análises e interpretações visuais.

O autor mantém responsabilidade integral pela exatidão, integridade e originalidade deste trabalho, incluindo todo o código, resultados e interpretações apresentados. Nenhum conteúdo gerado por IA foi utilizado como fonte primária de dado ou citação sem verificação independente por parte do autor. Conforme as diretrizes de publicação vigentes (ICMJE, COPE), a ferramenta de IA aqui descrita não é listada como autora deste produto.

---

## Bibliografia sugerida

A lista abaixo contempla referências sugeridas para aprofundar os diversos temas deste projeto, desde a construção de um indicador composto até as técnicas estatísticas utilizadas e as escolhas de áreas para compor o indicador. Esta lista não é exaustiva, servindo como referências iniciais para estudo dos diversos sub-temas que compõem a constituição de um indicador composto de estresse conjuntural.

- ALKIRE, S.; FOSTER, J. Counting and multidimensional poverty measurement. Journal of Public Economics, v. 95, n. 7-8, p. 476-487, 2011. DOI: https://doi.org/10.1016/j.jpubeco.2010.11.006
- BILLIO, M.; GETMANSKY, M.; LO, A. W.; PELIZZON, L. Econometric measures of connectedness and systemic risk in the finance and insurance sectors. Journal of Financial Economics, v. 104, n. 3, p. 535-559, 2012. DOI: https://doi.org/10.1016/j.jfineco.2011.12.010
- BOARDMAN, B. Fuel poverty: from cold homes to affordable warmth. London: Belhaven Press, 1991.
- BOX, G. E. P.; JENKINS, G. M.; REINSEL, G. C.; LJUNG, G. M. Time series analysis: forecasting and control. 5. ed. Hoboken: Wiley, 2016.
- BUSSO, G. Vulnerabilidad social: nociones e implicancias de políticas para Latinoamérica a inicios del siglo XXI. In: SEMINARIO INTERNACIONAL LAS DIFERENTES EXPRESIONES DE LA VULNERABILIDAD SOCIAL EN AMÉRICA LATINA Y EL CARIBE, 2001, Santiago de Chile. Anais (...). Santiago de Chile: CEPAL/CELADE, División de Población, 2001. Disponível em: http://www.derechoshumanos.unlp.edu.ar/assets/files/documentos/vulnerabilidad-social-nociones-e-implicancias-de-politicas-para-latinoamerica-a-inicios-del-siglo-xxi.pdf
- CASE, A.; DEATON, A. Rising morbidity and mortality in midlife among white non-Hispanic Americans in the 21st century. Proceedings of the National Academy of Sciences, v. 112, n. 49, p. 15078-15083, 2015. DOI: https://doi.org/10.1073/pnas.1518393112
- CHEN, C.; LIU, L.-M. Joint estimation of model parameters and outlier effects in time series. Journal of the American Statistical Association, v. 88, n. 421, p. 284-297, 1993. DOI: https://doi.org/10.1080/01621459.1993.10594321
- CHETTY, R.; FRIEDMAN, J. N.; STEPNER, M.; OPPORTUNITY INSIGHTS TEAM. The economic impacts of COVID-19: evidence from a new public database built using private sector data. The Quarterly Journal of Economics, v. 139, n. 2, p. 829-889, 2024. DOI: https://doi.org/10.1093/qje/qjad048
- CRETTAZ, E.; SUTER, C. The impact of adaptive preferences on subjective indicators: an analysis of poverty indicators. Social Indicators Research, v. 114, n. 1, p. 139-152, 2013. Disponível em: https://www.jstor.org/stable/24719530
- CUTTER, S. L.; BORUFF, B. J.; SHIRLEY, W. L. Social vulnerability to environmental hazards. Social Science Quarterly, v. 84, n. 2, p. 242-261, 2003. DOI: https://doi.org/10.1111/1540-6237.8402002
- ELSTER, J. Sour grapes: studies in the subversion of rationality. Cambridge: Cambridge University Press, 2016
- HAKKIO, C. S.; KEETON, W. R. Financial stress: what is it, how can it be measured, and why does it matter? Federal Reserve Bank of Kansas City, Economic Review, v. 94, n. 2, p. 5-50, 2009. Disponível em: https://www.kansascityfed.org/documents/1392/2009-Financial%20Stress:%20What%20Is%20It,%20How%20Can%20It%20Be%20Measured,%20and%20Why%20Does%20It%20Matter%3F.pdf
- HAMILTON, J. D. A new approach to the economic analysis of nonstationary time series and the business cycle. Econometrica, v. 57, n. 2, p. 357-384, 1989. DOI: https://doi.org/10.2307/1912559
- HOLLÓ, D.; KREMER, M.; LO DUCA, M. CISS - a composite indicator of systemic stress in the financial system. Frankfurt: European Central Bank, 2012. (ECB Working Paper, n. 1426). Disponível em: https://www.ecb.europa.eu/pub/pdf/scpwps/ecbwp1426.pdf
- HYNDMAN, R. J.; KHANDAKAR, Y. Automatic time series forecasting: the forecast package for R. Journal of Statistical Software, v. 27, n. 3, p. 1-22, 2008. DOI: https://doi.org/10.18637/jss.v027.i03
- JOLLIFFE, I. T. Principal component analysis. 2. ed. New York: Springer, 2002. (Springer Series in Statistics).
- KAZTMAN, R. Notas sobre la medición de la vulnerabilidad social. Santiago: CEPAL, 2000. Disponível em: https://repositorio.cepal.org/server/api/core/bitstreams/d203624a-eb5f-440b-ab9f-86c5db0fafb7/content
- KAZTMAN, R.; FILGUEIRA, C. Marco conceptual sobre activos, vulnerabilidad y estructura de oportunidades. In: KAZTMAN, R. (coord.). Activos y estructura de oportunidades: estudios sobre las raíces de la vulnerabilidad social en Uruguay. Montevideo: CEPAL/PNUD, 1999. Disponível em: https://repositorio.cepal.org/server/api/core/bitstreams/7cb04f5a-220f-40de-89ee-114ccb1d4195/content
- KŐSZEGI, B.; RABIN, M. A model of reference-dependent preferences. The Quarterly Journal of Economics, v. 121, n. 4, p. 1133-1165, nov. 2006. DOI: https://doi.org/10.1093/qje/121.4.1133
- LAGI, M.; BERTRAND, K. Z.; BAR-YAM, Y. The food crises and political instability in North Africa and the Middle East. arXiv:1108.2455, 2011. DOI: https://doi.org/10.48550/arXiv.1108.2455
- LUSARDI, A.; TUFANO, P.; SCHNEIDER, D. Financially fragile households: evidence and implications. Brookings Papers on Economic Activity, p. 83-134, 2011. Disponível em: https://www.nber.org/system/files/working_papers/w17072/w17072.pdf
- LUSTIG, N. Economic shocks, inequality and poverty: the need for safety nets. Washington, D.C.: Inter-American Development Bank, 1998. DOI: https://dx.doi.org/10.18235/0006886
- MCKEE, T. B.; DOESKEN, N. J.; KLEIST, J. The relationship of drought frequency and duration to time scales. In: CONFERENCE ON APPLIED CLIMATOLOGY, 8., 1993, Anaheim. Proceedings (...). Boston: American Meteorological Society, 1993. p. 179-184. Disponível em: https://www.droughtmanagement.info/literature/AMS_Relationship_Drought_Frequency_Duration_Time_Scales_1993.pdf
- MOSER, C. O. N. The asset vulnerability framework: reassessing urban poverty reduction strategies. World Development, v. 26, n. 1, p. 1-19, jan. 1998. DOI: https://doi.org/10.1016/S0305-750X(97)10015-8
- OECD/EUROPEAN UNION/EC-JRC. Handbook on constructing composite indicators: methodology and user guide. Paris: OECD Publishing, 2008. DOI: https://doi.org/10.1787/9789264043466-en
- PAULY, D. Anecdotes and the shifting baseline syndrome of fisheries. Trends in Ecology and Evolution, v. 10, n. 10, p. 430, 1995. DOI: https://doi.org/10.1016/S0169-5347(00)89171-5
- PIZARRO, R. La vulnerabilidad social y sus desafíos: una mirada desde América Latina. Santiago: CEPAL, División de Estadística y Proyecciones Económicas, 2001. (Serie Estudios Estadísticos y Prospectivos, n. 6). Disponível em: https://repositorio.cepal.org/handle/11362/4762
- ROWNTREE, B. S. Poverty: a study of town life. London: Macmillan, 1901.
- RUHM, C. J. Are recessions good for your health? The Quarterly Journal of Economics, v. 115, n. 2, p. 617-650, 2000. DOI: https://doi.org/10.1162/003355300554872
- SALTELLI, A. Composite indicators between analysis and advocacy. Social Indicators Research, v. 81, n. 1, p. 65-77, 2007. DOI: https://doi.org/10.1007/s11205-006-0024-9
- SOARES, F. V.; RIBAS, R. P.; OSÓRIO, R. G. Evaluating the impact of Brazil's Bolsa Família: cash transfer programs in comparative perspective. Latin American Research Review, v. 45, n. 2, p. 173-190, 2010. Disponível em: https://www.jstor.org/stable/27919200
- ULYSSEA, G. Firms, informality, and development: theory and evidence from Brazil. American Economic Review, v. 108, n. 8, p. 2015-2047, 2018. DOI: https://doi.org/10.1257/aer.20141745
