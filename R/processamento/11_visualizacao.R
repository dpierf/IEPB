# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                      Visualização Final dos Indicadores                      #
#                                                                              #
# ============================================================================ #


# --- Pacotes e Configuração ---------------------------------------------------

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(here)

DIR_DADOS   <- here('data', 'processed')
DIR_FIGURAS <- here('output', 'figuras')
dir.create(DIR_FIGURAS, showWarnings = FALSE, recursive = TRUE)

# Janela de z-score móvel (meses), a mesma do 09_indicador.R
JANELA_ZSCORE <- as.integer(Sys.getenv('IEPB_JANELA_MOVEL', unset = '30'))
ROTULO_JANELA <- paste0('Janela ', JANELA_ZSCORE, 'm')

# Paleta e tema comuns
CORES <- c(
  'Peso igual'      = '#2166ac',
  'Peso arbitrário' = '#4dac26',
  'Meta-PCA'        = '#d6604d',
  'MM3'             = '#92c5de',
  'MM6'             = '#f4a582',
  'IEPB total'      = '#1a1a1a',
  'IEPB-P'          = '#d6604d',
  'IEPB-R'          = '#4393c3'
)

cores_risco_social <- c(
  'trabalho_informalidade' = '#283593',
  'inadimplencia'          = '#92c5de',
  'beneficios_sociais'     = 'magenta',
  'saude'                  = '#4dac26'
)

cores_pressao_custo <- c(
  'custo_vida'           = '#E65100',
  'energia_combustiveis' = '#FBC02D',
  'credito'              = '#AD1457'
)

# Paleta das faixas de estresse (histórico e janela móvel compartilham a mesma escala)
cores_faixa <- c(
  'Muito baixo' = '#1565C0',
  'Baixo'       = '#67A9CF',
  'Normal'      = '#D9D9D9',
  'Elevado'     = '#EF8A62',
  'Crítico'     = '#7B1113'
)

tema_base <- theme_minimal(base_size = 12) +
  theme(legend.position = 'bottom')

escala_dupla <- function(x_ref, y_ref) {
  list(
    slope     = diff(range(x_ref, na.rm = TRUE)) / diff(range(y_ref, na.rm = TRUE)),
    intercept = min(x_ref, na.rm = TRUE) -
      min(y_ref, na.rm = TRUE) *
      (diff(range(x_ref, na.rm = TRUE)) / diff(range(y_ref, na.rm = TRUE)))
  )
}

salvar <- function(grafico, nome, largura = 18, altura = 12) {
  ggsave(file.path(DIR_FIGURAS, nome), grafico, width = largura, height = altura, dpi = 150)
  if (interactive()) print(grafico)
}


# --- Leitura de arquivos ------------------------------------------------------

iepb_final         <- read_csv(file.path(DIR_DADOS, 'iepb_final.csv'),                   show_col_types = FALSE)
diagnostico        <- read_csv(file.path(DIR_DADOS, 'iepb_diagnostico_pca.csv'),         show_col_types = FALSE)
loadings           <- read_csv(file.path(DIR_DADOS, 'iepb_loadings_pca.csv'),            show_col_types = FALSE)
validacao          <- read_csv(file.path(DIR_DADOS, 'iepb_validacao_mensal.csv'),        show_col_types = FALSE)
completos_final    <- read_csv(file.path(DIR_DADOS, 'iepb_series_janela_completa.csv'),  show_col_types = FALSE)
completos_final_zm <- read_csv(file.path(DIR_DADOS, 'iepb_series_janela_30meses.csv'),    show_col_types = FALSE)

# CCF recalculada aqui a partir do painel mensal
ccf_result <- function(df, x_nome, y_nome, lag_max = 12) {
  d <- df |> select(all_of(c(x_nome, y_nome))) |> drop_na()
  if (nrow(d) < 24) return(NULL)
  res <- ccf(d[[x_nome]], d[[y_nome]], lag.max = lag_max, plot = FALSE)
  tibble(
    lag        = as.integer(res$lag[, 1, 1]),
    correlacao = round(res$acf[, 1, 1], 3),
    par        = paste(x_nome, 'vs', y_nome)
  )
}

ccf_icc      <- ccf_result(validacao, 'iepb',    'icc_estresse')
ccf_ibcbr    <- ccf_result(validacao, 'iepb',    'ibcbr')
ccf_icc_zm   <- ccf_result(validacao, 'iepb_zm', 'icc_estresse')
ccf_ibcbr_zm <- ccf_result(validacao, 'iepb_zm', 'ibcbr')


# --- Gráficos Intermediários --------------------------------------------------

## --- 01: Comparação de métodos de combinação ---------------------------------

g01 <- iepb_final |>
  select(data, iepb_peso_igual, iepb_peso_arb, iepb_meta_pca) |>
  pivot_longer(-data, names_to = 'versao', values_to = 'score') |>
  mutate(versao = recode(versao,
                         'iepb_peso_igual' = 'Peso igual',
                         'iepb_peso_arb'   = 'Peso arbitrário',
                         'iepb_meta_pca'   = 'Meta-PCA'
  )) |>
  ggplot(aes(x = data, y = score, color = versao)) +
  geom_line(linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = 'dashed', color = 'grey50') +
  scale_color_manual(values = CORES) +
  labs(
    title    = 'IEPB: comparação de métodos de combinação',
    subtitle = 'z-valor global | decisão: peso arbitrário como série oficial',
    x = NULL, y = 'Score (z)', color = NULL,
    caption  = 'Fontes: BCB, DATASUS, DIEESE, IBGE, MDS, ANEEL, ANP, RFB'
  ) +
  tema_base

salvar(g01, '01_comparacao_metodos.png')


## --- 02: Efeito de suavização (MM3 × MM6) ------------------------------------

g02 <- iepb_final |>
  select(data, iepb_peso_arb, iepb_peso_arb_mm3, iepb_peso_arb_mm6) |>
  pivot_longer(-data, names_to = 'versao', values_to = 'score') |>
  mutate(versao = recode(versao,
                         'iepb_peso_arb'     = 'Peso arbitrário',
                         'iepb_peso_arb_mm3' = 'MM3',
                         'iepb_peso_arb_mm6' = 'MM6'
  )) |>
  ggplot(aes(x = data, y = score, color = versao)) +
  geom_line(linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = 'dashed', color = 'grey50') +
  scale_color_manual(values = CORES) +
  labs(
    title    = 'IEPB: efeito de suavização por média móvel',
    subtitle = 'Peso arbitrário | decisão: MM3 como suavização padrão',
    x = NULL, y = 'Score (z)', color = NULL,
    caption  = 'Fontes: BCB, DATASUS, DIEESE, IBGE, MDS, ANEEL, ANP, RFB'
  ) +
  tema_base

salvar(g02, '02_suavizacao_mm.png')


## --- 03: Variância explicada por área ----------------------------------------

g03 <- diagnostico |>
  mutate(area = factor(area, levels = area[order(var_explicada)])) |>
  ggplot(aes(x = area, y = var_explicada)) +
  geom_col(fill = '#2166ac', alpha = 0.8, width = 0.6) +
  geom_text(aes(label = scales::percent(var_explicada, accuracy = 0.1)),
            hjust = -0.15, size = 3.5) +
  coord_flip() +
  scale_y_continuous(labels = scales::percent, limits = c(0, max(diagnostico$var_explicada) * 1.15)) +
  labs(
    title    = 'Variância explicada pelo PC1, por área',
    subtitle = 'Quanto maior, mais coesa a área (indicadores se movem juntos)',
    x = NULL, y = '% variância explicada',
    caption  = 'Fonte: IEPB (elaboração própria), diagnóstico PCA'
  ) +
  tema_base + theme(legend.position = 'none')

salvar(g03, '03_variancia_explicada.png')


## --- 04: Loadings PC1 por área -----------------------------------------------

g04 <- loadings |>
  mutate(
    sinal = ifelse(loading >= 0, 'Positivo', 'Negativo'),
    indicador = reorder(indicador, loading)
  ) |>
  ggplot(aes(x = indicador, y = loading, fill = sinal)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 0, color = 'grey40') +
  coord_flip() +
  scale_fill_manual(values = c('Positivo' = '#2166ac', 'Negativo' = '#d6604d')) +
  facet_wrap(~ area, scales = 'free_y', ncol = 2) +
  labs(
    title    = 'Loadings (PC1) dos indicadores por área',
    subtitle = 'Vermelho = loading negativo',
    x = NULL, y = 'Loading', fill = NULL,
    caption  = 'Fonte: IEPB (elaboração própria), diagnóstico PCA'
  ) +
  tema_base + theme(strip.text = element_text(face = 'bold'))

salvar(g04, '04_loadings_pca.png')


## --- 05: IEPB × ICC (validação discriminante) --------------------------------

df05 <- validacao |> filter(!is.na(icc_estresse), !is.na(iepb))
if (nrow(df05) > 0) {
  sc <- escala_dupla(df05$iepb, df05$icc_estresse)
  
  g05 <- df05 |>
    ggplot(aes(x = data)) +
    geom_line(aes(y = iepb), color = '#2166ac', linewidth = 0.7, alpha = 0.5) +
    geom_line(aes(y = iepb_mm3), color = '#2166ac', linewidth = 1.1) +
    geom_line(aes(y = icc_estresse * sc$slope + sc$intercept),
              color = '#d6604d', linewidth = 0.9, linetype = 'dashed') +
    geom_hline(yintercept = 0, linetype = 'dotted', color = 'grey60') +
    scale_y_continuous(
      name     = 'IEPB (z, MM3): azul',
      sec.axis = sec_axis(~ (. - sc$intercept) / sc$slope, name = 'ICC invertido: vermelho')
    ) +
    labs(
      title    = 'IEPB (z-global) × ICC (invertido): validação discriminante',
      subtitle = paste0('Correlação = ', round(cor(df05$iepb, df05$icc_estresse, use = 'complete.obs'), 3)),
      x = NULL,
      caption  = 'Fontes: IEPB (elaboração própria); Fecomercio-SP/BCB (série 4393)'
    ) +
    tema_base + theme(axis.title.y.right = element_text(color = '#d6604d'),
                      axis.text.y.right  = element_text(color = '#d6604d'))
  
  salvar(g05, '05_iepb_icc.png')
}


## --- 06: IEPB × IBC-Br (validação convergente/contextual) --------------------

df06 <- validacao |> filter(!is.na(ibcbr), !is.na(iepb))
if (nrow(df06) > 0) {
  sc <- escala_dupla(df06$iepb, df06$ibcbr)
  
  g06 <- df06 |>
    ggplot(aes(x = data)) +
    geom_line(aes(y = iepb), color = '#2166ac', linewidth = 0.7, alpha = 0.5) +
    geom_line(aes(y = iepb_mm3), color = '#2166ac', linewidth = 1.1) +
    geom_line(aes(y = ibcbr * sc$slope + sc$intercept),
              color = '#4dac26', linewidth = 0.9, linetype = 'dashed') +
    geom_hline(yintercept = 0, linetype = 'dotted', color = 'grey60') +
    scale_y_continuous(
      name     = 'IEPB (z, MM3): azul',
      sec.axis = sec_axis(~ (. - sc$intercept) / sc$slope, name = 'IBC-Br: verde')
    ) +
    labs(
      title    = 'IEPB (z-global) × IBC-Br: validação convergente/contextual',
      subtitle = paste0('Correlação = ', round(cor(df06$iepb, df06$ibcbr, use = 'complete.obs'), 3)),
      x = NULL,
      caption  = 'Fontes: IEPB (elaboração própria); BCB (série 24363)'
    ) +
    tema_base + theme(axis.title.y.right = element_text(color = '#4dac26'),
                      axis.text.y.right  = element_text(color = '#4dac26'))
  
  salvar(g06, '06_iepb_ibcbr.png')
}


## --- 07: CCF comparada (z histórico) -----------------------------------------

if (!is.null(ccf_icc) && !is.null(ccf_ibcbr)) {
  df07 <- bind_rows(ccf_icc, ccf_ibcbr) |>
    mutate(par = recode(par,
                        'iepb vs icc_estresse' = 'IEPB × ICC (estresse)',
                        'iepb vs ibcbr'        = 'IEPB × IBC-Br'
    ))
  
  g07 <- df07 |>
    ggplot(aes(x = lag, y = correlacao, color = par)) +
    geom_hline(yintercept = 0, linetype = 'dotted', color = 'grey60') +
    geom_line(linewidth = 0.9) +
    geom_point(size = 2.5) +
    geom_vline(xintercept = 0, linetype = 'dashed', color = 'grey50') +
    scale_color_manual(values = c('#2166ac', '#4dac26')) +
    scale_x_continuous(breaks = seq(-12, 12, 3)) +
    labs(
      title    = 'Correlação cruzada: IEPB (z-global) vs comparadores mensais',
      subtitle = 'Lag negativo = IEPB antecipa | Lag positivo = comparador antecipa IEPB',
      x = 'Defasagem (meses)', y = 'Correlação', color = NULL,
      caption  = 'Fontes: IEPB (elaboração própria); Fecomercio-SP/BCB (4393); BCB (24363)'
    ) +
    tema_base
  
  salvar(g07, '07_ccf_comparada.png')
}


## --- 08: IEPB: z-score vs. percentil empírico (z histórico) -----------------

parametros_escala <- escala_dupla(iepb_final$iepb_peso_arb, iepb_final$iepb_percentil)

g08 <- iepb_final |>
  mutate(percentil_reescalado = iepb_percentil * parametros_escala$slope + parametros_escala$intercept) |>
  ggplot(aes(x = data)) +
  geom_line(aes(y = iepb_peso_arb), color = '#CB181D', linewidth = 1) +
  geom_line(aes(y = percentil_reescalado), color = 'darkblue', linewidth = 0.7, linetype = 'dashed') +
  scale_y_continuous(
    name = 'IEPB (z-score)',
    sec.axis = sec_axis(
      ~ (. - parametros_escala$intercept) / parametros_escala$slope,
      name = 'Percentil empírico'
    )
  ) +
  labs(title = 'IEPB global: z-score vs. percentil empírico', x = NULL) +
  tema_base +
  theme(
    axis.title.y       = element_text(color = '#CB181D'),
    axis.title.y.right = element_text(color = 'darkblue')
  )

salvar(g08, '08_zscore_vs_percentil.png')


## --- 09: IEPB (janela móvel) × ICC (validação discriminante) -----------------

df09 <- validacao |> filter(!is.na(icc_estresse), !is.na(iepb_zm))
if (nrow(df09) > 0) {
  sc <- escala_dupla(df09$iepb_zm, df09$icc_estresse)
  
  g09 <- df09 |>
    ggplot(aes(x = data)) +
    geom_line(aes(y = iepb_zm), color = '#762a83', linewidth = 1.1) +
    geom_line(aes(y = icc_estresse * sc$slope + sc$intercept),
              color = '#d6604d', linewidth = 0.9, linetype = 'dashed') +
    geom_hline(yintercept = 0, linetype = 'dotted', color = 'grey60') +
    scale_y_continuous(
      name     = 'IEPB janela móvel (z): roxo',
      sec.axis = sec_axis(~ (. - sc$intercept) / sc$slope, name = 'ICC invertido: vermelho')
    ) +
    labs(
      title    = 'IEPB (z-móvel) × ICC (invertido): validação discriminante',
      subtitle = paste0('Correlação = ', round(cor(df09$iepb_zm, df09$icc_estresse, use = 'complete.obs'), 3)),
      x = NULL,
      caption  = 'Fontes: IEPB (elaboração própria); Fecomercio-SP/BCB (série 4393)'
    ) +
    tema_base + theme(axis.title.y.right = element_text(color = '#d6604d'),
                      axis.text.y.right  = element_text(color = '#d6604d'),
                      axis.title.y       = element_text(color = '#762a83'))
  
  salvar(g09, '09_iepb_zm_icc.png')
}


## --- 10: IEPB (janela móvel) × IBC-Br (validação convergente/contextual) ----

df10 <- validacao |> filter(!is.na(ibcbr), !is.na(iepb_zm))
if (nrow(df10) > 0) {
  sc <- escala_dupla(df10$iepb_zm, df10$ibcbr)
  
  g10 <- df10 |>
    ggplot(aes(x = data)) +
    geom_line(aes(y = iepb_zm), color = '#762a83', linewidth = 1.1) +
    geom_line(aes(y = ibcbr * sc$slope + sc$intercept),
              color = '#4dac26', linewidth = 0.9, linetype = 'dashed') +
    geom_hline(yintercept = 0, linetype = 'dotted', color = 'grey60') +
    scale_y_continuous(
      name     = 'IEPB janela móvel (z): roxo',
      sec.axis = sec_axis(~ (. - sc$intercept) / sc$slope, name = 'IBC-Br: verde')
    ) +
    labs(
      title    = 'IEPB (z-móvel) × IBC-Br: validação convergente/contextual',
      subtitle = paste0('Correlação = ', round(cor(df10$iepb_zm, df10$ibcbr, use = 'complete.obs'), 3)),
      x = NULL,
      caption  = 'Fontes: IEPB (elaboração própria); BCB (série 24363)'
    ) +
    tema_base + theme(axis.title.y.right = element_text(color = '#4dac26'),
                      axis.text.y.right  = element_text(color = '#4dac26'),
                      axis.title.y       = element_text(color = '#762a83'))
  
  salvar(g10, '10_iepb_zm_ibcbr.png')
}


## --- 11: CCF comparada (janela móvel) ----------------------------------------

if (!is.null(ccf_icc_zm) && !is.null(ccf_ibcbr_zm)) {
  df11 <- bind_rows(ccf_icc_zm, ccf_ibcbr_zm) |>
    mutate(par = recode(par,
                        'iepb_zm vs icc_estresse' = 'IEPB (zm) × ICC (estresse)',
                        'iepb_zm vs ibcbr'        = 'IEPB (zm) × IBC-Br'
    ))
  
  g11 <- df11 |>
    ggplot(aes(x = lag, y = correlacao, color = par)) +
    geom_hline(yintercept = 0, linetype = 'dotted', color = 'grey60') +
    geom_line(linewidth = 0.9) +
    geom_point(size = 2.5) +
    geom_vline(xintercept = 0, linetype = 'dashed', color = 'grey50') +
    scale_color_manual(values = c('#762a83', '#4dac26')) +
    scale_x_continuous(breaks = seq(-12, 12, 3)) +
    labs(
      title    = 'Correlação cruzada: IEPB (z-móvel) vs comparadores mensais',
      subtitle = 'Lag negativo = IEPB antecipa | Lag positivo = comparador antecipa IEPB',
      x = 'Defasagem (meses)', y = 'Correlação', color = NULL,
      caption  = 'Fontes: IEPB (elaboração própria); Fecomercio-SP/BCB (4393); BCB (24363)'
    ) +
    tema_base
  
  salvar(g11, '11_ccf_comparada_zm.png')
}


## --- 12: IEPB (janela móvel): z-score vs. percentil empírico -----------------

parametros_escala_zm <- escala_dupla(iepb_final$iepb_peso_arb_zm, iepb_final$iepb_percentil_zm)

g12 <- iepb_final |>
  mutate(percentil_reescalado_zm = iepb_percentil_zm * parametros_escala_zm$slope + parametros_escala_zm$intercept) |>
  ggplot(aes(x = data)) +
  geom_line(aes(y = iepb_peso_arb_zm), color = '#762a83', linewidth = 1) +
  geom_line(aes(y = percentil_reescalado_zm), color = '#2171B5', linewidth = 0.7, linetype = 'dashed') +
  scale_y_continuous(
    name = 'IEPB janela móvel (z-score)',
    sec.axis = sec_axis(
      ~ (. - parametros_escala_zm$intercept) / parametros_escala_zm$slope,
      name = 'Percentil empírico (zm)'
    )
  ) +
  labs(title = 'IEPB móvel: z-score vs. percentil empírico', x = NULL) +
  tema_base +
  theme(
    axis.title.y       = element_text(color = '#762a83'),
    axis.title.y.right = element_text(color = '#2171B5')
  )

salvar(g12, '12_zscore_vs_percentil_zm.png')


## --- 13: Temperatura de estresse: faixa histórica × janela móvel -------------

dados_temperatura <- iepb_final |>
  select(data, iepb_faixa, iepb_faixa_zm) |>
  pivot_longer(-data, names_to = 'versao', values_to = 'faixa') |>
  mutate(
    versao = recode(versao,
                    'iepb_faixa'    = 'Histórico',
                    'iepb_faixa_zm' = 'Janela móvel'
    ),
    versao = factor(versao, levels = c('Janela móvel', 'Histórico')),
    faixa = factor(
      faixa,
      levels = c('Muito baixo', 'Baixo', 'Normal', 'Elevado', 'Crítico')
    )
  )

# Marcas de virada de ano (1º de janeiro), para linhas verticais de referencia
anos_marcas <- seq(
  from = as.Date(paste0(format(min(dados_temperatura$data), '%Y'), '-01-01')),
  to   = as.Date(paste0(format(max(dados_temperatura$data), '%Y'), '-01-01')),
  by   = '1 year'
)

g13 <- dados_temperatura |>
  ggplot(aes(x = data, y = versao, fill = faixa)) +
  geom_tile(height = 0.8) +
  geom_vline(xintercept = anos_marcas, color = 'grey35', linewidth = 0.4) +
  scale_fill_manual(values = cores_faixa, name = 'Estresse', na.value = 'white') +
  scale_x_date(date_breaks = '1 year', date_labels = '%Y', expand = c(0, 0)) +
  labs(
    title    = 'IEPB: temperatura de estresse por faixa',
    subtitle = paste('Histórico vs. janela móvel de', JANELA_ZSCORE, 'meses'),
    x = NULL, y = NULL,
    caption  = 'Fonte: IEPB (elaboração própria)'
  ) +
  tema_base +
  theme(
    panel.grid   = element_blank(),
    axis.text.x  = element_text(angle = 45, hjust = 1)
  )

salvar(g13, '13_temperatura_faixas.png', altura = 4)


## --- 13A: Temperatura de estresse: escala contínua (gradiente) ---------------

# O geom_raster() exige passos iguais no eixo x; meses têm de 28 a 31 dias, e isso
# criava faixas brancas falsas. Por isso a série mensal é interpolada para dias.
dias <- seq(min(iepb_final$data), max(iepb_final$data), by = 'day')
para_dias <- function(z) approx(iepb_final$data, z, xout = dias)$y

dados_temperatura_continua <- tibble(
  data             = dias,
  iepb_peso_arb    = para_dias(iepb_final$iepb_peso_arb),
  iepb_peso_arb_zm = para_dias(iepb_final$iepb_peso_arb_zm)
) |>
  pivot_longer(-data, names_to = 'versao', values_to = 'score') |>
  mutate(
    versao = recode(versao,
                    'iepb_peso_arb'    = 'Histórico',
                    'iepb_peso_arb_zm' = 'Janela móvel'
    ),
    versao = factor(versao, levels = c('Janela móvel', 'Histórico'))
  )

g13a <- dados_temperatura_continua |>
  ggplot(aes(x = data, y = 1, fill = score)) +
  geom_raster(interpolate = TRUE) +
  geom_vline(xintercept = anos_marcas, color = 'black', linewidth = 1.0, alpha = 0.7) +
  scale_fill_gradient2(
    low = '#2166AC', mid = '#F7F7F7', high = '#B2182B',
    midpoint = 0, limits = c(-1.75, 1.75), oob = scales::squish,
    breaks = c(-1.75, -0.75, 0.75, 1.75),
    name = 'Score (z)'
  ) +
  scale_x_date(date_breaks = '1 year', date_labels = '%Y', expand = c(0, 0)) +
  scale_y_continuous(breaks = NULL, expand = c(0, 0)) +
  facet_wrap(~versao, ncol = 1, strip.position = 'left') +
  labs(
    title    = 'IEPB: temperatura de estresse (escala contínua)',
    subtitle = paste('Histórico vs. janela móvel de', JANELA_ZSCORE, 'meses'),
    x = NULL, y = NULL,
    caption  = 'Fonte: IEPB (elaboração própria) | Escala saturada em ±1.75'
  ) +
  tema_base +
  theme(
    panel.grid       = element_blank(),
    axis.text.x      = element_text(angle = 45, hjust = 1),
    strip.placement  = 'outside',
    strip.background = element_blank(),
    strip.text.y.left = element_text(angle = 0),
    panel.spacing    = grid::unit(0.6, 'lines')
  )

salvar(g13a, '13a_temperatura_continua.png', altura = 4)


# --- Gráficos Finais ----------------------------------------------------------


## 14: IEPB oficial - z histórico × janela móvel -------------------------------

ROTULO_ZM <- paste0('IEPB (z janela ', JANELA_ZSCORE, 'm)')

g14 <- iepb_final |>
  select(data, iepb_peso_arb_mm3, iepb_peso_arb_zm) |>
  pivot_longer(-data, names_to = 'versao', values_to = 'score') |>
  mutate(versao = recode(versao,
                         'iepb_peso_arb_mm3' = 'IEPB (MM3, z histórico)',
                         'iepb_peso_arb_zm'  = ROTULO_ZM
  )) |>
  ggplot(aes(x = data, y = score, color = versao)) +
  geom_hline(yintercept = 0, linetype = 'dashed', color = 'grey50') +
  geom_line(linewidth = 1.0) +
  scale_color_manual(values = setNames(c('#4dac26', '#762a83'),
                                       c('IEPB (MM3, z histórico)', ROTULO_ZM))) +
  labs(
    title    = 'IEPB: leitura oficial',
    subtitle = paste0('Histórico: estresse vs. toda a série | ', ROTULO_JANELA, ': estresse vs. o "normal recente"'),
    x = NULL, y = 'Score (z)', color = NULL,
    caption  = 'Fontes: BCB, DATASUS, DIEESE, IBGE, MDS, ANEEL, ANP, RFB'
  ) +
  tema_base

salvar(g14, '14_iepb_oficial.png')


## 15: IEPB × IEPB-P × IEPB-R: histórico (topo) × janela móvel (base) ----------

p_decomp_hist <- iepb_final |>
  select(data, iepb_peso_arb_mm3, iepb_p_mm3, iepb_r_mm3) |>
  pivot_longer(-data, names_to = 'versao', values_to = 'score') |>
  mutate(versao = recode(versao,
                         'iepb_peso_arb_mm3' = 'IEPB total',
                         'iepb_p_mm3'        = 'IEPB-P (Pressão de Custo)',
                         'iepb_r_mm3'        = 'IEPB-R (Risco Social)'
  )) |>
  mutate(versao = factor(versao, levels = c('IEPB total',
                                            'IEPB-P (Pressão de Custo)',
                                            'IEPB-R (Risco Social)'))) |>
  ggplot(aes(x = data, y = score, color = versao, linewidth = versao)) +
  geom_hline(yintercept = 0, linetype = 'dashed', color = 'grey50') +
  geom_line() +
  scale_color_manual(values = setNames(
    c('#1a1a1a', '#d6604d', '#4393c3'),
    c('IEPB total', 'IEPB-P (Pressão de Custo)', 'IEPB-R (Risco Social)')
  )) +
  scale_linewidth_manual(values = setNames(c(1.3, 0.9, 0.9),
                                           c('IEPB total', 'IEPB-P (Pressão de Custo)', 'IEPB-R (Risco Social)'))) +
  labs(
    title    = 'IEPB: decomposição por mecanismo de estresse - Z histórico',
    subtitle = 'MM3 | Vermelho domina: custo de vida | Azul domina: emprego/renda/inadimplência',
    x = NULL, y = 'Score (z)', color = NULL, linewidth = NULL
  ) +
  tema_base

p_decomp_zm <- iepb_final |>
  select(data, iepb_peso_arb_zm, iepb_p_zm, iepb_r_zm) |>
  arrange(data) |>
  mutate(across(
    c(iepb_peso_arb_zm, iepb_p_zm, iepb_r_zm),
    ~ as.numeric(zoo::rollmean(.x, k = 3, fill = NA, align = 'right')),
    .names = '{.col}_mm3'
  )) |>
  select(data, ends_with('_mm3')) |>
  pivot_longer(-data, names_to = 'versao', values_to = 'score') |>
  mutate(versao = recode(versao,
                         'iepb_peso_arb_zm_mm3' = 'IEPB total',
                         'iepb_p_zm_mm3'        = 'IEPB-P (Pressão de Custo)',
                         'iepb_r_zm_mm3'        = 'IEPB-R (Risco Social)'
  )) |>
  mutate(versao = factor(versao, levels = c('IEPB total',
                                            'IEPB-P (Pressão de Custo)',
                                            'IEPB-R (Risco Social)'))) |>
  ggplot(aes(x = data, y = score, color = versao, linewidth = versao)) +
  geom_hline(yintercept = 0, linetype = 'dashed', color = 'grey50') +
  geom_line() +
  scale_color_manual(values = setNames(
    c('#1a1a1a', '#d6604d', '#4393c3'),
    c('IEPB total', 'IEPB-P (Pressão de Custo)', 'IEPB-R (Risco Social)')
  )) +
  scale_linewidth_manual(values = setNames(c(1.3, 0.9, 0.9),
                                           c('IEPB total', 'IEPB-P (Pressão de Custo)', 'IEPB-R (Risco Social)'))) +
  labs(
    title    = paste0('IEPB: decomposição por mecanismo de estresse - Z móvel ', JANELA_ZSCORE, 'm'),
    subtitle = 'MM3 | leve suavização, para comparabilidade visual com o painel histórico',
    x = NULL, y = 'Score (z)', color = NULL, linewidth = NULL
  ) +
  tema_base

g15 <- (p_decomp_hist / p_decomp_zm) +
  plot_layout(guides = 'collect') &
  theme(legend.position = 'bottom')

g15 <- g15 + plot_annotation(
  caption = 'Fontes: BCB, DATASUS, DIEESE, IBGE, MDS, ANEEL, ANP, RFB'
)

salvar(g15, '15_iepb_decomposicao_pr.png')


## 16: Diagnóstico de Scores por área ------------------------------------------

dados_areas_longo <- completos_final |>
  pivot_longer(cols = -data, names_to = 'area', values_to = 'score') |>
  group_by(area) |>
  arrange(data) |>
  mutate(score_mm3 = as.numeric(zoo::rollmean(score, k = 3, fill = NA, align = 'right'))) |>
  ungroup()

p_pressao <- dados_areas_longo |>
  filter(area %in% names(cores_pressao_custo)) |>
  ggplot(aes(x = data, y = score_mm3, color = area)) +
  geom_line(linewidth = 0.75) +
  geom_hline(yintercept = 0, linetype = 'dashed', color = 'gray50') +
  scale_color_manual(values = cores_pressao_custo, name = NULL) +
  labs(
    title = 'IEPB global (MM3): trajetória por área - Pressão de Custo',
    x = NULL, y = 'Score (z)'
  ) +
  tema_base

p_risco <- dados_areas_longo |>
  filter(area %in% names(cores_risco_social)) |>
  ggplot(aes(x = data, y = score_mm3, color = area)) +
  geom_line(linewidth = 0.75) +
  geom_hline(yintercept = 0, linetype = 'dashed', color = 'gray50') +
  scale_color_manual(values = cores_risco_social, name = NULL) +
  labs(
    title = 'IEPB global (MM3): trajetória por área - Risco Social',
    x = NULL, y = 'Score (z)'
  ) +
  tema_base

g16 <- p_pressao | p_risco

salvar(g16, '16_final_trajetoria_areas.png')


## 16A: Diagnóstico de Scores por área (janela móvel) --------------------------

dados_areas_longo_zm <- completos_final_zm |>
  filter(data >= '2013-08-01') |>
  pivot_longer(cols = -data, names_to = 'area', values_to = 'score') |>
  group_by(area) |>
  arrange(data) |>
  mutate(score_mm3 = as.numeric(zoo::rollmean(score, k = 3, fill = NA, align = 'right'))) |>
  ungroup()

p_pressao_zm <- dados_areas_longo_zm |>
  filter(area %in% names(cores_pressao_custo)) |>
  ggplot(aes(x = data, y = score_mm3, color = area)) +
  geom_line(linewidth = 0.75) +
  geom_hline(yintercept = 0, linetype = 'dashed', color = 'gray50') +
  scale_color_manual(values = cores_pressao_custo, name = NULL) +
  labs(
    title = 'IEPB móvel (MM3): trajetória por área - Pressão de Custo',
    x = NULL, y = 'Score (z, janela móvel)'
  ) +
  tema_base

p_risco_zm <- dados_areas_longo_zm |>
  filter(area %in% names(cores_risco_social)) |>
  ggplot(aes(x = data, y = score_mm3, color = area)) +
  geom_line(linewidth = 0.75) +
  geom_hline(yintercept = 0, linetype = 'dashed', color = 'gray50') +
  scale_color_manual(values = cores_risco_social, name = NULL) +
  labs(
    title = 'IEPB móvel (MM3): trajetória por área - Risco Social',
    x = NULL, y = 'Score (z, janela móvel)'
  ) +
  tema_base

g16a <- p_pressao_zm | p_risco_zm

salvar(g16a, '16a_final_trajetoria_areas_zm.png')


message('\n[OK] ', DIR_FIGURAS, ' — 18 figuras geradas')