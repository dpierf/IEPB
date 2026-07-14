# ============================================================================ #
#                                                                              #
# IEPB: Índice de Estresse Populacional Brasileiro - Construção de Indicadores #
#                                                                              #
#                         Construção do Indicador IEPB                         #
#                                                                              #
# ============================================================================ #


# --- Pacotes e Configuração ---------------------------------------------------

library(readr)
library(dplyr)
library(tidyr)
library(purrr)
library(zoo)
library(here)

ARQUIVO_ENTRADA <- here('data', 'processed', 'indicadores_normalizados.csv')
DIR_SAIDA       <- here('data', 'processed')
dir.create(DIR_SAIDA, showWarnings = FALSE, recursive = TRUE)

# Séries excluídas da PCA (histórico curto ou tendência estrutural não-cíclica)
SERIES_EXCLUIDAS_PCA <- c(
  'requerimentos_pendentes_contagem',
  'cadunico_familias_pobreza_pbf',
  'nascimentos_maes_adolescentes',
  'mei_variacao_mensal'
)

# Pesos arbitrários por área (teoria-driven, soma = 1)
PESOS_ARBITRARIOS <- c(
  'custo_vida'             = 0.250,
  'credito'                = 0.175,
  'trabalho_informalidade' = 0.150,
  'inadimplencia'          = 0.125,
  'beneficios_sociais'     = 0.125,
  'saude'                  = 0.100,
  'energia_combustiveis'   = 0.075
)

# Janela de z-score móvel (meses)
JANELA_ZSCORE <- as.integer(Sys.getenv('IEPB_JANELA_MOVEL', unset = '30'))


# --- Etapa 1: Tratamento dos dados --------------------------------------------

# Importação dos dados
dados_norm <- read_csv(ARQUIVO_ENTRADA, show_col_types = FALSE)

message('[OK] indicadores_normalizados.csv lido: ', nrow(dados_norm), ' linhas, ',
        n_distinct(dados_norm$serie), ' series')

# Z-Score (janela 30 meses)
calcular_zscore_movel <- function(valor, janela = JANELA_ZSCORE) {
  n <- length(valor)
  z <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    ini <- max(1L, i - janela + 1L)
    x   <- valor[ini:i]
    x   <- x[!is.na(x)]
    if (length(x) < 3L) next
    mu  <- mean(x)
    sg  <- sd(x)
    if (sg == 0 || is.na(sg)) next
    z[i] <- (valor[i] - mu) / sg
  }
  z
}

dados_zscore_movel <- dados_norm |>
  filter(!serie %in% SERIES_EXCLUIDAS_PCA) |>
  arrange(area, serie, data) |>
  group_by(area, serie) |>
  mutate(valor_zm = calcular_zscore_movel(valor)) |>
  ungroup()


# --- Etapa 2: PCA por área ----------------------------------------------------

# Criação do PCA
calcular_pca_area <- function(dados_area) {
  wide <- dados_area |>
    select(data, serie, valor) |>
    pivot_wider(names_from = serie, values_from = valor) |>
    arrange(data)
  
  completos <- wide |> drop_na()
  if (nrow(completos) < 5L) return(NULL)
  
  matriz <- completos |> select(-data) |> as.matrix()
  
  pca  <- prcomp(matriz, center = TRUE, scale. = TRUE)
  pc1  <- pca$x[, 1]
  flip <- if (cor(pc1, rowMeans(matriz)) < 0) -1L else 1L
  pc1  <- pc1 * flip
  
  pc1_z <- (pc1 - mean(pc1)) / sd(pc1)
  
  list(
    score         = tibble(data = completos$data, valor = pc1_z),
    var_explicada = summary(pca)$importance[2, 1],
    loadings      = pca$rotation[, 1] * flip,
    n_indicadores = ncol(matriz),
    data_min      = min(completos$data),
    data_max      = max(completos$data)
  )
}

areas <- unique(dados_zscore_movel$area)

resultados_area <- map(areas, function(a) {
  r      <- calcular_pca_area(dados_zscore_movel |> filter(area == a))
  r$area <- a
  r
}) |> set_names(areas)


# Diagnóstico por área
diagnostico_pca <- map_dfr(resultados_area, function(r) {
  tibble(
    area          = r$area,
    n_indicadores = r$n_indicadores,
    var_explicada = round(r$var_explicada, 3),
    data_min      = r$data_min,
    data_max      = r$data_max
  )
})

message('\n[PCA por área]')
print(diagnostico_pca, n = Inf)

message('\n[Loadings PC1 por área]')
walk(resultados_area, function(r) {
  message('--- ', r$area, ' (', round(r$var_explicada * 100, 1), '% var.) ---')
  print(sort(r$loadings, decreasing = TRUE))
})

# Exporta loadings em formato longo
loadings_long <- map_dfr(resultados_area, function(r) {
  tibble(area = r$area, indicador = names(r$loadings), loading = r$loadings)
})

write_csv(loadings_long, file.path(DIR_SAIDA, 'iepb_loadings_pca.csv'))


# --- Etapa 3: Construção final ------------------------------------------------

# Três versões do IEPB:
#   (a) peso igual       (1/7 por área)
#   (b) peso arbitrário  (theory-driven)
#   (c) meta-PCA         (só diagnóstico)
# Cada versão é calculada com:
#   - z-score histórico (base)
#   - z-score em janela móvel de 30 meses

scores_area <- map_dfr(resultados_area, function(r) {
  r$score |> mutate(area = r$area)
})

# Scores de área com janela móvel (recalculados via média simples dos
# indicadores normalizados com janela móvel, dentro de cada área)
scores_area_zm <- dados_zscore_movel |>
  filter(!is.na(valor_zm)) |>
  group_by(area, data) |>
  summarise(valor = mean(valor_zm, na.rm = TRUE), .groups = 'drop')

# Montar wide com z-score histórico e janela móvel
scores_wide    <- scores_area    |> pivot_wider(names_from = area, values_from = valor)
scores_wide_zm <- scores_area_zm |> pivot_wider(names_from = area, values_from = valor)

completos_final    <- scores_wide    |> drop_na() |> arrange(data)
write_csv(completos_final, file.path(DIR_SAIDA, 'iepb_series_janela_completa.csv'))

completos_final_zm <- scores_wide_zm |> drop_na() |> arrange(data)
write_csv(completos_final_zm, file.path(DIR_SAIDA, 'iepb_series_janela_30meses.csv'))

message('\n[Combinação final — z histórico] período: ',
        min(completos_final$data), ' a ', max(completos_final$data),
        ' (', nrow(completos_final), ' meses)')

message('[Combinação final — z móvel 30m]  período: ',
        min(completos_final_zm$data), ' a ', max(completos_final_zm$data),
        ' (', nrow(completos_final_zm), ' meses)')

# Função genérica de combinação
combinar_iepb <- function(df_wide, pesos_arb) {
  datas   <- df_wide$data
  matriz  <- df_wide |> select(-data) |> as.matrix()
  
  # (a) Peso igual
  peso_igual <- rowMeans(matriz)
  
  # (b) Peso arbitrário: reordena pesos conforme colunas presentes
  cols_presentes <- colnames(matriz)
  pesos_ord      <- pesos_arb[cols_presentes]
  pesos_ord      <- pesos_ord / sum(pesos_ord, na.rm = TRUE)  # renormaliza se alguma área faltar
  peso_arb       <- as.numeric(matriz %*% pesos_ord)
  
  # (c) Meta-PCA
  pca_f   <- prcomp(matriz, center = TRUE, scale. = TRUE)
  pc1_f   <- pca_f$x[, 1]
  flip_f  <- if (cor(pc1_f, rowMeans(matriz)) < 0) -1L else 1L
  pc1_f   <- pc1_f * flip_f
  meta_pca <- (pc1_f - mean(pc1_f)) / sd(pc1_f)
  
  var_expl_meta    <- summary(pca_f)$importance[2, 1]
  loadings_meta    <- sort(pca_f$rotation[, 1] * flip_f, decreasing = TRUE)
  cor_igual_meta   <- round(cor(peso_igual, meta_pca), 3)
  cor_igual_arb    <- round(cor(peso_igual, peso_arb), 3)
  
  message('  var. explicada meta-PCA: ', round(var_expl_meta * 100, 1), '%')
  message('  cor(peso_igual, meta_pca): ', cor_igual_meta)
  message('  cor(peso_igual, peso_arb): ', cor_igual_arb)
  message('  loadings meta-PCA:')
  print(loadings_meta)
  
  # Padroniza peso_igual e peso_arb para z-score (comparabilidade com meta-PCA)
  zscore <- function(x) (x - mean(x)) / sd(x)
  
  tibble(
    data             = datas,
    iepb_peso_igual  = zscore(peso_igual),
    iepb_peso_arb    = zscore(peso_arb),
    iepb_meta_pca    = meta_pca
  )
}

message('\n--- Combinação com z-score histórico ---')
iepb_historico <- combinar_iepb(completos_final, PESOS_ARBITRARIOS)

message('\n--- Combinação com z-score janela móvel 30 meses ---')
iepb_movel <- combinar_iepb(completos_final_zm, PESOS_ARBITRARIOS) |>
  rename_with(~ paste0(.x, '_zm'), -data)


# --- Etapa 4: Decomposições ---------------------------------------------------

# Cálculo de médias-móveis (MM3 e MM6)
mm <- function(x, k) as.numeric(zoo::rollmean(x, k = k, fill = NA, align = 'right'))

iepb_com_mm <- iepb_historico |>
  mutate(
    iepb_peso_igual_mm3 = mm(iepb_peso_igual, 3),
    iepb_peso_igual_mm6 = mm(iepb_peso_igual, 6),
    iepb_peso_arb_mm3   = mm(iepb_peso_arb,   3),
    iepb_peso_arb_mm6   = mm(iepb_peso_arb,   6),
    iepb_meta_pca_mm3   = mm(iepb_meta_pca,   3),
    iepb_meta_pca_mm6   = mm(iepb_meta_pca,   6)
  )

iepb_final <- iepb_com_mm |>
  left_join(iepb_movel, by = 'data')

# Decomposição do IEPB peso igual em dois grupos:
#   Pressão de Custo  (P): custo_vida, energia_combustiveis, credito
#   Risco Social      (R): trabalho_informalidade, inadimplencia, beneficios_sociais, saude
#
# IEPB-P e IEPB-R são padronizados com a MESMA média/desvio do
# peso_igual bruto (não cada um com a sua) para que a decomposição
# (iepb_p*3 + iepb_r*4)/7 == iepb_peso_igual seja exata, não aproximada.

AREAS_PRESSAO_CUSTO <- c('custo_vida', 'energia_combustiveis', 'credito')
AREAS_RISCO_SOCIAL  <- c('trabalho_informalidade', 'inadimplencia', 'beneficios_sociais', 'saude')

sub_raw <- completos_final |>
  transmute(
    data  = data,
    p_raw = rowMeans(across(all_of(AREAS_PRESSAO_CUSTO)), na.rm = TRUE),
    r_raw = rowMeans(across(all_of(AREAS_RISCO_SOCIAL)),  na.rm = TRUE)
  )

peso_igual_raw <- (sub_raw$p_raw * 3 + sub_raw$r_raw * 4) / 7
mu    <- mean(peso_igual_raw)
sigma <- sd(peso_igual_raw)

sub_indices <- sub_raw |>
  mutate(
    iepb_p = (p_raw - mu) / sigma,
    iepb_r = (r_raw - mu) / sigma
  ) |>
  select(data, iepb_p, iepb_r)

iepb_final <- iepb_final |>
  left_join(sub_indices, by = 'data') |>
  mutate(
    iepb_p_mm3 = mm(iepb_p, 3),
    iepb_r_mm3 = mm(iepb_r, 3),
    iepb_p_mm6 = mm(iepb_p, 6),
    iepb_r_mm6 = mm(iepb_r, 6)
  )

# Verificação de consistência, deve ser ~0 (ponto flutuante)
verificacao_decomp <- iepb_final |>
  mutate(
    iepb_check = (iepb_p * 3 + iepb_r * 4) / 7,
    iepb_diff  = abs(iepb_check - iepb_peso_igual)
  )

message('\n[Verificação] decomposição P/R vs peso_igual — max diff: ',
        format(max(verificacao_decomp$iepb_diff, na.rm = TRUE), scientific = TRUE))

# Mesma decomposição P/R, agora para a janela móvel de 30 meses: mesma lógica
sub_raw_zm <- completos_final_zm |>
  transmute(
    data  = data,
    p_raw = rowMeans(across(all_of(AREAS_PRESSAO_CUSTO)), na.rm = TRUE),
    r_raw = rowMeans(across(all_of(AREAS_RISCO_SOCIAL)),  na.rm = TRUE)
  )

peso_igual_raw_zm <- (sub_raw_zm$p_raw * 3 + sub_raw_zm$r_raw * 4) / 7
mu_zm    <- mean(peso_igual_raw_zm)
sigma_zm <- sd(peso_igual_raw_zm)

sub_indices_zm <- sub_raw_zm |>
  mutate(
    iepb_p_zm = (p_raw - mu_zm) / sigma_zm,
    iepb_r_zm = (r_raw - mu_zm) / sigma_zm
  ) |>
  select(data, iepb_p_zm, iepb_r_zm)

iepb_final <- iepb_final |>
  left_join(sub_indices_zm, by = 'data')

# Verificação de consistência análoga, para a janela móvel
verificacao_decomp_zm <- iepb_final |>
  mutate(
    iepb_check_zm = (iepb_p_zm * 3 + iepb_r_zm * 4) / 7,
    iepb_diff_zm  = abs(iepb_check_zm - iepb_peso_igual_zm)
  )

message('[Verificação ZM] decomposição P/R vs peso_igual_zm — max diff: ',
        format(max(verificacao_decomp_zm$iepb_diff_zm, na.rm = TRUE), scientific = TRUE))

# Percentil empírico e faixas de score: z histórico
funcao_ecdf <- ecdf(iepb_final$iepb_peso_arb)

iepb_final <- iepb_final |>
  mutate(
    iepb_percentil = funcao_ecdf(iepb_peso_arb) * 100,
    iepb_faixa = case_when(
      iepb_peso_arb < -1.5 ~ 'Muito baixo',
      iepb_peso_arb < -0.5 ~ 'Baixo',
      iepb_peso_arb <  0.5 ~ 'Normal',
      iepb_peso_arb <  1.5 ~ 'Elevado',
      TRUE                 ~ 'Crítico'
    ),
    iepb_faixa = factor(
      iepb_faixa,
      levels = c('Muito baixo', 'Baixo', 'Normal',
                 'Elevado', 'Crítico'),
      ordered = TRUE
    )
  )

# Percentil empírico e faixas de score: janela móvel de 30 meses
funcao_ecdf_zm <- ecdf(iepb_final$iepb_peso_arb_zm)

iepb_final <- iepb_final |>
  mutate(
    iepb_percentil_zm = funcao_ecdf_zm(iepb_peso_arb_zm) * 100,
    iepb_faixa_zm = case_when(
      iepb_peso_arb_zm < -1.5 ~ 'Muito baixo',
      iepb_peso_arb_zm < -0.5 ~ 'Baixo',
      iepb_peso_arb_zm <  0.5 ~ 'Normal',
      iepb_peso_arb_zm <  1.5 ~ 'Elevado',
      TRUE                    ~ 'Crítico'
    ),
    iepb_faixa_zm = factor(
      iepb_faixa_zm,
      levels = c('Muito baixo', 'Baixo', 'Normal',
                 'Elevado', 'Crítico'),
      ordered = TRUE
    )
  )


# --- Consolidação e Gravação --------------------------------------------------

write_csv(scores_area,     file.path(DIR_SAIDA, 'iepb_scores_area.csv'))
write_csv(diagnostico_pca, file.path(DIR_SAIDA, 'iepb_diagnostico_pca.csv'))
write_csv(iepb_final,      file.path(DIR_SAIDA, 'iepb_final.csv'))

message('\n[OK] Arquivos gravados:')
message('     iepb_scores_area.csv  — scores PC1 por área')
message('     iepb_final.csv        — ', ncol(iepb_final) - 1, ' colunas de índice | ',
        nrow(iepb_final), ' meses | ', min(iepb_final$data), ' a ', max(iepb_final$data))

# Resumo do output
message('\n[Colunas iepb_final.csv]')
message('  z-score histórico (z de toda a série):')
message('    iepb_peso_igual      — peso 1/7 por área')
message('    iepb_peso_igual_mm3  — MM3 do anterior')
message('    iepb_peso_igual_mm6  — MM6 do anterior')
message('    iepb_peso_arb        — pesos teoria-driven')
message('    iepb_peso_arb_mm3    — MM3 do anterior')
message('    iepb_peso_arb_mm6    — MM6 do anterior')
message('    iepb_meta_pca        — meta-PCA (diagnóstico)')
message('    iepb_meta_pca_mm3    — MM3 do anterior')
message('    iepb_meta_pca_mm6    — MM6 do anterior')
message('  z-score janela móvel 30 meses:')
message('    iepb_peso_igual_zm   — peso 1/7 por área')
message('    iepb_peso_arb_zm     — pesos teoria-driven')
message('    iepb_meta_pca_zm     — meta-PCA (diagnóstico)')
message('  decomposição P/R:')
message('    iepb_p, iepb_r             — z histórico')
message('    iepb_p_mm3/mm6, iepb_r_mm3/mm6')
message('    iepb_p_zm, iepb_r_zm       — janela móvel 30 meses')
message('  percentil e faixa:')
message('    iepb_percentil, iepb_faixa       — z histórico')
message('    iepb_percentil_zm, iepb_faixa_zm — janela móvel 30 meses')
