# ==============================================================================
# Análise Exploratória de Dados: Desempenho Escolar em Língua Portuguesa
# Conjunto de dados: student-por.csv (UCI Machine Learning Repository)
# Autores: Wesley Arruda Farias, Pedro Henrique Marinho, Tiago dos Santos Diniz
# Curso: Bacharelado em Estatística — Universidade Federal do Amazonas (UFAM)
#
# Execução a partir do diretório raiz do projeto:
#   Rscript scripts_analise.R
# ==============================================================================

# ------------------------------------------------------------------------------
# 0. Carregamento de pacotes, tema gráfico, leitura dos dados e funções auxiliares
# ------------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(scales)
  library(knitr)
})

# Padronização visual dos gráficos (paleta editorial Forest & Sage, sóbria e acessível)
cor_primaria   <- "#01472E"
cor_secundaria <- "#B33A26"
cor_urbana     <- "#01472E"
cor_rural      <- "#52734D"
cor_cinza      <- "#3E6254"
cor_fundo      <- "#FCFBF2"
cor_grade      <- "#DCE2C8"

theme_aed <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background   = element_rect(fill = cor_fundo, color = NA),
      panel.background  = element_rect(fill = cor_fundo, color = NA),
      panel.grid.major  = element_line(color = cor_grade, linewidth = 0.45),
      panel.grid.minor  = element_blank(),
      plot.title        = element_text(face = "bold", color = "#01472E", size = base_size + 2, margin = margin(b = 4)),
      plot.subtitle     = element_text(color = "#285644", size = base_size - 0.5, margin = margin(b = 10)),
      plot.caption      = element_text(color = "#3E6254", size = base_size - 2, hjust = 0, margin = margin(t = 10)),
      axis.title        = element_text(face = "bold", color = "#01472E", size = base_size - 0.2),
      axis.text         = element_text(color = "#214F3D", size = base_size - 0.8),
      legend.title      = element_text(face = "bold", color = "#01472E", size = base_size - 0.6),
      legend.text       = element_text(color = "#214F3D", size = base_size - 0.8),
      legend.position   = "top",
      legend.background = element_rect(fill = cor_fundo, color = NA),
      legend.key        = element_rect(fill = cor_fundo, color = NA),
      strip.background  = element_rect(fill = "#E9EDC9", color = NA),
      strip.text        = element_text(face = "bold", color = "#01472E", size = base_size - 0.2, margin = margin(t = 6, b = 6)),
      plot.margin       = margin(14, 16, 12, 14)
    )
}

theme_set(theme_aed())

# Leitura do banco de dados original (caminho relativo à raiz do projeto; separador ';')
caminho_dados <- file.path("student-por.csv")
if (!file.exists(caminho_dados)) {
  stop("Arquivo 'student-por.csv' não encontrado no diretório raiz do projeto.")
}
dados <- read.csv2(caminho_dados, stringsAsFactors = FALSE)

# Variância descritiva com divisor n (conforme especificado para a Seção 5)
var_desc <- function(x) {
  mean((x - mean(x))^2)
}

# Coeficiente de assimetria amostral (momento padronizado) para apoio descritivo
assimetria_desc <- function(x) {
  m3 <- mean((x - mean(x))^3)
  m2 <- mean((x - mean(x))^2)
  m3 / (m2^(3 / 2))
}

# ------------------------------------------------------------------------------
# 1. Conhecimento e Organização dos Dados
# ------------------------------------------------------------------------------

# 1.1 Estrutura do banco de dados
n_obs  <- nrow(dados)
n_vars <- ncol(dados)
n_num  <- sum(sapply(dados, is.numeric))
n_chr  <- sum(sapply(dados, is.character))

tab_estrutura <- data.frame(
  Caracteristica = c(
    "Arquivo analisado",
    "Número de observações (estudantes)",
    "Número de variáveis (colunas)",
    "Variáveis armazenadas como inteiras/numéricas",
    "Variáveis armazenadas como texto (categóricas)"
  ),
  Valor = c(
    "student-por.csv",
    as.character(n_obs),
    as.character(n_vars),
    as.character(n_num),
    as.character(n_chr)
  )
)

# 1.2 Classificação das variáveis
tab_classificacao <- data.frame(
  Variavel = c(
    "school", "address", "sex", "Medu", "studytime",
    "failures", "absences", "age", "G1", "G2", "G3"
  ),
  Significado = c(
    "Escola frequentada pelo estudante",
    "Tipo de residência do estudante",
    "Sexo do estudante",
    "Nível de escolaridade da mãe",
    "Tempo semanal dedicado aos estudos",
    "Número de reprovações escolares anteriores",
    "Número total de faltas escolares no ano letivo",
    "Idade do estudante",
    "Nota obtida no 1º período de Língua Portuguesa",
    "Nota obtida no 2º período de Língua Portuguesa",
    "Nota final na disciplina de Língua Portuguesa"
  ),
  Classificacao = c(
    "Qualitativa nominal",
    "Qualitativa nominal",
    "Qualitativa nominal",
    "Qualitativa ordinal",
    "Qualitativa ordinal",
    "Quantitativa discreta",
    "Quantitativa discreta",
    "Quantitativa contínua (registrada de forma discreta em anos completos)",
    "Quantitativa contínua (registrada de forma discreta em pontos inteiros)",
    "Quantitativa contínua (registrada de forma discreta em pontos inteiros)",
    "Quantitativa contínua (registrada de forma discreta em pontos inteiros)"
  ),
  Unidade_ou_Escala = c(
    "Categorias: GP (Gabriel Pereira) e MS (Mousinho da Silveira)",
    "Categorias: U (urbana) e R (rural)",
    "Categorias: F (feminino) e M (masculino)",
    "Escala ordinal: 0 (nenhuma) a 4 (ensino superior)",
    "Faixas ordinais: 1 (<2h), 2 (2–5h), 3 (5–10h), 4 (>10h)",
    "Contagem (0, 1, 2; valor 3 representa 3 ou mais)",
    "Contagem de faltas (escala inteira de 0 a 93; observado: 0 a 32)",
    "Anos completos (observado: 15 a 22 anos)",
    "Pontos na escala de 0 a 20 (observado: 0 a 19)",
    "Pontos na escala de 0 a 20 (observado: 0 a 19)",
    "Pontos na escala de 0 a 20 (observado: 0 a 19)"
  )
)

# 1.3 Auditoria de qualidade dos dados
total_na <- sum(is.na(dados))
total_vazias <- sum(sapply(dados, function(x) {
  if (is.character(x)) sum(trimws(x) == "") else 0
}))

dup_exatas  <- sum(duplicated(dados))
cols_perfil <- setdiff(names(dados), c("absences", "G1", "G2", "G3"))
dup_perfil  <- sum(duplicated(dados[, cols_perfil]))

fora_faixa <- c(
  age        = sum(dados$age < 15 | dados$age > 22),
  Medu_Fedu  = sum(dados$Medu < 0 | dados$Medu > 4 | dados$Fedu < 0 | dados$Fedu > 4),
  study_trav = sum(dados$studytime < 1 | dados$studytime > 4 | dados$traveltime < 1 | dados$traveltime > 4),
  failures   = sum(dados$failures < 0 | dados$failures > 3),
  escala_1_5 = sum(dados$famrel < 1 | dados$famrel > 5 | dados$freetime < 1 | dados$freetime > 5 |
                   dados$goout < 1 | dados$goout > 5 | dados$Dalc < 1 | dados$Dalc > 5 |
                   dados$Walc < 1 | dados$Walc > 5 | dados$health < 1 | dados$health > 5),
  absences   = sum(dados$absences < 0 | dados$absences > 93),
  notas      = sum(dados$G1 < 0 | dados$G1 > 20 | dados$G2 < 0 | dados$G2 > 20 | dados$G3 < 0 | dados$G3 > 20)
)
total_fora_faixa <- sum(fora_faixa)

cat_problemas <- sum(sapply(dados, function(x) {
  if (is.character(x)) sum(x != trimws(x)) else 0
}))

n_g3_zero     <- sum(dados$G3 == 0)
n_g3_zero_abs <- sum(dados$G3 == 0 & dados$absences == 0)
n_g1_zero     <- sum(dados$G1 == 0)

tab_qualidade <- data.frame(
  Verificacao = c(
    "Valores ausentes (NA)",
    "Cadeias de texto vazias ou em branco",
    "Valores fora dos domínios válidos (impossíveis)",
    "Categorias com espaços excedentes ou codificação irregular",
    "Registros completamente duplicados",
    "Pares com perfil sociodemográfico idêntico (notas/faltas distintas)",
    "Estudantes com nota final nula (G3 = 0) e zero faltas (absences = 0)",
    "Estudantes com G1 = 0 seguido de notas regulares em G2 e G3"
  ),
  Resultado = c(
    total_na,
    total_vazias,
    total_fora_faixa,
    cat_problemas,
    dup_exatas,
    dup_perfil,
    n_g3_zero_abs,
    n_g1_zero
  )
)

casos_atencao <- dados %>%
  mutate(ID = row_number()) %>%
  filter(G1 == 0 | G3 == 1 | (G3 == 0 & G1 >= 9)) %>%
  select(ID, school, sex, age, failures, absences, G1, G2, G3)

# ------------------------------------------------------------------------------
# 2. Análise Exploratória Univariada (Nota Final G3)
# ------------------------------------------------------------------------------

# 2.1 Distribuição de frequências de G3
tab_g3 <- dados %>%
  mutate(G3_fac = factor(G3, levels = 0:20)) %>%
  count(G3_fac, .drop = FALSE, name = "fi") %>%
  mutate(
    fr = fi / sum(fi),
    fp = fr * 100,
    Fi = cumsum(fi),
    Fp = cumsum(fp)
  )

linha_total_g3 <- data.frame(
  G3_fac = "Total",
  fi = sum(tab_g3$fi),
  fr = sum(tab_g3$fr),
  fp = sum(tab_g3$fp),
  Fi = NA_integer_,
  Fp = NA_real_
)

tab_g3_exib <- bind_rows(
  tab_g3 %>% mutate(G3_fac = as.character(G3_fac)),
  linha_total_g3
)

# 2.2 Medidas resumo de G3 e limites de Tukey
g3 <- dados$G3

media_g3 <- mean(g3)
md_g3    <- median(g3)
q1_g3    <- as.numeric(quantile(g3, 0.25))
q3_g3    <- as.numeric(quantile(g3, 0.75))
sd_g3    <- sd(g3)
aiq_g3   <- IQR(g3)
min_g3   <- min(g3)
max_g3   <- max(g3)
cv_g3    <- (sd_g3 / media_g3) * 100
asym_g3  <- assimetria_desc(g3)

lim_inf_g3 <- q1_g3 - 1.5 * aiq_g3
lim_sup_g3 <- q3_g3 + 1.5 * aiq_g3
n_out_inf  <- sum(g3 < lim_inf_g3)
n_out_sup  <- sum(g3 > lim_sup_g3)

tab_resumo_g3 <- data.frame(
  Medida = c(
    "Média ($\\bar{x}$)",
    "Mediana ($Md$)",
    "Primeiro quartil ($Q_1$)",
    "Terceiro quartil ($Q_3$)",
    "Desvio padrão ($s$)",
    "Amplitude interquartílica ($AIQ$)",
    "Mínimo ($\\min(x)$)",
    "Máximo ($\\max(x)$)",
    "Coeficiente de variação ($CV$)"
  ),
  Valor = c(
    sprintf("%.2f pontos", media_g3),
    sprintf("%.2f pontos", md_g3),
    sprintf("%.2f pontos", q1_g3),
    sprintf("%.2f pontos", q3_g3),
    sprintf("%.2f pontos", sd_g3),
    sprintf("%.2f pontos", aiq_g3),
    sprintf("%d pontos", min_g3),
    sprintf("%d pontos", max_g3),
    sprintf("%.2f%%", cv_g3)
  )
)

# 2.3 Representações gráficas de G3
linhas_ref_g3 <- data.frame(
  Medida = c(
    sprintf("Média (%.2f)", media_g3),
    sprintf("Mediana (%.2f)", md_g3)
  ),
  Valor = c(media_g3, md_g3)
)

p_hist_g3 <- ggplot(dados, aes(x = G3)) +
  geom_histogram(
    binwidth = 1,
    center = 0,
    fill = cor_primaria,
    color = cor_fundo,
    alpha = 0.90
  ) +
  geom_vline(
    data = linhas_ref_g3,
    aes(xintercept = Valor, color = Medida, linetype = Medida),
    linewidth = 1
  ) +
  scale_x_continuous(breaks = seq(0, 20, by = 1), limits = c(-0.6, 20.6)) +
  scale_color_manual(values = c(cor_secundaria, "#B57C1E")) +
  scale_linetype_manual(values = c("dashed", "solid")) +
  labs(
    title = "Distribuição das Notas Finais em Língua Portuguesa (G3)",
    subtitle = "Classes unitárias centradas nos valores inteiros (n = 649 estudantes)",
    x = "Nota final — G3 (pontos, escala de 0 a 20)",
    y = "Frequência absoluta (nº de estudantes)",
    color = "Medida de posição:",
    linetype = "Medida de posição:",
    caption = "Fonte: Elaboração própria a partir de student-por.csv (UCI Machine Learning Repository)."
  )

ponto_media_g3 <- data.frame(x = media_g3, y = "", Tipo = "Média amostral")

p_box_g3 <- ggplot(dados, aes(x = G3, y = "")) +
  geom_boxplot(
    fill = "#CCD5AE",
    color = cor_primaria,
    width = 0.42,
    outlier.color = cor_secundaria,
    outlier.size = 2.6,
    outlier.alpha = 0.85
  ) +
  geom_point(
    data = ponto_media_g3,
    aes(x = x, y = y, shape = Tipo),
    color = cor_primaria,
    fill = cor_secundaria,
    size = 3.6
  ) +
  scale_x_continuous(breaks = seq(0, 20, by = 1), limits = c(-0.5, 20.5)) +
  scale_shape_manual(values = c("Média amostral" = 23)) +
  labs(
    title = "Boxplot da Nota Final (G3)",
    subtitle = "Limites de Tukey: [4,0 ; 20,0] — 16 observações potencialmente atípicas na cauda inferior (15 zeros e 1 nota igual a 1)",
    x = "Nota final — G3 (pontos, escala de 0 a 20)",
    y = NULL,
    shape = NULL,
    caption = "Nota: Pontos vermelhos circulares representam observações inferiores a Q1 − 1,5 × AIQ = 4 pontos."
  ) +
  theme(
    axis.text.y  = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.y = element_blank()
  )

# ------------------------------------------------------------------------------
# 3. Associação entre Duas Variáveis Qualitativas (school x address)
# ------------------------------------------------------------------------------

# 3.1 Tabela de contingência
dados_et3 <- dados %>%
  mutate(
    Escola = factor(school, levels = c("GP", "MS"),
                    labels = c("GP (Gabriel Pereira)", "MS (Mousinho da Silveira)")),
    Residencia = factor(address, levels = c("U", "R"),
                        labels = c("Urbana (U)", "Rural (R)"))
  )

tab_cont <- table(dados_et3$Escola, dados_et3$Residencia)
tab_cont_marg <- addmargins(tab_cont)

df_cont <- as.data.frame.matrix(tab_cont_marg)
df_cont <- cbind(Escola = rownames(df_cont), df_cont)
rownames(df_cont) <- NULL
df_cont$Escola[df_cont$Escola == "Sum"] <- "Total marginal"

# 3.2 Distribuições condicionais por linha
prop_linha <- prop.table(tab_cont, margin = 1) * 100
prop_geral <- prop.table(colSums(tab_cont)) * 100

df_cond <- data.frame(
  Escola = c(rownames(prop_linha), "Total geral (perfil marginal)"),
  Urbana = c(prop_linha[, "Urbana (U)"], prop_geral["Urbana (U)"]),
  Rural  = c(prop_linha[, "Rural (R)"],  prop_geral["Rural (R)"]),
  Total  = c(100, 100, 100)
)

# 3.3 Gráfico de barras empilhadas proporcionais (100%)
df_plot_et3 <- dados_et3 %>%
  count(Escola, Residencia) %>%
  group_by(Escola) %>%
  mutate(
    prop = n / sum(n),
    rotulo = sprintf("%.1f%%\n(n = %d)", prop * 100, n)
  ) %>%
  ungroup()

prop_urb_geral <- mean(dados$address == "U")

p_barras_prop <- ggplot(df_plot_et3, aes(x = Escola, y = prop, fill = Residencia)) +
  geom_col(width = 0.44, color = cor_fundo, linewidth = 0.7, position = position_stack(reverse = TRUE)) +
  geom_hline(
    yintercept = prop_urb_geral,
    linetype = "dashed",
    color = cor_primaria,
    linewidth = 0.85
  ) +
  geom_label(
    aes(label = rotulo, fill = Residencia),
    position = position_stack(vjust = 0.5, reverse = TRUE),
    color = "#FEFAE0",
    fontface = "bold",
    size = 3.7,
    linewidth = 0,
    label.padding = unit(0.22, "lines"),
    show.legend = FALSE
  ) +
  annotate(
    "label",
    x = 1.5,
    y = prop_urb_geral,
    label = sprintf("Média global urbana:\n%.1f%%", prop_urb_geral * 100),
    fill = "#FEFAE0",
    color = cor_primaria,
    size = 3.1,
    fontface = "italic",
    lineheight = 1.08,
    linewidth = 0.3,
    label.padding = unit(0.3, "lines")
  ) +
  scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.05))) +
  scale_fill_manual(values = c("Urbana (U)" = cor_urbana, "Rural (R)" = cor_rural)) +
  labs(
    title = "Composição Residencial dos Estudantes por Escola",
    subtitle = "Percentuais condicionais por escola (barras proporcionais a 100%)",
    x = "Escola frequentada",
    y = "Percentual condicional de estudantes (%)",
    fill = "Tipo de residência:",
    caption = "Fonte: Elaboração própria a partir de student-por.csv (n = 649)."
  )

# 3.4 Grau de associação descritivo (Q^2, V de Cramér, C de Pearson)
O <- as.matrix(tab_cont)
n_tot <- sum(O)
E <- outer(rowSums(O), colSums(O)) / n_tot

Q2 <- sum((O - E)^2 / E)

k_min <- min(nrow(O), ncol(O))
V_cramer <- sqrt(Q2 / (n_tot * (k_min - 1)))

C_pearson   <- sqrt(Q2 / (Q2 + n_tot))
C_max       <- sqrt((k_min - 1) / k_min)
C_corrigido <- C_pearson / C_max

tab_assoc_qual <- data.frame(
  Medida = c(
    "Discrepância qui-quadrado descritiva ($Q^2$)",
    "Coeficiente $V$ de Cramér ($= |\\phi|$ em tabela $2\\times 2$)",
    "Coeficiente de contingência de Pearson ($C$)",
    "Coeficiente de contingência corrigido ($C / C_{\\max}$)"
  ),
  Valor = c(Q2, V_cramer, C_pearson, C_corrigido),
  Escala = c(
    "$[0, +\\infty)$",
    "$[0, 1]$",
    "$[0, 0{,}7071]$",
    "$[0, 1]$"
  )
)

# ------------------------------------------------------------------------------
# 4. Associação entre Duas Variáveis Quantitativas (G1 x G3)
# ------------------------------------------------------------------------------

# 4.1 Diagrama de dispersão com áreas proporcionais à frequência
dados_disp <- dados %>%
  mutate(
    Perfil_ponto = case_when(
      G3 == 0 | G3 == 1 | G1 == 0 ~ "Observação incomum (G1 = 0 ou G3 <= 1)",
      TRUE ~ "Corpo principal da distribuição"
    )
  )

p_disp_g1_g3 <- ggplot(dados_disp, aes(x = G1, y = G3, color = Perfil_ponto)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#5B7466", linewidth = 0.75) +
  geom_count(alpha = 0.80) +
  scale_size_area(max_size = 9, breaks = c(1, 5, 15, 30, 45)) +
  scale_color_manual(values = c(
    "Corpo principal da distribuição" = cor_primaria,
    "Observação incomum (G1 = 0 ou G3 <= 1)" = cor_secundaria
  )) +
  scale_x_continuous(breaks = seq(0, 20, by = 2), limits = c(-0.5, 20)) +
  scale_y_continuous(breaks = seq(0, 20, by = 2), limits = c(-0.5, 20)) +
  annotate("text", x = 2.5, y = 5.1, label = "Linha G3 = G1", color = cor_cinza, size = 3.4, fontface = "italic") +
  annotate("text", x = 0.6, y = 12.6, label = "Obs. #1\n(G1=0, G3=11)", color = cor_secundaria, size = 3.0, hjust = 0) +
  annotate("text", x = 11.4, y = 1.8, label = "Obs. #173 (G1=10, G3=1)\ne #164 (G1=11, G3=0)", color = cor_secundaria, size = 3.0, hjust = 0) +
  labs(
    title = "Relação entre a Nota do 1º Período (G1) e a Nota Final (G3)",
    subtitle = "Diagrama de dispersão com áreas proporcionais à frequência de pares (G1, G3)",
    x = "Nota do 1º período — G1 (pontos, escala de 0 a 20)",
    y = "Nota final — G3 (pontos, escala de 0 a 20)",
    size = "Nº de estudantes:",
    color = "Perfil:",
    caption = "Fonte: Elaboração própria a partir de student-por.csv (n = 649). A linha tracejada representa igualdade exata (G3 = G1)."
  ) +
  guides(
    color = guide_legend(override.aes = list(size = 4)),
    size  = guide_legend(override.aes = list(color = cor_primaria))
  ) +
  theme(legend.box = "vertical", legend.spacing.y = unit(0.05, "cm"))

# 4.2 Covariância, Pearson e Spearman
cov_g1_g3  <- cov(dados$G1, dados$G3)
r_pearson  <- cor(dados$G1, dados$G3, method = "pearson")
r_spearman <- cor(dados$G1, dados$G3, method = "spearman")

sub_pos <- dados %>% filter(G1 > 0, G3 > 0)
r_p_pos <- cor(sub_pos$G1, sub_pos$G3, method = "pearson")
r_s_pos <- cor(sub_pos$G1, sub_pos$G3, method = "spearman")

tab_corr <- data.frame(
  Medida = c(
    "Covariância amostral $\\text{Cov}(G1, G3)$",
    "Coeficiente de correlação linear de Pearson ($r_P$)",
    "Coeficiente de correlação de Spearman ($r_S$)"
  ),
  Valor = c(
    sprintf("%.4f pontos²", cov_g1_g3),
    sprintf("%.4f", r_pearson),
    sprintf("%.4f", r_spearman)
  )
)

# ------------------------------------------------------------------------------
# 5. Associação entre Variável Qualitativa e Quantitativa (school x G3)
# ------------------------------------------------------------------------------

# 5.1 Medidas resumo de G3 por escola
tab_esc <- dados %>%
  mutate(Escola = ifelse(school == "GP", "GP (Gabriel Pereira)", "MS (Mousinho da Silveira)")) %>%
  group_by(Escola) %>%
  summarise(
    n    = n(),
    xbar = mean(G3),
    Md   = median(G3),
    s    = sd(G3),
    Q1   = quantile(G3, 0.25),
    Q3   = quantile(G3, 0.75),
    AIQ  = IQR(G3),
    .groups = "drop"
  )

tab_esc_total <- dados %>%
  summarise(
    Escola = "Total geral",
    n    = n(),
    xbar = mean(G3),
    Md   = median(G3),
    s    = sd(G3),
    Q1   = quantile(G3, 0.25),
    Q3   = quantile(G3, 0.75),
    AIQ  = IQR(G3)
  )

tab_esc_final <- bind_rows(tab_esc, tab_esc_total)

# 5.2 Gráficos comparativos (boxplot e histogramas percentuais)
dados_et5 <- dados %>%
  mutate(
    Escola = factor(school, levels = c("GP", "MS"),
                    labels = c("GP (Gabriel Pereira)\nn = 423", "MS (Mousinho da Silveira)\nn = 226"))
  )

medias_esc <- dados_et5 %>%
  group_by(Escola) %>%
  summarise(Media = mean(G3), .groups = "drop") %>%
  mutate(Tipo = "Média do grupo")

p_box_escola <- ggplot(dados_et5, aes(x = Escola, y = G3, fill = Escola)) +
  geom_boxplot(
    width = 0.45,
    alpha = 0.85,
    color = cor_primaria,
    outlier.color = cor_secundaria,
    outlier.size = 2.4,
    outlier.alpha = 0.88
  ) +
  geom_point(
    data = medias_esc,
    aes(x = Escola, y = Media, shape = Tipo),
    inherit.aes = FALSE,
    color = cor_primaria,
    fill = "#D4A024",
    size = 3.6
  ) +
  scale_fill_manual(values = c("#CCD5AE", "#DFC6A6"), guide = "none") +
  scale_shape_manual(values = c("Média do grupo" = 23)) +
  scale_y_continuous(breaks = seq(0, 20, by = 2), limits = c(-0.5, 20)) +
  labs(
    title = "Comparação da Nota Final (G3) entre as Escolas",
    subtitle = "Boxplot lado a lado com destaque para médias grupais e observações potencialmente atípicas",
    x = "Escola frequentada",
    y = "Nota final — G3 (pontos, escala de 0 a 20)",
    shape = NULL,
    caption = "Fonte: Elaboração própria a partir de student-por.csv.\nPontos vermelhos indicam valores fora dos limites de Tukey de cada escola."
  )

medianas_esc <- dados_et5 %>%
  group_by(Escola) %>%
  summarise(Mediana = median(G3), .groups = "drop")

p_hist_escola <- ggplot(dados_et5, aes(x = G3, fill = Escola)) +
  geom_histogram(
    aes(y = after_stat(density) * 100),
    binwidth = 1,
    center = 0,
    color = cor_fundo,
    alpha = 0.88
  ) +
  geom_vline(
    data = medianas_esc,
    aes(xintercept = Mediana),
    linetype = "dashed",
    color = cor_primaria,
    linewidth = 0.9
  ) +
  facet_wrap(~ Escola, ncol = 2) +
  scale_fill_manual(values = c(cor_primaria, cor_secundaria), guide = "none") +
  scale_x_continuous(breaks = seq(0, 20, by = 2), limits = c(-0.6, 20.6)) +
  labs(
    title = "Distribuição Percentual das Notas Finais (G3) por Escola",
    subtitle = "Escala relativa (%) por escola; linhas tracejadas indicam as medianas",
    x = "Nota final — G3 (pontos, escala de 0 a 20)",
    y = "Percentual de estudantes na escola (%)",
    caption = "Fonte: Elaboração própria a partir de student-por.csv (n = 649)."
  )

# 5.3 Decomposição da variabilidade (divisor n e n_j) e grau de associação R^2
var_total <- var_desc(dados$G3)

g3_gp <- dados$G3[dados$school == "GP"]
g3_ms <- dados$G3[dados$school == "MS"]

n_gp   <- length(g3_gp)
n_ms   <- length(g3_ms)
var_gp <- var_desc(g3_gp)
var_ms <- var_desc(g3_ms)

var_media_grupos <- (n_gp * var_gp + n_ms * var_ms) / (n_gp + n_ms)
R2_escola <- 1 - (var_media_grupos / var_total)

tab_r2 <- data.frame(
  Componente = c(
    "Variância descritiva global — $\\text{Var}(G3)$ ($n = 649$)",
    "Variância descritiva na escola GP — $\\text{Var}_{GP}(G3)$ ($n_{GP} = 423$)",
    "Variância descritiva na escola MS — $\\text{Var}_{MS}(G3)$ ($n_{MS} = 226$)",
    "Variância média ponderada intragrupos — $\\overline{\\text{Var}}(G3)$",
    "Grau de associação ($R^2$) — proporção",
    "Grau de associação ($R^2$) — porcentagem"
  ),
  Valor = c(
    sprintf("%.4f pontos²", var_total),
    sprintf("%.4f pontos²", var_gp),
    sprintf("%.4f pontos²", var_ms),
    sprintf("%.4f pontos²", var_media_grupos),
    sprintf("%.4f", R2_escola),
    sprintf("%.2f%%", R2_escola * 100)
  )
)

# ------------------------------------------------------------------------------
# 6. Exploração Multivariada (age, absences, G1, G2, G3)
# ------------------------------------------------------------------------------

# 6.1 Comparação das escalas originais
vars_multi <- c("age", "absences", "G1", "G2", "G3")
X <- dados[, vars_multi]

tab_escalas <- data.frame(
  Variavel  = vars_multi,
  Unidade   = c("Anos completos", "Número de faltas", "Pontos (0–20)", "Pontos (0–20)", "Pontos (0–20)"),
  Minimo    = sapply(X, min),
  Maximo    = sapply(X, max),
  Amplitude = sapply(X, function(v) max(v) - min(v)),
  Media     = sapply(X, mean),
  DP        = sapply(X, sd),
  Variancia = sapply(X, var),
  row.names = NULL
)

# 6.2 Padronização por escore-z
Z <- apply(X, 2, function(v) (v - mean(v)) / sd(v))

tab_pad <- data.frame(
  Variavel = colnames(Z),
  Media_exata = formatC(colMeans(Z), format = "e", digits = 2),
  Media_arred = round(colMeans(Z), 6),
  DP_z        = round(apply(Z, 2, sd), 6),
  Min_z       = round(apply(Z, 2, min), 2),
  Max_z       = round(apply(Z, 2, max), 2),
  row.names = NULL
)

# 6.3 Matriz de correlações lineares de Pearson
R_mat <- cor(X, method = "pearson")

df_cor <- as.data.frame(round(R_mat, 4))
df_cor <- cbind(Variável = rownames(df_cor), df_cor)
rownames(df_cor) <- NULL

# 6.4 Representações multivariadas
# 6.4.1 Mapa de calor das correlações
df_heat <- as.data.frame(as.table(R_mat))
colnames(df_heat) <- c("Var1", "Var2", "Correlacao")
df_heat$Var1 <- factor(df_heat$Var1, levels = vars_multi)
df_heat$Var2 <- factor(df_heat$Var2, levels = rev(vars_multi))

p_heatmap_cor <- ggplot(df_heat, aes(x = Var1, y = Var2, fill = Correlacao)) +
  geom_tile(color = cor_fundo, linewidth = 0.9) +
  geom_text(
    aes(label = sprintf("%.2f", Correlacao),
        color = ifelse(abs(Correlacao) > 0.50, "claro", "escuro")),
    fontface = "bold",
    size = 4.2,
    show.legend = FALSE
  ) +
  scale_color_manual(values = c("claro" = "#FEFAE0", "escuro" = cor_primaria)) +
  scale_fill_gradient2(
    low = cor_secundaria,
    mid = "#FEFAE0",
    high = cor_primaria,
    midpoint = 0,
    limits = c(-1, 1),
    name = "Correlação (r)"
  ) +
  coord_fixed() +
  labs(
    title = "Mapa de Calor das Correlações Lineares",
    subtitle = "Correlações entre idade, faltas e notas (G1, G2 e G3)",
    x = NULL,
    y = NULL,
    caption = "Fonte: Elaboração própria a partir de student-por.csv (n = 649)."
  ) +
  theme(
    panel.grid = element_blank(),
    legend.position = "right"
  )

# 6.4.2 Matriz de diagramas de dispersão (R base)
plot_pairs_multi <- function() {
  op <- par(no.readonly = TRUE)
  on.exit(par(op), add = TRUE)
  par(bg = cor_fundo, col.axis = "#214F3D", col.lab = cor_primaria, col.main = cor_primaria, fg = "#3E6254")

  painel_hist <- function(x, ...) {
    usr <- par("usr")
    on.exit(par(usr = usr))
    par(usr = c(usr[1:2], 0, 1.58))
    h <- hist(x, plot = FALSE, breaks = 12)
    breaks <- h$breaks
    nB <- length(breaks)
    y <- h$counts / max(h$counts)
    rect(breaks[-nB], 0, breaks[-1], y, col = "#8CA67E", border = cor_fundo)
  }

  painel_cor <- function(x, y, ...) {
    usr <- par("usr")
    on.exit(par(usr = usr))
    par(usr = c(0, 1, 0, 1))
    r <- cor(x, y)
    txt <- sprintf("r = %.2f", r)
    cor_txt <- if (r >= 0.5) cor_primaria else if (r <= -0.1) cor_secundaria else cor_cinza
    cex_val <- 1.15 + 0.7 * abs(r)
    text(0.5, 0.5, txt, cex = cex_val, col = cor_txt, font = 2)
  }

  painel_disp <- function(x, y, ...) {
    points(x, y, pch = 16, cex = 0.65, col = adjustcolor(cor_primaria, alpha.f = 0.35))
  }

  pairs(
    X,
    labels = c("Idade\n(age)", "Faltas\n(absences)", "Nota 1º per.\n(G1)", "Nota 2º per.\n(G2)", "Nota final\n(G3)"),
    lower.panel = painel_disp,
    upper.panel = painel_cor,
    diag.panel  = painel_hist,
    main = "Matriz de Diagramas de Dispersão — Variáveis Quantitativas (n = 649)",
    col.main = cor_primaria,
    gap = 0.6,
    cex.labels = 1.05,
    font.labels = 2
  )
}

# 6.4.3 Gráfico de coordenadas paralelas (escores-z)
df_z_long <- as.data.frame(Z) %>%
  mutate(
    ID = row_number(),
    Faixa_G3 = case_when(
      dados$G3 < 10  ~ "Baixo (G3 < 10)",
      dados$G3 <= 13 ~ "Intermediário (10 a 13)",
      TRUE           ~ "Alto (14 a 19)"
    ),
    Faixa_G3 = factor(Faixa_G3, levels = c("Baixo (G3 < 10)", "Intermediário (10 a 13)", "Alto (14 a 19)"))
  ) %>%
  pivot_longer(cols = all_of(vars_multi), names_to = "Variavel", values_to = "Valor_z") %>%
  mutate(Variavel = factor(Variavel, levels = vars_multi))

df_z_medias <- df_z_long %>%
  group_by(Faixa_G3, Variavel) %>%
  summarise(Media_z = mean(Valor_z), .groups = "drop")

p_coord_paralelas <- ggplot() +
  geom_hline(yintercept = 0, linetype = "dotted", color = "#7E9474") +
  geom_line(
    data = df_z_long,
    aes(x = Variavel, y = Valor_z, group = ID, color = Faixa_G3),
    alpha = 0.10,
    linewidth = 0.45
  ) +
  geom_line(
    data = df_z_medias,
    aes(x = Variavel, y = Media_z, group = Faixa_G3, color = Faixa_G3),
    linewidth = 1.5
  ) +
  geom_point(
    data = df_z_medias,
    aes(x = Variavel, y = Media_z, color = Faixa_G3),
    size = 3.2
  ) +
  scale_color_manual(values = c(
    "Baixo (G3 < 10)"         = cor_secundaria,
    "Intermediário (10 a 13)" = "#B07D19",
    "Alto (14 a 19)"          = cor_primaria
  )) +
  labs(
    title = "Coordenadas Paralelas das Variáveis Padronizadas (Escores-z)",
    subtitle = "Linhas finas: perfis dos 649 estudantes | Linhas espessas: perfis médios por faixa de nota final (G3)",
    x = "Variável (escala padronizada)",
    y = "Escore padronizado (z)",
    color = "Faixa de desempenho (G3):",
    caption = "Fonte: Elaboração própria a partir de student-por.csv (n = 649)."
  )

# 6.5 Distâncias euclidianas no espaço padronizado Z
D_mat <- as.matrix(dist(Z, method = "euclidean"))

dist_centroide <- sqrt(rowSums(Z^2))
id_ref <- which.min(dist_centroide)

dists_ref <- D_mat[id_ref, ]
dists_ref[id_ref] <- NA

ids_proximas  <- order(dists_ref, na.last = NA)[1:3]
ids_distantes <- order(dists_ref, decreasing = TRUE, na.last = NA)[1:3]

ids_sel <- c(id_ref, ids_proximas, ids_distantes)
grupos_sel <- c(
  "Referência (perfil típico)",
  rep("Mais próximas", 3),
  rep("Mais distantes", 3)
)

tab_dist <- dados[ids_sel, c("school", "sex", vars_multi)] %>%
  mutate(
    ID = ids_sel,
    Grupo = grupos_sel,
    Distancia = c(0, dists_ref[ids_proximas], dists_ref[ids_distantes])
  ) %>%
  select(Grupo, ID, school, sex, age, absences, G1, G2, G3, Distancia)

df_perfis_sel <- as.data.frame(Z[ids_sel, ]) %>%
  mutate(
    ID_label = paste0("Obs. #", ids_sel),
    Grupo = factor(grupos_sel, levels = c("Referência (perfil típico)", "Mais próximas", "Mais distantes"))
  ) %>%
  pivot_longer(cols = all_of(vars_multi), names_to = "Variavel", values_to = "Valor_z") %>%
  mutate(Variavel = factor(Variavel, levels = vars_multi))

p_perfis_dist <- ggplot(df_perfis_sel, aes(x = Variavel, y = Valor_z, group = ID_label, color = Grupo, linetype = Grupo)) +
  geom_hline(yintercept = 0, linetype = "dotted", color = "#7E9474") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.6) +
  scale_color_manual(values = c(
    "Referência (perfil típico)" = cor_primaria,
    "Mais próximas"              = cor_rural,
    "Mais distantes"             = cor_secundaria
  )) +
  scale_linetype_manual(values = c(
    "Referência (perfil típico)" = "solid",
    "Mais próximas"              = "solid",
    "Mais distantes"             = "dashed"
  )) +
  labs(
    title = "Perfis Multivariados Padronizados: Proximidade vs. Afastamento da Obs. #554",
    subtitle = "Vizinhas quase se sobrepõem à referência; distantes afastam-se em faltas ou notas nulas",
    x = "Variável padronizada",
    y = "Escore padronizado (z)",
    color = "Relação com Obs. #554:",
    linetype = "Relação com Obs. #554:",
    caption = "Fonte: Elaboração própria a partir de student-por.csv (distância euclidiana calculada sobre escores-z)."
  )

# ------------------------------------------------------------------------------
# 7. Metadados de reprodutibilidade e validação em execução direta (Rscript)
# ------------------------------------------------------------------------------
versao_r <- R.version.string
pacotes_info <- paste(
  sapply(
    c("dplyr", "tidyr", "ggplot2", "scales", "knitr"),
    function(p) paste0(p, " (", as.character(packageVersion(p)), ")")
  ),
  collapse = ", "
)

if (sys.nframe() == 0) {
  cat("======================================================================\n")
  cat("VERIFICAÇÃO DE REPRODUTIBILIDADE — scripts_analise.R\n")
  cat("======================================================================\n")
  cat("Versão do R:", versao_r, "\n")
  cat("Pacotes carregados:", pacotes_info, "\n\n")

  cat("[Seção 1] Dimensões:", n_obs, "observações x", n_vars, "variáveis",
      sprintf("(%d numéricas, %d categóricas)\n", n_num, n_chr))
  cat("[Seção 1] Auditoria: NA =", total_na, "| Vazias =", total_vazias,
      "| Fora faixa =", total_fora_faixa, "| Dup. exatas =", dup_exatas,
      "| Dup. perfil =", dup_perfil, "| G3=0 & abs=0 =", n_g3_zero_abs,
      "| G1=0 =", n_g1_zero, "\n")

  cat(sprintf("[Seção 2] G3: Média=%.2f | Md=%.2f | Q1=%.2f | Q3=%.2f | s=%.2f | AIQ=%.2f | CV=%.2f%% | Assim.=%.2f | Outliers inf=%d, sup=%d\n",
              media_g3, md_g3, q1_g3, q3_g3, sd_g3, aiq_g3, cv_g3, asym_g3, n_out_inf, n_out_sup))

  cat(sprintf("[Seção 3] school x address: GP Urbana=%.2f%% | MS Urbana=%.2f%% | Q2=%.4f | V=%.4f | C=%.4f | C_corr=%.4f\n",
              prop_linha[1, 1], prop_linha[2, 1], Q2, V_cramer, C_pearson, C_corrigido))

  cat(sprintf("[Seção 4] G1 x G3: Cov=%.4f | r_P=%.4f | r_S=%.4f | Sem zeros (n=%d): r_P=%.4f, r_S=%.4f\n",
              cov_g1_g3, r_pearson, r_spearman, nrow(sub_pos), r_p_pos, r_s_pos))

  cat(sprintf("[Seção 5] school x G3: GP Média=%.2f (s=%.2f) | MS Média=%.2f (s=%.2f) | Var_tot=%.4f | Var_GP=%.4f | Var_MS=%.4f | Var_med=%.4f | R2=%.4f (%.2f%%)\n",
              tab_esc$xbar[1], tab_esc$s[1], tab_esc$xbar[2], tab_esc$s[2],
              var_total, var_gp, var_ms, var_media_grupos, R2_escola, R2_escola * 100))

  cat(sprintf("[Seção 6] Padronização max(|z_bar|)=%.2e | max(|sd(z)-1|)=%.2e\n",
              max(abs(colMeans(Z))), max(abs(apply(Z, 2, sd) - 1))))
  cat(sprintf("[Seção 6] Correlações: r(G2,G3)=%.4f | r(G1,G2)=%.4f | r(G1,G3)=%.4f | r(age,G1)=%.4f | r(absences,G3)=%.4f\n",
              R_mat["G2", "G3"], R_mat["G1", "G2"], R_mat["G1", "G3"], R_mat["age", "G1"], R_mat["absences", "G3"]))
  cat(sprintf("[Seção 6] Referência: #%d (dist centroide=%.4f) | Próximas: %s | Distantes: %s\n",
              id_ref, dist_centroide[id_ref],
              paste(sprintf("#%d (%.4f)", ids_proximas, dists_ref[ids_proximas]), collapse = ", "),
              paste(sprintf("#%d (%.4f)", ids_distantes, dists_ref[ids_distantes]), collapse = ", ")))

  # Renderiza todos os 10 gráficos em dispositivo gráfico temporário para validar execução sem erros
  pdf_tmp <- tempfile(fileext = ".pdf")
  on.exit(unlink(pdf_tmp), add = TRUE)
  grDevices::pdf(file = pdf_tmp, width = 8.5, height = 5.5)
  print(p_hist_g3)
  print(p_box_g3)
  print(p_barras_prop)
  print(p_disp_g1_g3)
  print(p_box_escola)
  print(p_hist_escola)
  print(p_heatmap_cor)
  plot_pairs_multi()
  print(p_coord_paralelas)
  print(p_perfis_dist)
  grDevices::dev.off()

  cat("\nTodos os 10 gráficos renderizados com sucesso em dispositivo de teste.\n")
  cat("Todas as 16 tabelas e estatísticas descritivas computadas sem erros.\n")
}
