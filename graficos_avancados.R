# ===============================================
# GRÁFICOS AVANÇADOS PARA ANÁLISE DE MICROPROCESSADORES
# Autor: Diogo Rego 20240045381
# ===============================================

# Carregamento das bibliotecas
library(ggplot2)
library(plotly)
library(ggridges)
library(viridis)
library(gridExtra)
library(ggpubr)
library(corrplot)
library(VennDiagram)
library(ggforce)
library(ggdist)
library(tidyverse)
library(patchwork)

# Leitura dos dados
dados <- read.csv("dados_fones.csv")

# ===============================================
# 1. GRÁFICO DE VIOLINO COM PONTOS E ESTATÍSTICAS
# ===============================================

grafico_violino <- ggplot(dados, aes(x = modelo, y = tempo, fill = modelo)) +
  geom_violin(alpha = 0.7, trim = FALSE) +
  geom_boxplot(width = 0.1, fill = "white", alpha = 0.8) +
  geom_jitter(width = 0.05, alpha = 0.6, size = 1.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "red") +
  scale_fill_viridis_d(option = "plasma", begin = 0.3, end = 0.8) +
  labs(title = "Distribuição Completa dos Tempos de Resposta",
       subtitle = "Violino + Boxplot + Pontos individuais + Média (losango vermelho)",
       x = "Modelo do Microprocessador",
       y = "Tempo de Resposta (segundos)",
       caption = "Cada ponto representa uma medição individual") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(size = 14, face = "bold"),
        plot.subtitle = element_text(size = 11, color = "gray40"))

# ===============================================
# 2. GRÁFICO DE RIDGE (DENSIDADE EMPILHADA)
# ===============================================

grafico_ridge <- ggplot(dados, aes(x = tempo, y = modelo, fill = modelo)) +
  geom_density_ridges(alpha = 0.8, bandwidth = 0.02) +
  scale_fill_viridis_d(option = "mako", begin = 0.2, end = 0.8) +
  labs(title = "Distribuições de Densidade por Modelo",
       subtitle = "Visualização Ridge para comparação de formas das distribuições",
       x = "Tempo de Resposta (segundos)",
       y = "Modelo") +
  theme_ridges() +
  theme(legend.position = "none")

# ===============================================
# 3. GRÁFICO DE INTERVALOS DE CONFIANÇA INTERATIVO
# ===============================================

# Cálculo dos intervalos de confiança
library(DescTools)

ic_dados <- dados %>%
  group_by(modelo) %>%
  summarise(
    media = mean(tempo),
    ic_inf_95 = MeanCI(tempo, conf.level = 0.95)[2],
    ic_sup_95 = MeanCI(tempo, conf.level = 0.95)[3],
    ic_inf_99 = MeanCI(tempo, conf.level = 0.99)[2],
    ic_sup_99 = MeanCI(tempo, conf.level = 0.99)[3],
    .groups = 'drop'
  )

grafico_ic <- ggplot(ic_dados, aes(x = modelo, y = media, color = modelo)) +
  geom_errorbar(aes(ymin = ic_inf_99, ymax = ic_sup_99), 
                width = 0.1, size = 1.2, alpha = 0.7) +
  geom_errorbar(aes(ymin = ic_inf_95, ymax = ic_sup_95), 
                width = 0.05, size = 1.5) +
  geom_point(size = 4, shape = 21, fill = "white", stroke = 2) +
  scale_color_viridis_d(option = "turbo", begin = 0.2, end = 0.8) +
  labs(title = "Intervalos de Confiança para as Médias",
       subtitle = "Barras grossas: IC 95% | Barras finas: IC 99%",
       x = "Modelo",
       y = "Tempo Médio (segundos)") +
  theme_minimal() +
  theme(legend.position = "none")

# ===============================================
# 4. GRÁFICO DE COMPARAÇÃO DE QUANTIS (Q-Q Plot)
# ===============================================

# Preparação dos dados para Q-Q plot
tempo_A <- dados[dados$modelo == "A", "tempo"]
tempo_B <- dados[dados$modelo == "B", "tempo"]

# Criar quantis para comparação
n_min <- min(length(tempo_A), length(tempo_B))
quantis_A <- quantile(tempo_A, probs = seq(0, 1, length.out = n_min))
quantis_B <- quantile(tempo_B, probs = seq(0, 1, length.out = n_min))

dados_qq <- data.frame(
  Modelo_A = quantis_A,
  Modelo_B = quantis_B
)

grafico_qq <- ggplot(dados_qq, aes(x = Modelo_A, y = Modelo_B)) +
  geom_point(size = 2, alpha = 0.7, color = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, color = "red", linetype = "dashed") +
  geom_abline(intercept = 0, slope = 1, color = "black", linetype = "solid") +
  labs(title = "Q-Q Plot: Comparação de Distribuições",
       subtitle = "Linha preta: distribuições idênticas | Linha vermelha: tendência observada",
       x = "Quantis do Modelo A",
       y = "Quantis do Modelo B") +
  theme_minimal()

# ===============================================
# 5. GRÁFICO DE DENSIDADE 2D E CONTORNOS
# ===============================================

grafico_densidade_2d <- ggplot(dados, aes(x = tempo, fill = modelo)) +
  geom_density(alpha = 0.3) +
  geom_rug(aes(color = modelo), alpha = 0.6) +
  scale_fill_viridis_d(option = "plasma", name = "Modelo") +
  scale_color_viridis_d(option = "plasma", name = "Modelo") +
  labs(title = "Densidade com Distribuição Marginal",
       subtitle = "Linhas na base mostram distribuição individual dos pontos",
       x = "Tempo de Resposta (segundos)",
       y = "Densidade") +
  theme_minimal()

# ===============================================
# 6. GRÁFICO RAINCLOUD (NUVEM DE CHUVA)
# ===============================================

grafico_raincloud <- ggplot(dados, aes(x = modelo, y = tempo, fill = modelo)) +
  ggdist::stat_halfeye(
    adjust = 0.5,
    width = 0.6,
    .width = 0,
    justification = -0.2,
    point_colour = NA
  ) +
  geom_boxplot(
    width = 0.15,
    outlier.shape = NA,
    alpha = 0.5
  ) +
  geom_point(
    size = 1.3,
    alpha = 0.3,
    position = position_jitter(
      seed = 1, width = 0.1
    )
  ) +
  scale_fill_viridis_d(option = "cividis", name = "Modelo") +
  labs(title = "Raincloud Plot: Visualização Completa da Distribuição",
       subtitle = "Densidade + Boxplot + Pontos individuais",
       x = "Modelo",
       y = "Tempo de Resposta (segundos)") +
  theme_minimal() +
  coord_flip()

# ===============================================
# 7. GRÁFICO DE PERFORMANCE RELATIVA
# ===============================================

# Calcular métricas de performance
performance <- dados %>%
  group_by(modelo) %>%
  summarise(
    media = mean(tempo),
    mediana = median(tempo),
    desvio = sd(tempo),
    cv = sd(tempo)/mean(tempo) * 100,  # Coeficiente de variação
    q25 = quantile(tempo, 0.25),
    q75 = quantile(tempo, 0.75),
    .groups = 'drop'
  ) %>%
  pivot_longer(cols = -modelo, names_to = "metrica", values_to = "valor")

grafico_performance <- ggplot(performance, aes(x = metrica, y = valor, fill = modelo)) +
  geom_col(position = "dodge", alpha = 0.8) +
  scale_fill_viridis_d(option = "rocket", begin = 0.2, end = 0.8) +
  facet_wrap(~metrica, scales = "free_y", ncol = 3) +
  labs(title = "Métricas de Performance Comparativas",
       subtitle = "Análise multidimensional dos modelos",
       x = "Métrica",
       y = "Valor",
       fill = "Modelo") +
  theme_minimal() +
  theme(axis.text.x = element_blank(),
        strip.text = element_text(face = "bold"))

# ===============================================
# 8. GRÁFICO INTERATIVO COM PLOTLY
# ===============================================

# Criar gráfico base
p_interativo <- ggplot(dados, aes(x = modelo, y = tempo, color = modelo, text = paste("Tempo:", round(tempo, 3)))) +
  geom_jitter(width = 0.2, alpha = 0.7, size = 2) +
  geom_boxplot(alpha = 0.3, outlier.shape = NA) +
  scale_color_viridis_d(option = "turbo") +
  labs(title = "Gráfico Interativo dos Tempos de Resposta",
       x = "Modelo",
       y = "Tempo (segundos)") +
  theme_minimal()

# Converter para plotly
grafico_plotly <- ggplotly(p_interativo, tooltip = "text")

# ===============================================
# 9. PAINEL COMBINADO (DASHBOARD)
# ===============================================

painel_completo <- (grafico_violino + grafico_ridge) / 
                   (grafico_ic + grafico_qq) /
                   (grafico_densidade_2d + grafico_raincloud)

painel_completo <- painel_completo + 
  plot_annotation(
    title = "Dashboard Completo: Análise de Microprocessadores",
    subtitle = "Múltiplas perspectivas dos dados de performance",
    theme = theme(plot.title = element_text(size = 16, face = "bold"))
  )

# ===============================================
# SALVAR GRÁFICOS
# ===============================================

# Salvar gráficos individuais
ggsave("violino_avancado.png", grafico_violino, width = 10, height = 6, dpi = 300)
ggsave("ridge_plot.png", grafico_ridge, width = 10, height = 6, dpi = 300)
ggsave("intervalos_confianca.png", grafico_ic, width = 8, height = 6, dpi = 300)
ggsave("qq_plot.png", grafico_qq, width = 8, height = 6, dpi = 300)
ggsave("densidade_2d.png", grafico_densidade_2d, width = 10, height = 6, dpi = 300)
ggsave("raincloud.png", grafico_raincloud, width = 10, height = 8, dpi = 300)
ggsave("performance_metricas.png", grafico_performance, width = 12, height = 8, dpi = 300)
ggsave("dashboard_completo.png", painel_completo, width = 16, height = 12, dpi = 300)

# Salvar gráfico interativo
htmlwidgets::saveWidget(grafico_plotly, "grafico_interativo.html")

# ===============================================
# ESTATÍSTICAS COMPLEMENTARES
# ===============================================

cat("=== ANÁLISE ESTATÍSTICA AVANÇADA ===\n")

# Teste de normalidade
shapiro_A <- shapiro.test(dados[dados$modelo == "A", "tempo"])
shapiro_B <- shapiro.test(dados[dados$modelo == "B", "tempo"])

cat("Teste de Normalidade (Shapiro-Wilk):\n")
cat("Modelo A: p-valor =", round(shapiro_A$p.value, 4), "\n")
cat("Modelo B: p-valor =", round(shapiro_B$p.value, 4), "\n\n")

# Teste de homogeneidade de variâncias
var_test <- var.test(dados[dados$modelo == "A", "tempo"], 
                     dados[dados$modelo == "B", "tempo"])
cat("Teste F para igualdade de variâncias:\n")
cat("p-valor =", round(var_test$p.value, 4), "\n")
cat("Razão de variâncias =", round(var_test$estimate, 4), "\n\n")

# Teste t para diferença de médias
t_test <- t.test(dados[dados$modelo == "A", "tempo"], 
                 dados[dados$modelo == "B", "tempo"])
cat("Teste t para diferença de médias:\n")
cat("p-valor =", round(t_test$p.value, 4), "\n")
cat("Diferença estimada =", round(t_test$estimate[1] - t_test$estimate[2], 4), "\n")
cat("IC 95% para diferença:", round(t_test$conf.int, 4), "\n")

print("Todos os gráficos foram salvos com sucesso!")

