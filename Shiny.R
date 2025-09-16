# --------------------------------------
# ANÁLISE DE INTERVALOS DE CONFIANÇA
# Arquivo: /Users/mac/Downloads/dados_fones.csv
# --------------------------------------

# 1. Instalar e carregar pacotes necessários
if (!require(DescTools)) install.packages("DescTools")
if (!require(ggplot2)) install.packages("ggplot2") # Para gráficos

library(DescTools)
library(ggplot2)

# 2. Carregar os dados
caminho <- "/Users/mac/Downloads/dados_fones.csv"
dados <- read.csv(caminho)

# 3. Inspecionar a estrutura dos dados
cat("--- ESTRUTURA DOS DADOS ---\n")
str(dados)

cat("\n--- PRIMEIRAS LINHAS ---\n")
head(dados)

cat("\n--- RESUMO GERAL ---\n")
summary(dados)

# 4. Separar os dados por modelo
modelo_A <- subset(dados, modelo == "A")$tempo
modelo_B <- subset(dados, modelo == "B")$tempo

# 5. Estatísticas Descritivas por Grupo
cat("\n--- ESTATÍSTICAS - MODELO A ---\n")
cat("Média:", mean(modelo_A), "\n")
cat("Desvio Padrão:", sd(modelo_A), "\n")
cat("Variância:", var(modelo_A), "\n")
cat("n:", length(modelo_A), "\n")

cat("\n--- ESTATÍSTICAS - MODELO B ---\n")
cat("Média:", mean(modelo_B), "\n")
cat("Desvio Padrão:", sd(modelo_B), "\n")
cat("Variância:", var(modelo_B), "\n")
cat("n:", length(modelo_B), "\n")

# 6. Visualização - Boxplot
ggplot(dados, aes(x = modelo, y = tempo, fill = modelo)) +
  geom_boxplot() +
  labs(title = "Distribuição do Tempo de Resposta por Modelo",
       x = "Modelo",
       y = "Tempo (segundos)") +
  theme_minimal()

# 7. INTERVALOS DE CONFIANÇA

# 7.1 IC para MÉDIA de cada modelo
cat("\n--- IC da MÉDIA (95%) - MODELO A ---\n")
ic_A_95 <- MeanCI(modelo_A, conf.level = 0.95)
print(ic_A_95)

cat("\n--- IC da MÉDIA (95%) - MODELO B ---\n")
ic_B_95 <- MeanCI(modelo_B, conf.level = 0.95)
print(ic_B_95)

# 7.2 Margem de Erro e Amplitude para Modelo A em diferentes níveis
cat("\n--- MARGEM DE ERRO E AMPLITUDE - MODELO A ---\n")
niveis_confianca <- c(0.90, 0.95, 0.99)

for (conf in niveis_confianca) {
  ic <- MeanCI(modelo_A, conf.level = conf)
  margem_erro <- (ic["upr.ci"] - ic["lwr.ci"]) / 2
  amplitude <- ic["upr.ci"] - ic["lwr.ci"]
  
  cat(sprintf("IC %.0f%%: Margem de Erro = %.4f s | Amplitude = %.4f s\n", 
              conf*100, margem_erro, amplitude))
}

# 7.3 IC para DIFERENÇA DE MÉDIAS
cat("\n--- IC para DIFERENÇA DE MÉDIAS (A - B) ---\n")
cat("Diferença observada:", mean(modelo_A) - mean(modelo_B), "\n\n")

ic_diff_90 <- MeanDiffCI(modelo_A, modelo_B, conf.level = 0.90)
ic_diff_95 <- MeanDiffCI(modelo_A, modelo_B, conf.level = 0.95)
ic_diff_99 <- MeanDiffCI(modelo_A, modelo_B, conf.level = 0.99)

print("IC 90%:")
print(ic_diff_90)
print("IC 95%:")
print(ic_diff_95)
print("IC 99%:")
print(ic_diff_99)

# 7.4 IC para VARIÂNCIA
cat("\n--- IC para VARIÂNCIA (95%) - MODELO A ---\n")
print(VarCI(modelo_A, conf.level = 0.95))

cat("\n--- IC para VARIÂNCIA (95%) - MODELO B ---\n")
print(VarCI(modelo_B, conf.level = 0.95))

# 7.5 IC para RAZÃO DE VARIÂNCIAS (A/B)
cat("\n--- IC para RAZÃO DE VARIÂNCIAS (A/B) ---\n")
print("IC 90%:")
print(VarTest(modelo_A, modelo_B, conf.level = 0.90)$conf.int)
print("IC 95%:")
print(VarTest(modelo_A, modelo_B, conf.level = 0.95)$conf.int)
print("IC 99%:")
print(VarTest(modelo_A, modelo_B, conf.level = 0.99)$conf.int)

# 8. PLANEJAMENTO AMOSTRAL
# Para margem de erro de 0.01s na estimativa da média do Modelo A
cat("\n--- PLANEJAMENTO AMOSTRAL ---\n")
margem_desejada <- 0.01
desvio_A <- sd(modelo_A)

n_90 <- (qnorm(0.95) * desvio_A / margem_desejada)^2
n_95 <- (qnorm(0.975) * desvio_A / margem_desejada)^2
n_99 <- (qnorm(0.995) * desvio_A / margem_desejada)^2

cat(sprintf("Para margem de erro de 0.01s no Modelo A:\n"))
cat(sprintf("• 90%% de confiança: %.0f observações\n", ceiling(n_90)))
cat(sprintf("• 95%% de confiança: %.0f observações\n", ceiling(n_95)))
cat(sprintf("• 99%% de confiança: %.0f observações\n", ceiling(n_99)))

# 9. INTERPRETAÇÃO E CONCLUSÃO
cat("\n=== CONCLUSÃO ===\n")
cat("1. DESEMPENHO (Rapidez):\n")
cat("   - Modelo A:", round(mean(modelo_A), 4), "s\n")
cat("   - Modelo B:", round(mean(modelo_B), 4), "s\n")
cat("   - Diferença:", round(mean(modelo_A) - mean(modelo_B), 4), "s\n")
cat("   - O Modelo B é mais rápido em média\n\n")

cat("2. CONSISTÊNCIA (Previsibilidade):\n")
cat("   - Variância Modelo A:", round(var(modelo_A), 6), "\n")
cat("   - Variância Modelo B:", round(var(modelo_B), 6), "\n")
cat("   - Razão A/B:", round(var(modelo_A)/var(modelo_B), 2), "\n")
cat("   - O Modelo A é mais consistente (menor variância)\n\n")

cat("3. RECOMENDAÇÃO:\n")
cat("   - Prioridade em RAPIDEZ: Modelo B\n")
cat("   - Prioridade em CONSISTÊNCIA: Modelo A\n")
cat("   - Próximo passo: Coletar mais dados do Modelo B para reduzir incertezas\n")
