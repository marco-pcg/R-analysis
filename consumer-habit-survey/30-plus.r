# ==========================================
# 1. CARREGAR PACOTES
# ==========================================
library(ggplot2)

# ==========================================
# 2. CARREGAR O ARQUIVO CSV
# ==========================================
# Certifique-se de que o arquivo está no seu diretório de trabalho
dados_reais <- read.csv("Sleep_health_and_lifestyle_dataset.csv", stringsAsFactors = FALSE)

# Definir a coluna que será analisada (Duração do Sono)
coluna_alvo <- dados_reais$Sleep.Duration 

# ==========================================
# CENÁRIO A: AMOSTRA PEQUENA (n = 25)
# ==========================================
set.seed(7) # Garante a reprodutibilidade da amostra
linhas_amostradas <- sample(1:nrow(dados_reais), size = 25)
dados_amostra <- coluna_alvo[linhas_amostradas]

n_amostra <- length(dados_amostra)
x_bar_amostra <- mean(dados_amostra)
s_amostra <- sd(dados_amostra)
se_amostra <- s_amostra / sqrt(n_amostra) 

calc_bounds_amostra <- function(conf_level) {
  alpha <- 1 - conf_level
  t_crit <- qt(1 - alpha/2, df = n_amostra - 1)
  margin_error <- t_crit * se_amostra
  return(c(lower = x_bar_amostra - margin_error, upper = x_bar_amostra + margin_error))
}

ci_90_am <- calc_bounds_amostra(0.90)
ci_95_am <- calc_bounds_amostra(0.95)
ci_99_am <- calc_bounds_amostra(0.99)

df_amostra <- data.frame(
  Confidence = c("90%", "95%", "99%"),
  Mean = rep(x_bar_amostra, 3),
  Lower = c(ci_90_am[1], ci_95_am[1], ci_99_am[1]),
  Upper = c(ci_90_am[2], ci_95_am[2], ci_99_am[2]),
  Cenario = "Amostra Pequena (n = 25)"
)

# ==========================================
# CENÁRIO B: BASE COMPLETA (Grande Amostra)
# ==========================================
dados_populacao <- coluna_alvo

n_pop <- length(dados_populacao)
x_bar_pop <- mean(dados_populacao)
s_pop <- sd(dados_populacao)
se_pop <- s_pop / sqrt(n_pop) 

calc_bounds_pop <- function(conf_level) {
  alpha <- 1 - conf_level
  t_crit <- qt(1 - alpha/2, df = n_pop - 1) 
  margin_error <- t_crit * se_pop
  return(c(lower = x_bar_pop - margin_error, upper = x_bar_pop + margin_error))
}

ci_90_pop <- calc_bounds_pop(0.90)
ci_95_pop <- calc_bounds_pop(0.95)
ci_99_pop <- calc_bounds_pop(0.99)

df_populacao <- data.frame(
  Confidence = c("90%", "95%", "99%"),
  Mean = rep(x_bar_pop, 3),
  Lower = c(ci_90_pop[1], ci_95_pop[1], ci_99_pop[1]),
  Upper = c(ci_90_pop[2], ci_95_pop[2], ci_99_pop[2]),
  Cenario = paste("Base Completa (n =", n_pop, ")")
)

# ==========================================
# 3. JUNTAR OS DADOS E IMPRIMIR COMPARAÇÃO
# ==========================================
df_comparativo <- rbind(df_amostra, df_populacao)

cat("=========================================\n")
cat("      RESULTADOS DOS DOIS CENÁRIOS       \n")
cat("=========================================\n")
cat(paste("AMOSTRA (n=25): Média =", round(x_bar_amostra, 3), "| Erro Padrão =", round(se_amostra, 4), "\n"))
cat(paste("TOTAL   (n=", n_pop, "): Média =", round(x_bar_pop, 3), "| Erro Padrão =", round(se_pop, 4), "\n\n"))

# ==========================================
# 4. PLOTAR GRÁFICO COMPARATIVO LADO A LADO
# ==========================================
# CORREÇÃO AQUI: Criando e nomeando o vetor de cores antes do ggplot para evitar o erro de sintaxe
cores_grafico <- c("firebrick", "dodgerblue4")
names(cores_grafico) <- c("Amostra Pequena (n = 25)", paste("Base Completa (n =", n_pop, ")"))

ggplot(df_comparativo, aes(x = Confidence, y = Mean, color = Cenario)) +
  geom_point(position = position_dodge(0.5), size = 4) +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), position = position_dodge(0.5), width = 0.2, size = 1.2) +
  labs(title = "Efeito do Tamanho Amostral na Precisão da Estimativa",
       subtitle = "Comparação dos Intervalos de Confiança (Duração do Sono)",
       x = "Nível de Confiança Desejado",
       y = "Média de Horas de Sono Estimada (Com Margem de Erro)",
       color = "Tamanho do Grupo") +
  scale_color_manual(values = cores_grafico) + 
  theme_minimal() +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 14))