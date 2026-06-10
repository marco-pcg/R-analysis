# 1. Instalar e carregar pacotes necessários
# install.packages("ggplot2") # Execute se ainda não tiver instalado
library(ggplot2)

# ==========================================
# 2. CARREGAR OS DADOS REAIS (CSV)
# ==========================================
# Substitua "Sleep_health_and_lifestyle_dataset.csv" pelo nome real do arquivo baixado
dados_reais <- read.csv("Sleep_health_and_lifestyle_dataset.csv", stringsAsFactors = FALSE)

# Vamos olhar o nome exato das colunas para não errar
print(colnames(dados_reais))

# ==========================================
# 3. EXTRAIR A AMOSTRA (Até 30 elementos)
# ==========================================
set.seed(7) # Garante que a amostragem aleatória seja a mesma toda vez que rodar

# Seleciona aleatoriamente 25 linhas do seu arquivo CSV real
linhas_amostradas <- sample(1:nrow(dados_reais), size = 25)
amostra_trabalho  <- dados_reais[linhas_amostradas, ]

# IMPORTANTE: Substitua 'Sleep.Duration' pelo nome exato da coluna quantitativa do seu CSV
survey_sleep_hours <- amostra_trabalho$Sleep.Duration

# ==========================================
# 4. CÁLCULO DOS INTERVALOS DE CONFIANÇA (Seu código original)
# ==========================================
n <- length(survey_sleep_hours)
x_bar <- mean(survey_sleep_hours)
s <- sd(survey_sleep_hours)
se <- s / sqrt(n)

calc_bounds <- function(conf_level) {
    alpha <- 1 - conf_level
    t_crit <- qt(1 - alpha/2, df = n - 1) # t de Student para pequenas amostras
    margin_error <- t_crit * se
    return(c(lower = x_bar - margin_error, upper = x_bar + margin_error))
}

ci_90 <- calc_bounds(0.90)
ci_95 <- calc_bounds(0.95)
ci_99 <- calc_bounds(0.99)

# Criando o dataframe para o gráfico
ci_df <- data.frame(
  Confidence = c("90%", "95%", "99%"),
  Mean = rep(x_bar, 3),
  Lower = c(ci_90[1], ci_95[1], ci_99[1]),
  Upper = c(ci_90[2], ci_95[2], ci_99[2])
)

# ==========================================
# 5. GRÁFICO VISUAL (Seu código original atualizado)
# ==========================================
ggplot(ci_df, aes(x = Confidence, y = Mean)) +
  geom_point(size = 4, color = "darkblue") +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.2, size = 1.2, color = "darkred") +
  geom_hline(yintercept = x_bar, linetype = "dotted", color = "grey40") +
  labs(title = "Largura do Intervalo de Confiança vs. Nível de Certeza",
       subtitle = paste("Dados Reais (Kaggle) | Média Amostral =", round(x_bar, 2), "(n =", n, ")"),
       x = "Nível de Confiança Alvo",
       y = "Estimativa da Média Populacional (Com Margens)") +
  theme_minimal()