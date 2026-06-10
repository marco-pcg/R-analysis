dados_reais <- read.csv("Sleep_health_and_lifestyle_dataset.csv", stringsAsFactors = FALSE)
coluna_populacao <- dados_reais$Sleep.Duration

set.seed(7)
linhas_amostradas <- sample(1:nrow(dados_reais), size = 25)
dados_amostra <- coluna_populacao[linhas_amostradas]

maior_valor <- max(dados_amostra)

chance_na_amostra <- sum(dados_amostra >= maior_valor) / length(dados_amostra)

media_amostra <- mean(dados_amostra)
sd_amostra    <- sd(dados_amostra)
chance_teorica_normal <- pnorm(maior_valor, mean = media_amostra, sd = sd_amostra, lower.tail = FALSE)

chance_real_populacao <- sum(coluna_populacao >= maior_valor) / length(coluna_populacao)


cat("=========================================================\n")
cat("  ANÁLISE DE PROBABILIDADE DA MAIOR DURAÇÃO DE SONO      \n")
cat("=========================================================\n")
cat(paste("Maior valor encontrado na amostra:", maior_valor, "horas\n\n"))

cat(paste("1. Chance empírica dentro da amostra (n=25):\n", 
          round(chance_na_amostra * 100, 2), "%\n\n"))

cat(paste("2. Chance teórica (Aproximação pela Distribuição Normal):\n", 
          round(chance_teorica_normal * 100, 2), "%\n\n"))

cat(paste("3. Chance real na população total do CSV (n=", length(coluna_populacao), "):\n", 
          round(chance_real_populacao * 100, 2), "%\n"))
cat("=========================================================\n")