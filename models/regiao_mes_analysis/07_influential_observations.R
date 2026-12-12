# 8. IDENTIFICACAO DE OBSERVACOES ATIPICAS E INFLUENTES

# Limites heuristicos; sinalizacao nao implica erro. 8 outliers e 24 prioritarias.

# 8.1. Medidas de diagnostico

modelo_influencia <- modelo_parcimonioso

n <- nobs(modelo_influencia)

p <- modelo_influencia$rank

indices_modelo <- match(rownames(model.frame(modelo_influencia)), rownames(treino))

stopifnot(!anyNA(indices_modelo))

dados_influencia <- treino[indices_modelo,
  c("id", "regiao", "ano_num", "mes_num", "tempo_num", "Y")]

dados_influencia$linha_modelo <- rownames(model.frame(modelo_influencia))

dados_influencia$Ajustado <- fitted(modelo_influencia)

dados_influencia$Residuo <- residuals(modelo_influencia)

dados_influencia$Residuo_pad <- rstandard(modelo_influencia)

dados_influencia$Residuo_student <- rstudent(modelo_influencia)

dados_influencia$Leverage <- hatvalues(modelo_influencia)

dados_influencia$Cook <- cooks.distance(modelo_influencia)

dados_influencia$DFFITS <- dffits(modelo_influencia)

# 8.2. Limites de referencia (heuristicos)

limite_residuo <- 3

limite_leverage <- 2 * p / n

limite_cook <- 4 / n

limite_dffits <- 2 * sqrt(p / n)

print(c(N = n, Coeficientes = p, Residuo = limite_residuo,
        Leverage = limite_leverage, Cook = limite_cook, DFFITS = limite_dffits))

dados_influencia$Outlier <- abs(dados_influencia$Residuo_pad) >= limite_residuo

dados_influencia$Leverage_alto <- dados_influencia$Leverage > limite_leverage

dados_influencia$Cook_alto <- dados_influencia$Cook > limite_cook

dados_influencia$DFFITS_alto <- abs(dados_influencia$DFFITS) > limite_dffits

outliers_modelo <- subset(dados_influencia, Outlier)

observacoes_leverage <- subset(dados_influencia, Leverage_alto)

observacoes_cook <- subset(dados_influencia, Cook_alto)

observacoes_dffits <- subset(dados_influencia, DFFITS_alto)

print(outliers_modelo)

print(table(outliers_modelo$regiao))

print(table(outliers_modelo$ano_num))

print(subset(dados_influencia, Cook > 1))

# 8.3. Representacao grafica

par(mfrow = c(3, 1))

plot(dados_influencia$Residuo_pad, type = "h", main = "Residuos padronizados",
     xlab = "Observacao", ylab = "Residuo padronizado")

abline(h = c(-3, 0, 3), col = c("red", "grey", "red"), lty = 2)

plot(dados_influencia$Leverage, type = "h", main = "Leverage",
     xlab = "Observacao", ylab = "Leverage")

abline(h = limite_leverage, col = "red", lty = 2)

plot(dados_influencia$Cook, type = "h", main = "Distancia de Cook (IDs dos 3 maiores)",
     xlab = "Observacao", ylab = "Cook", ylim = c(0, 1.15 * max(dados_influencia$Cook)))

abline(h = limite_cook, col = "red", lty = 2)

top3 <- order(dados_influencia$Cook, decreasing = TRUE)[1:3]

text(top3, dados_influencia$Cook[top3], labels = dados_influencia$id[top3], pos = 4, cex = 0.8, xpd = TRUE)

par(mfrow = c(1, 1))

# 8.4. Analise integrada

criterios <- c("Outlier", "Leverage_alto", "Cook_alto", "DFFITS_alto")

dados_influencia$N_criterios <- rowSums(dados_influencia[, criterios])

resumo_influencia <- data.frame(Criterio = criterios,
  N = colSums(dados_influencia[, criterios]))

resumo_influencia$Percentagem <- 100 * resumo_influencia$N / n

observacoes_sinalizadas <- subset(dados_influencia, N_criterios >= 1)

observacoes_sinalizadas <- observacoes_sinalizadas[
  order(-observacoes_sinalizadas$N_criterios, -observacoes_sinalizadas$Cook), ]

print(resumo_influencia)

print(table(dados_influencia$N_criterios))

print(table(observacoes_sinalizadas$regiao))

print(table(observacoes_sinalizadas$ano_num))

# 8.5. Observacoes prioritarias

observacoes_prioritarias <- subset(dados_influencia, Outlier | (Cook_alto & DFFITS_alto))

observacoes_prioritarias <- observacoes_prioritarias[
  order(-observacoes_prioritarias$Cook), ]

top_cook <- head(dados_influencia[order(-dados_influencia$Cook), ], 10)

print(top_cook)

print(nrow(observacoes_prioritarias))

print(observacoes_prioritarias)
