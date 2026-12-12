# 9. QUALIDADE DOS DADOS E ANALISE DE SENSIBILIDADE

# Exclusoes apenas experimentais; nao comparar AIC/BIC entre amostras.

# Nenhum erro de calculo confirmado; vizinhos sao descritivos, nao preditores.

library(car)

library(lmtest)

library(ggplot2)

# 9.1. Consistencia matematica e meses vizinhos

nome_numerador <- vars_componentes[1]

nome_denominador <- vars_componentes[2]

stopifnot(all(c(nome_numerador, nome_denominador) %in% names(dados)))

chave_temporal <- function(x) paste(x$regiao, x$tempo_num, sep = "|")

chaves_dados <- chave_temporal(dados)

stopifnot(!anyDuplicated(chaves_dados))

indices_prioritarios <- match(chave_temporal(observacoes_prioritarias), chaves_dados)

stopifnot(!anyNA(indices_prioritarios))

investigacao_qualidade <- dados[indices_prioritarios,
  c("id", "regiao", "ano_num", "mes_num", "tempo_num", "Y", nome_numerador, nome_denominador)]

investigacao_qualidade$Y_recalculado <- investigacao_qualidade[[nome_numerador]] /
  investigacao_qualidade[[nome_denominador]]

investigacao_qualidade$Diferenca <- investigacao_qualidade$Y - investigacao_qualidade$Y_recalculado

indices_anterior <- match(paste(investigacao_qualidade$regiao,
  investigacao_qualidade$tempo_num - 1, sep = "|"), chaves_dados)

indices_posterior <- match(paste(investigacao_qualidade$regiao,
  investigacao_qualidade$tempo_num + 1, sep = "|"), chaves_dados)

investigacao_qualidade$Y_anterior <- dados$Y[indices_anterior]

investigacao_qualidade$Y_posterior <- dados$Y[indices_posterior]

investigacao_qualidade$Denominador_anterior <- dados[[nome_denominador]][indices_anterior]

investigacao_qualidade$Denominador_posterior <- dados[[nome_denominador]][indices_posterior]

investigacao_qualidade$Variacao_anterior <- investigacao_qualidade$Y - investigacao_qualidade$Y_anterior

investigacao_qualidade$Variacao_posterior <- investigacao_qualidade$Y - investigacao_qualidade$Y_posterior

print(investigacao_qualidade)

print(ggplot(subset(dados_eda_tempo, regiao %in% observacoes_prioritarias$regiao), aes(tempo_num, Y)) +
  geom_line(colour = "steelblue", na.rm = TRUE) + geom_point(size = 0.8, na.rm = TRUE) +
  geom_point(data = observacoes_prioritarias, colour = "red", size = 2.5) +
  facet_wrap(~ regiao) + labs(title = "Observacoes prioritarias por regiao",
  x = "Tempo (meses)", y = "Demora media (dias)") + theme_minimal())

# 9.2. Amostras alternativas (exclusoes experimentais)

linha_maior_residuo <- dados_influencia$linha_modelo[which.max(abs(dados_influencia$Residuo_pad))]

linha_maior_cook <- dados_influencia$linha_modelo[which.max(dados_influencia$Cook)]

linhas_outliers <- dados_influencia$linha_modelo[dados_influencia$Outlier]

linhas_prioritarias <- observacoes_prioritarias$linha_modelo

treino_sem_maior_residuo <- treino[!rownames(treino) %in% linha_maior_residuo, ]

treino_sem_maior_cook <- treino[!rownames(treino) %in% linha_maior_cook, ]

treino_sem_outliers <- treino[!rownames(treino) %in% linhas_outliers, ]

treino_sem_prioritarias <- treino[!rownames(treino) %in% linhas_prioritarias, ]

amostras_sensibilidade <- list(Completa = treino,
  Sem_maior_residuo = treino_sem_maior_residuo, Sem_maior_Cook = treino_sem_maior_cook,
  Sem_outliers = treino_sem_outliers, Sem_prioritarias = treino_sem_prioritarias)

print(sapply(amostras_sensibilidade, nrow))

# 9.3. Reestimacao (bases nomeadas para evitar erro de escopo em bptest)

formula_sensibilidade <- formula(modelo_parcimonioso)

modelo_sem_maior_residuo <- lm(formula_sensibilidade, data = treino_sem_maior_residuo, na.action = na.fail)

modelo_sem_maior_cook <- if (identical(treino_sem_maior_cook, treino_sem_maior_residuo)) modelo_sem_maior_residuo else
  lm(formula_sensibilidade, data = treino_sem_maior_cook, na.action = na.fail)

modelo_sem_outliers <- lm(formula_sensibilidade, data = treino_sem_outliers, na.action = na.fail)

modelo_sem_prioritarias <- lm(formula_sensibilidade, data = treino_sem_prioritarias, na.action = na.fail)

modelos_sensibilidade <- list(Completa = modelo_parcimonioso,
  Sem_maior_residuo = modelo_sem_maior_residuo, Sem_maior_Cook = modelo_sem_maior_cook,
  Sem_outliers = modelo_sem_outliers, Sem_prioritarias = modelo_sem_prioritarias)

stopifnot(all(sapply(modelos_sensibilidade, function(m) m$rank == length(coef(m)))))

# 9.4. Coeficientes, ajustamento e previsao

comparacao_coeficientes <- do.call(cbind, lapply(modelos_sensibilidade, coef))

diferencas_coeficientes <- sweep(comparacao_coeficientes, 1, coef(modelo_parcimonioso), "-")

print(round(comparacao_coeficientes, 6))

print(round(diferencas_coeficientes, 6))

print(apply(abs(diferencas_coeficientes), 2, max))

comparacao_sensibilidade <- data.frame(N = sapply(modelos_sensibilidade, nobs),
  R2_ajustado = sapply(modelos_sensibilidade, function(m) summary(m)$adj.r.squared),
  QME = sapply(modelos_sensibilidade, function(m) summary(m)$sigma^2))

previsao_sensibilidade <- t(sapply(modelos_sensibilidade, function(m)
  avaliar_previsao(teste$Y, predict(m, newdata = teste))[c("MAE", "RMSE", "Erro_medio")]))

print(round(comparacao_sensibilidade, 6))

print(round(previsao_sensibilidade, 6))

# 9.5. Diagnostico dos pressupostos

diagnosticar_sensibilidade <- function(m) {
  dp_regiao <- tapply(residuals(m), model.frame(m)$regiao, sd)

  shapiro <- shapiro.test(rstandard(m))

  c(NCV_p = unname(ncvTest(m)$p), BP_p = unname(bptest(m)$p.value),
    Shapiro_W = unname(shapiro$statistic), Shapiro_p = shapiro$p.value,
    RESET_p = unname(resettest(m, power = 2:3, type = "fitted")$p.value),
    Max_residuo_pad = max(abs(rstandard(m))), Cook_max = max(cooks.distance(m)),
    Razao_DP_regional = max(dp_regiao) / min(dp_regiao))
}

diagnosticos_sensibilidade <- t(sapply(modelos_sensibilidade, diagnosticar_sensibilidade))

print(diagnosticos_sensibilidade)

# 9.6. Autocorrelacao regional, preservando as lacunas mensais

calcular_acf_regional <- function(m) {
  indices <- match(rownames(model.frame(m)), rownames(treino))

  stopifnot(!anyNA(indices))

  acf_lag1_regional(treino[indices, , drop = FALSE], residuals(m))
}

acf_sensibilidade <- sapply(modelos_sensibilidade, calcular_acf_regional)

print(round(acf_sensibilidade, 4))

sens_plot <- data.frame(Amostra = rownames(previsao_sensibilidade), RMSE = previsao_sensibilidade[, "RMSE"])

print(ggplot(sens_plot, aes(reorder(Amostra, RMSE), RMSE)) + geom_col(fill = "steelblue") +
  coord_flip() + labs(title = "Sensibilidade da previsao a exclusoes", x = NULL, y = "RMSE 2023 (dias)") + theme_minimal())
