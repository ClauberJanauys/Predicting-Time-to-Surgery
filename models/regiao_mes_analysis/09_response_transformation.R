# 10. TRANSFORMACAO DA VARIAVEL RESPOSTA

# R2 de escalas diferentes nao comparavel; log melhora diagnosticos, nao resolve dependencia.

# Smearing global pode nao corrigir todo o vies condicional.

library(car)

library(lmtest)

# 10.1. Estimacao com e sem transformacao

stopifnot(all(is.finite(treino$Y)), all(treino$Y > 0), all(treino_sem_outliers$Y > 0))

print(summary(treino$Y))

modelo_original <- modelo_parcimonioso

modelo_log <- update(modelo_original, log(Y) ~ ., data = treino)

modelo_log1p <- update(modelo_original, log1p(Y) ~ ., data = treino)

modelo_original_filtrado <- modelo_sem_outliers

modelo_log_filtrado <- update(modelo_original_filtrado, log(Y) ~ ., data = treino_sem_outliers)

modelo_log1p_filtrado <- update(modelo_original_filtrado, log1p(Y) ~ ., data = treino_sem_outliers)

modelos_transformacao <- list(Original = modelo_original, Log = modelo_log,
  Log1p = modelo_log1p, Original_filtrado = modelo_original_filtrado,
  Log_filtrado = modelo_log_filtrado, Log1p_filtrado = modelo_log1p_filtrado)

for (m in modelos_transformacao) print(summary(m))

# 10.2. Pressupostos e influencia (funcao do modulo 08)

diagnosticar_transformacao <- function(m) c(N = nobs(m), diagnosticar_sensibilidade(m))

diagnosticos_transformacao <- t(sapply(modelos_transformacao, diagnosticar_transformacao))

print(diagnosticos_transformacao)

# 10.3. Graficos de diagnostico

par(mfrow = c(2, 3))

for (nome in names(modelos_transformacao)) {
  r <- rstandard(modelos_transformacao[[nome]])

  qqnorm(r, main = nome, pch = 19, col = "steelblue")

  qqline(r, col = "red")
}

par(mfrow = c(2, 2))

for (tipo in c(1, 3)) {
  for (nome in c("Original", "Log")) {
    plot(modelos_transformacao[[nome]], which = tipo, main = nome)
  }
}

par(mfrow = c(1, 1))

# 10.4. Multicolinearidade e autocorrelacao

print(vif(modelo_original, type = "predictor"))

print(vif(modelo_original_filtrado, type = "predictor"))

acf_transformacao <- sapply(modelos_transformacao, calcular_acf_regional)

print(round(acf_transformacao, 4))

# 10.5. Previsoes na escala original e correcao de Duan

prever_original <- function(modelo, novos_dados, transformacao = "original", corrigir = TRUE) {
  previsto <- predict(modelo, newdata = novos_dados)

  if (transformacao == "original") return(previsto)

  fator_smearing <- if (corrigir) mean(exp(residuals(modelo))) else 1

  if (transformacao == "log") return(exp(previsto) * fator_smearing)

  if (transformacao == "log1p") return(exp(previsto) * fator_smearing - 1)

  stop("Transformacao desconhecida")
}

tipos_transformacao <- c(Original = "original", Log = "log", Log1p = "log1p",
  Original_filtrado = "original", Log_filtrado = "log", Log1p_filtrado = "log1p")

avaliar_transformacao <- avaliar_previsao

previsoes_sem_correcao <- setNames(lapply(names(modelos_transformacao), function(nome)
  prever_original(modelos_transformacao[[nome]], teste, tipos_transformacao[[nome]], FALSE)),
  names(modelos_transformacao))

previsoes_com_correcao <- setNames(lapply(names(modelos_transformacao), function(nome)
  prever_original(modelos_transformacao[[nome]], teste, tipos_transformacao[[nome]], TRUE)),
  names(modelos_transformacao))

comparacao_sem_correcao <- t(sapply(previsoes_sem_correcao, function(previsto)
  avaliar_transformacao(teste$Y, previsto)))

comparacao_com_correcao <- t(sapply(previsoes_com_correcao, function(previsto)
  avaliar_transformacao(teste$Y, previsto)))

fatores_smearing <- setNames(sapply(names(modelos_transformacao), function(nome) {
  if (tipos_transformacao[[nome]] == "original") return(1)
  mean(exp(residuals(modelos_transformacao[[nome]])))
}), names(modelos_transformacao))

print(round(comparacao_sem_correcao, 6))

print(round(comparacao_com_correcao, 6))

print(fatores_smearing)

# 10.6. Representacao grafica na escala original

par(mar = c(5, 10, 4, 2))

barplot(rbind(Sem = comparacao_sem_correcao[, "RMSE"], Com = comparacao_com_correcao[, "RMSE"]),
  beside = TRUE, horiz = TRUE, las = 1, col = c("grey70", "steelblue"),
  legend.text = c("Sem smearing", "Com smearing"), args.legend = list(x = "topright", bty = "n"),
  xlab = "RMSE 2023 (dias)", main = "Efeito da correcao de Duan")

par(mar = c(5.1, 4.1, 4.1, 2.1))

# 10.7. Candidatos para validacao temporal

modelo_candidato_log <- modelo_log

modelo_candidato_log_filtrado <- modelo_log_filtrado
