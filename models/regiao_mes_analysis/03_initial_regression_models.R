# 4. REGRESSAO LINEAR SIMPLES E MULTIPLA INICIAL

# Testes F/t convencionais; comparar modelos na mesma amostra e escala.

# Modelo0 e referencia, nao vencedor definitivo.

stopifnot(exists("treino"),
  all(c("Y", "tempo_num", "regiao", "mes_fator", "trimestre_fator", "covid") %in% names(treino)))

# 4.1. Modelos com um preditor e modelo nulo

modelo_nulo <- lm(Y ~ 1, data = treino, na.action = na.fail)

modelo_tempo <- lm(Y ~ tempo_num, data = treino, na.action = na.fail)

modelo_regiao <- lm(Y ~ regiao, data = treino, na.action = na.fail)

modelo_mes <- lm(Y ~ mes_fator, data = treino, na.action = na.fail)

modelo_trimestre <- lm(Y ~ trimestre_fator, data = treino, na.action = na.fail)

modelo_covid <- lm(Y ~ covid, data = treino, na.action = na.fail)

modelos_iniciais <- list(Nulo = modelo_nulo,
  Tempo = modelo_tempo,
  Regiao = modelo_regiao,
  Mes = modelo_mes,
  Trimestre = modelo_trimestre,
  Covid = modelo_covid)

for (nome in names(modelos_iniciais)) {
  cat("\nModelo:", nome, "\n")

  print(summary(modelos_iniciais[[nome]]))

  print(confint(modelos_iniciais[[nome]]))
}

# 4.2. Comparacao da qualidade de ajustamento

comparar_modelos <- function(modelos) {
  resumos <- lapply(modelos, summary)

  data.frame(N = sapply(modelos, nobs),
    Preditores = sapply(modelos, function(m) m$rank - 1),
    R2 = sapply(resumos, "[[", "r.squared"),
    R2_ajustado = sapply(resumos, "[[", "adj.r.squared"),
    QME = sapply(resumos, function(s) s$sigma^2),
    AIC = sapply(modelos, AIC), BIC = sapply(modelos, BIC))
}

mesma_amostra <- function(modelos) {
  linhas <- lapply(modelos, function(m) rownames(model.frame(m)))

  all(vapply(linhas, function(x) identical(x, linhas[[1]]), logical(1)))
}

stopifnot(mesma_amostra(modelos_iniciais))

comparacao_inicial <- comparar_modelos(modelos_iniciais)

comparacao_inicial <- comparacao_inicial[order(comparacao_inicial$R2_ajustado, decreasing = TRUE), ]

print(round(comparacao_inicial, 5))

r2_simples <- setNames(comparacao_inicial$R2_ajustado, rownames(comparacao_inicial))

barplot(sort(r2_simples),
  horiz = TRUE,
  las = 1,
  col = "steelblue",
  main = "Comparacao dos modelos iniciais",
  xlab = "R2 ajustado")

# 4.3. Significancia global dos preditores isolados

for (nome in setdiff(names(modelos_iniciais), "Nulo")) {
  cat("\nModelo nulo vs", nome, "\n")

  print(anova(modelo_nulo, modelos_iniciais[[nome]]))
}

# 4.4. Regressao linear multipla inicial

modelo_regiao_tempo <- lm(Y ~ regiao + tempo_num, data = treino, na.action = na.fail)

modelo_regiao_trimestre <- lm(Y ~ regiao + tempo_num + trimestre_fator,
  data = treino,
  na.action = na.fail)

modelo0 <- lm(Y ~ regiao + tempo_num + mes_fator, data = treino, na.action = na.fail)

print(summary(modelo_regiao_tempo))

print(summary(modelo_regiao_trimestre))

print(summary(modelo0))

print(confint(modelo0))

print(anova(modelo0))

print(anova(modelo_regiao, modelo_regiao_tempo))

print(anova(modelo_tempo, modelo_regiao_tempo))

print(anova(modelo_regiao_tempo, modelo0))

print(anova(modelo_regiao_tempo, modelo_regiao_trimestre))

print(anova(modelo_regiao_trimestre, modelo0))

print(drop1(modelo0, test = "F"))

modelos_multiplos <- list(Regiao_Tempo = modelo_regiao_tempo,
  Regiao_Trimestre = modelo_regiao_trimestre,
  Modelo0 = modelo0)

stopifnot(mesma_amostra(modelos_multiplos))

comparacao_multiplos <- comparar_modelos(modelos_multiplos)

print(round(comparacao_multiplos, 5))

# 4.5. Avaliacao preditiva inicial em 2023

avaliar_previsao <- function(real, previsto) {
  stopifnot(length(real) > 0, length(real) == length(previsto), all(is.finite(real)), all(is.finite(previsto)))

  erro <- real - previsto

  c(MAE = mean(abs(erro)), EQM = mean(erro^2), RMSE = sqrt(mean(erro^2)), Erro_medio = mean(erro))
}

avaliar <- function(real, previsto) avaliar_previsao(real, previsto)[c("MAE", "RMSE")]

comparacao_previsao_inicial <- t(sapply(c(modelos_iniciais, modelos_multiplos),
  function(m) avaliar(teste$Y, predict(m, newdata = teste))))

print(round(comparacao_previsao_inicial, 6))
