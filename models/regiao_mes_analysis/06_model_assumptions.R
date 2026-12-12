# 7. ANALISE DOS PRESSUPOSTOS DO MODELO

# Media residual zero por construcao; testes convencionais exploratorios.

# Preservar lacunas mensais; Ljung-Box usa o maior segmento consecutivo.

library(car)

library(lmtest)

library(ggplot2)

# 7.1. Residuos e valores ajustados

modelo_diagnostico <- modelo_parcimonioso

residuos <- residuals(modelo_diagnostico)

residuos_padronizados <- rstandard(modelo_diagnostico)

valores_ajustados <- fitted(modelo_diagnostico)

print(summary(residuos))

print(summary(residuos_padronizados))

print(c(Media = mean(residuos), DP = sd(residuos)))

# 7.2. Media condicional nula

plot(valores_ajustados, residuos, pch = 19, col = "steelblue",
     xlab = "Valores ajustados", ylab = "Residuos",
     main = "Residuos vs valores ajustados")

abline(h = 0, col = "red", lwd = 2)

lines(lowess(valores_ajustados, residuos), col = "orange", lwd = 2)

# 7.3. Homocedasticidade

teste_ncv <- ncvTest(modelo_diagnostico)

teste_bp <- bptest(modelo_diagnostico)

print(teste_ncv)

print(teste_bp)

plot(modelo_diagnostico, which = 3)

dp_residuos_regiao <- tapply(residuos, model.frame(modelo_diagnostico)$regiao, sd)

print(dp_residuos_regiao)

print(max(dp_residuos_regiao) / min(dp_residuos_regiao))

# 7.4. Normalidade

par(mfrow = c(1, 2))

hist(residuos_padronizados, breaks = 30, probability = TRUE,
     main = "Distribuicao dos residuos", xlab = "Residuos padronizados", col = "lightblue")

curve(dnorm(x), add = TRUE, col = "red", lwd = 2)

qqnorm(residuos_padronizados, pch = 19, col = "steelblue")

qqline(residuos_padronizados, col = "red", lwd = 2)

par(mfrow = c(1, 1))

teste_shapiro <- shapiro.test(residuos_padronizados)

print(teste_shapiro)

# 7.5. Independencia temporal

indices_modelo <- match(rownames(model.frame(modelo_diagnostico)), rownames(treino))

stopifnot(!anyNA(indices_modelo))

dados_diagnostico <- treino[indices_modelo, c("id", "regiao", "ano_num", "mes_num", "tempo_num", "Y")]

dados_diagnostico$residuos <- residuos

dados_diagnostico$residuos_pad <- residuos_padronizados

dados_diagnostico$ajustados <- valores_ajustados

dados_diagnostico <- dados_diagnostico[order(dados_diagnostico$regiao, dados_diagnostico$tempo_num), ]

regioes <- levels(treino$regiao)

calendario <- expand.grid(tempo_num = seq(min(treino$tempo_num), max(treino$tempo_num)), regiao = regioes)

residuos_calendario <- merge(calendario, dados_diagnostico, by = c("tempo_num", "regiao"), all.x = TRUE)

residuos_calendario <- residuos_calendario[order(residuos_calendario$regiao, residuos_calendario$tempo_num), ]

print(ggplot(residuos_calendario, aes(tempo_num, residuos_pad)) +
  geom_line(colour = "steelblue", na.rm = TRUE) + geom_point(size = 1, na.rm = TRUE) +
  geom_hline(yintercept = 0, colour = "red") + facet_wrap(~ regiao) +
  labs(title = "Evolucao temporal dos residuos", x = "Tempo (meses)", y = "Residuos padronizados") + theme_minimal())

series_residuos <- setNames(lapply(regioes, function(r) {
  subset(residuos_calendario, regiao == r)$residuos
}), regioes)

print(sapply(series_residuos, function(x) sum(is.na(x))))

# 7.5.1. Funcao de autocorrelacao

par(mfrow = c(3, 2))

for (r in regioes) {
  acf(series_residuos[[r]], lag.max = 24, na.action = na.pass, main = r, xlab = "Lag (meses)")
}

par(mfrow = c(1, 1))

autocorrelacoes <- lapply(series_residuos, function(x) {
  a <- acf(x, lag.max = 24, na.action = na.pass, plot = FALSE)$acf
  setNames(as.numeric(a[c(2, 3, 4, 13)]), c("Lag1", "Lag2", "Lag3", "Lag12"))
})

print(do.call(rbind, autocorrelacoes))

acf_lag1_regional <- function(amostra, residuos, calendario = seq(min(treino$tempo_num), max(treino$tempo_num))) {
  stopifnot(nrow(amostra) == length(residuos))

  sapply(levels(amostra$regiao), function(r) {
    i <- amostra$regiao == r
    serie <- rep(NA_real_, length(calendario))
    serie[match(amostra$tempo_num[i], calendario)] <- residuos[i]
    as.numeric(acf(serie, lag.max = 1, na.action = na.pass, plot = FALSE)$acf[2])
  })
}

# 7.5.2. Ljung-Box (maior segmento mensal consecutivo)

resultados_ljung <- do.call(rbind, lapply(regioes, function(r) {
  x <- series_residuos[[r]]
  segmentos <- lapply(split(x, cumsum(is.na(x))), function(z) z[!is.na(z)])
  z <- segmentos[[which.max(lengths(segmentos))]]
  if (length(z) <= 12) return(NULL)
  t <- Box.test(z, lag = 12, type = "Ljung-Box")
  data.frame(Regiao = r, N = length(z), Estatistica = unname(t$statistic), P_value = t$p.value)
}))

resultados_ljung$P_ajustado <- p.adjust(resultados_ljung$P_value, method = "holm")

print(resultados_ljung)

# 7.6. Dependencia contemporanea

matriz_residuos <- do.call(cbind, series_residuos)

matriz_cor_residuos <- cor(matriz_residuos, use = "pairwise.complete.obs")

print(round(matriz_cor_residuos, 3))

heatmap(matriz_cor_residuos, Rowv = NA, Colv = NA, scale = "none",
        col = colorRampPalette(c("tomato", "white", "steelblue"))(100),
        breaks = seq(-1, 1, length.out = 101), margins = c(14, 14),
        main = "Correlacao entre residuos regionais")

# 7.7. Especificacao funcional

teste_reset <- resettest(modelo_diagnostico, power = 2:3, type = "fitted")

print(teste_reset)

# 7.9. Sintese dos testes

resumo_pressupostos <- data.frame(
  Teste = c("NCV", "Breusch-Pagan", "Shapiro-Wilk", "RESET"),
  Estatistica = c(teste_ncv$ChiSquare, unname(teste_bp$statistic),
                  unname(teste_shapiro$statistic), unname(teste_reset$statistic)),
  P_value = c(teste_ncv$p, teste_bp$p.value, teste_shapiro$p.value, teste_reset$p.value))

resumo_pressupostos$Decisao <- ifelse(resumo_pressupostos$P_value < 0.05, "Rejeitar H0", "Nao rejeitar H0")

print(resumo_pressupostos)
