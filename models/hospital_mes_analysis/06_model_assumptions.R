# 10. ANALISE DOS RESIDUOS

# 10.1. Extracao dos residuos

# Familia VIF6

residuos <- residuals(modelo_contextual)
residuos_padronizados <- rstandard(modelo_contextual)

# Familia VIF10

residuos_alt <- residuals(modelo_contextual_alternativo)
residuos_padronizados_alt <- rstandard(modelo_contextual_alternativo)

# 10.2. Pressuposto 1 - Media zero

mean(residuos)
mean(residuos_alt)

par(mfrow = c(1, 2))

plot(fitted(modelo_contextual), residuos,
     main = "VIF6",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)
abline(h = 0, col = "red")

plot(fitted(modelo_contextual_alternativo), residuos_alt,
     main = "VIF10",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)
abline(h = 0, col = "red")

par(mfrow = c(1, 1))

# 10.3. Pressuposto 2 - Homocedasticidade

ncvTest(modelo_contextual)

ncvTest(modelo_contextual_alternativo)

# 10.4. Pressuposto 3 - Normalidade

par(mfrow = c(2, 2))

# Familia VIF6

hist(residuos_padronizados,
     main = "Histograma - VIF6",
     xlab = "Residuos padronizados",
     col = "steelblue")

qqnorm(residuos_padronizados,
       main = "QQplot - VIF6",
       pch = 19, col = cor_pontos)

qqline(residuos_padronizados, col = "red")

# Familia VIF10

hist(residuos_padronizados_alt,
     main = "Histograma - VIF10",
     xlab = "Residuos padronizados",
     col = "steelblue")

qqnorm(residuos_padronizados_alt,
       main = "QQplot - VIF10",
       pch = 19, col = cor_pontos)

qqline(residuos_padronizados_alt, col = "red")

par(mfrow = c(1, 1))

# 10.4.2. Teste de Shapiro-Wilk

shapiro.test(residuos_padronizados)

shapiro.test(residuos_padronizados_alt)

# 10.5. Pressuposto 4 - Independencia

ordem <- order(dados_modelo$hospital,
               dados_modelo$ano,
               as.numeric(as.character(dados_modelo$mes)))

# Limites entre hospitais

limites <- cumsum(table(dados_modelo$hospital))

# Representacao grafica

par(mfrow = c(1, 2))

plot(residuos_padronizados[ordem],
     main = "VIF6",
     xlab = "Ordem das observacoes",
     ylab = "Residuos padronizados",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")
abline(v = limites + 0.5, col = "grey", lty = 3)

plot(residuos_padronizados_alt[ordem],
     main = "VIF10",
     xlab = "Ordem das observacoes",
     ylab = "Residuos padronizados",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")
abline(v = limites + 0.5, col = "grey", lty = 3)

par(mfrow = c(1, 1))

# 10.6. Conclusao da analise dos residuos

# MEDIA ZERO
# Ambos os modelos apresentam media amostral
# dos residuos aproximadamente igual a zero.
# Contudo, existem padroes graficos que colocam
# em causa a media condicional nula.

# HOMOCEDASTICIDADE
# A dispersao dos residuos nao apresenta uma
# largura uniforme ao longo dos valores ajustados.
# O teste ncvTest fornece evidencia de
# heterocedasticidade em ambos os modelos.

# NORMALIDADE
# O teste de Shapiro-Wilk, os histogramas e
# os QQplots indicam desvios relevantes
# relativamente a normalidade em ambos os modelos.
# Destaca-se a assimetria positiva e a presenca
# de residuos padronizados de elevada magnitude.

# INDEPENDENCIA
# A analise grafica dos residuos ordenados por
# hospital e periodo nao permite identificar
# claramente padroes de dependencia entre os erros.
# Contudo, a estrutura temporal dos dados e a
# existencia de observacoes repetidas das mesmas
# instituicoes tornam plausivel a dependencia.
# O teste de Durbin-Watson nao foi aplicado por
# nao ser adequado a estrutura global dos dados.
# Assim, a avaliacao do pressuposto da
# independencia dos erros é inconclusiva,
# constituindo uma limitacao do estudo.

# CONCLUSAO GERAL
# Ambas as familias de modelos apresentam
# evidencias de violacao dos pressupostos de
# homocedasticidade e normalidade.
# O pressuposto de media condicional nula
# é questionavel e a independencia é inconclusiva.

# Estas limitacoes devem ser consideradas na
# interpretacao dos testes de hipoteses e dos
# intervalos de confianca dos modelos.

# Os resultados justificam a investigacao
# de outliers, leverage e pontos influentes
# antes de proceder a eventuais modificacoes
# dos modelos.