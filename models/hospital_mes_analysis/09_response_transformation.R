# 14.5. Transformacao e reformulacao dos modelos

# 14.5.1. Transformacao logaritmica da resposta

# Verificar os valores da resposta

range(dados_modelo$demora_media)

sum(dados_modelo$demora_media == 0)

# Familia VIF6

modelo_log <- update(
  modelo_contextual,
  log(1 + demora_media) ~ .
)

summary(modelo_log)

# Familia VIF10

modelo_alt_log <- update(
  modelo_contextual_alternativo,
  log(1 + demora_media) ~ .
)

summary(modelo_alt_log)

# 14.5.2. Comparacao dos pressupostos

modelos_transformacao <- list(
  VIF6_Original = modelo_contextual,
  VIF6_Log = modelo_log,
  VIF10_Original = modelo_contextual_alternativo,
  VIF10_Log = modelo_alt_log
)

testes_ncv_log <- lapply(
  modelos_transformacao, ncvTest
)

residuos_pad_log <- lapply(
  modelos_transformacao, rstandard
)

testes_shapiro_log <- lapply(
  residuos_pad_log, shapiro.test
)

comparacao_transformacao <- data.frame(
  NCV_estatistica = sapply(
    testes_ncv_log, "[[", "ChiSquare"
  ),
  
  NCV_p = sapply(
    testes_ncv_log, "[[", "p"
  ),
  
  Shapiro_W = sapply(
    testes_shapiro_log, "[[", "statistic"
  ),
  
  Shapiro_p = sapply(
    testes_shapiro_log, "[[", "p.value"
  )
)

signif(comparacao_transformacao, 5)

# 14.5.3. Analise grafica dos modelos transformados

par(mfrow = c(2, 2))

# Familia VIF6

plot(fitted(modelo_log),
     residuals(modelo_log),
     main = "Residuos - VIF6 Log",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")

qqnorm(rstandard(modelo_log),
       main = "QQplot - VIF6 Log",
       pch = 19, col = cor_pontos)

qqline(rstandard(modelo_log), col = "red")


# Familia VIF10

plot(fitted(modelo_alt_log),
     residuals(modelo_alt_log),
     main = "Residuos - VIF10 Log",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")

qqnorm(rstandard(modelo_alt_log),
       main = "QQplot - VIF10 Log",
       pch = 19, col = cor_pontos)

qqline(rstandard(modelo_alt_log), col = "red")

par(mfrow = c(1, 1))

# 14.5.5. Transformacao logaritmica sem adicao de 1

# Familia VIF6

modelo_ln <- update(
  modelo_contextual,
  log(demora_media) ~ .
)

summary(modelo_ln)

# Familia VIF10

modelo_alt_ln <- update(
  modelo_contextual_alternativo,
  log(demora_media) ~ .
)

summary(modelo_alt_ln)

# 14.5.6. Comparacao das transformacoes

modelos_transformacao$VIF6_Ln <- modelo_ln

modelos_transformacao$VIF10_Ln <- modelo_alt_ln

testes_ncv_log <- lapply(
  modelos_transformacao, ncvTest
)

residuos_pad_log <- lapply(
  modelos_transformacao, rstandard
)

testes_shapiro_log <- lapply(
  residuos_pad_log, shapiro.test
)

comparacao_transformacao <- data.frame(
  NCV_estatistica = sapply(
    testes_ncv_log, "[[", "ChiSquare"
  ),
  
  NCV_p = sapply(
    testes_ncv_log, "[[", "p"
  ),
  
  Shapiro_W = sapply(
    testes_shapiro_log, "[[", "statistic"
  ),
  
  Shapiro_p = sapply(
    testes_shapiro_log, "[[", "p.value"
  )
)

signif(comparacao_transformacao, 5)

# 14.5.7. Analise grafica

par(mfrow = c(2, 2))

# Familia VIF6

plot(fitted(modelo_ln),
     residuals(modelo_ln),
     main = "Residuos - VIF6 Ln",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")

qqnorm(rstandard(modelo_ln),
       main = "QQplot - VIF6 Ln",
       pch = 19, col = cor_pontos)

qqline(rstandard(modelo_ln), col = "red")

# Familia VIF10

plot(fitted(modelo_alt_ln),
     residuals(modelo_alt_ln),
     main = "Residuos - VIF10 Ln",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 19, col = cor_pontos)

abline(h = 0, col = "red")

qqnorm(rstandard(modelo_alt_ln),
       main = "QQplot - VIF10 Ln",
       pch = 19, col = cor_pontos)

qqline(rstandard(modelo_alt_ln), col = "red")

par(mfrow = c(1, 1))

# 14.5.8. Conclusao das transformacoes

# Ambas as transformacoes logaritmicas apresentam
# melhorias relativamente a normalidade dos residuos.

# A transformacao log(demora_media) apresenta
# resultados ligeiramente superiores na normalidade,
# mas menos favoraveis na homocedasticidade.

# A transformacao log(1 + demora_media) apresenta
# um melhor equilibrio entre os dois pressupostos.

# Na familia VIF6, o teste ncvTest deixa de
# rejeitar a hipotese de variancia constante.

# Optou-se provisoriamente pela transformacao
# log(1 + demora_media) em ambas as familias.

# A transformacao nao altera a multicolinearidade,
# uma vez que os preditores e a amostra se mantem.

# Persistem limitacoes relativamente a normalidade,
# media condicional nula e independencia dos erros.

# 14.6. Reavaliacao dos modelos transformados

# 14.6.1. Outliers e influencia

# Familia VIF6

residuos_pad_log_vif6 <- rstandard(modelo_log)

outliers_log <- which(abs(residuos_pad_log_vif6) >= 3)

cook_log <- cooks.distance(modelo_log)

dff_log <- dffits(modelo_log)

influentes_dff_log <- which(abs(dff_log) > limite_dff)


# Familia VIF10

residuos_pad_log_vif10 <- rstandard(modelo_alt_log)

outliers_alt_log <- which(abs(residuos_pad_log_vif10) >= 3)

cook_alt_log <- cooks.distance(modelo_alt_log)

dff_alt_log <- dffits(modelo_alt_log)

influentes_dff_alt_log <- which(
  abs(dff_alt_log) > limite_dff_alt
)

comparacao_diagnostico_log <- data.frame(
  Modelo = c(
    "VIF6_Original", "VIF6_Log",
    "VIF10_Original", "VIF10_Log"
  ),
  
  Outliers = c(
    length(outliers),
    length(outliers_log),
    length(outliers_alt),
    length(outliers_alt_log)
  ),
  
  Leverage = c(
    length(alavanca),
    length(alavanca),
    length(alavanca_alt),
    length(alavanca_alt)
  ),
  
  Cook_maximo = c(
    max(cook),
    max(cook_log),
    max(cook_alt),
    max(cook_alt_log)
  ),
  
  Cook_F = c(
    sum(cook > limite_cook),
    sum(cook_log > limite_cook),
    sum(cook_alt > limite_cook_alt),
    sum(cook_alt_log > limite_cook_alt)
  ),
  
  DFFITS = c(
    length(influentes_dff),
    length(influentes_dff_log),
    length(influentes_dff_alt),
    length(influentes_dff_alt_log)
  )
)

comparacao_diagnostico_log

# 14.6.2. Observacoes prioritarias

indices_investigar <- which(
  dados_modelo$id %in% ids_investigar
)

comparacao_influencia_log <- data.frame(
  ID = dados_modelo$id[indices_investigar],
  
  Residuo_VIF6 = residuos_padronizados[indices_investigar],
  Residuo_VIF6_Log = residuos_pad_log_vif6[indices_investigar],
  
  Residuo_VIF10 = residuos_padronizados_alt[indices_investigar],
  Residuo_VIF10_Log = residuos_pad_log_vif10[indices_investigar],
  
  Cook_VIF6 = cook[indices_investigar],
  Cook_VIF6_Log = cook_log[indices_investigar],
  
  Cook_VIF10 = cook_alt[indices_investigar],
  Cook_VIF10_Log = cook_alt_log[indices_investigar],
  
  DFFITS_VIF6 = dff[indices_investigar],
  DFFITS_VIF6_Log = dff_log[indices_investigar],
  
  DFFITS_VIF10 = dff_alt[indices_investigar],
  DFFITS_VIF10_Log = dff_alt_log[indices_investigar]
)

round(comparacao_influencia_log, 5)

# 14.7. Analise de sensibilidade dos modelos transformados

# 14.7.1. Estimacao dos modelos

# Familia VIF6

modelo_log_sem_ambos <- update(
  modelo_log, data = dados_sem_ambos
)

modelo_log_sem_loures <- update(
  modelo_log, data = dados_sem_loures
)

modelo_log_sem_todos <- update(
  modelo_log, data = dados_sem_todos
)

# Familia VIF10

modelo_alt_log_sem_ambos <- update(
  modelo_alt_log, data = dados_sem_ambos
)

modelo_alt_log_sem_loures <- update(
  modelo_alt_log, data = dados_sem_loures
)

modelo_alt_log_sem_todos <- update(
  modelo_alt_log, data = dados_sem_todos
)

# 14.7.2. Comparacao dos coeficientes

# Familia VIF6

cbind(
  Original = coef(modelo_log),
  Sem_ambos = coef(modelo_log_sem_ambos),
  Sem_loures = coef(modelo_log_sem_loures),
  Sem_todos = coef(modelo_log_sem_todos)
)

# Familia VIF10

cbind(
  Original = coef(modelo_alt_log),
  Sem_ambos = coef(modelo_alt_log_sem_ambos),
  Sem_loures = coef(modelo_alt_log_sem_loures),
  Sem_todos = coef(modelo_alt_log_sem_todos)
)

# 14.7.3. Comparacao global

modelos_sensibilidade_log <- list(
  VIF6_Log = modelo_log,
  VIF6_Sem_ambos = modelo_log_sem_ambos,
  VIF6_Sem_loures = modelo_log_sem_loures,
  VIF6_Sem_todos = modelo_log_sem_todos,
  
  VIF10_Log = modelo_alt_log,
  VIF10_Sem_ambos = modelo_alt_log_sem_ambos,
  VIF10_Sem_loures = modelo_alt_log_sem_loures,
  VIF10_Sem_todos = modelo_alt_log_sem_todos
)

resumos_sensibilidade_log <- lapply(
  modelos_sensibilidade_log, summary
)

testes_ncv_sensibilidade_log <- lapply(
  modelos_sensibilidade_log, ncvTest
)

residuos_sensibilidade_log <- lapply(
  modelos_sensibilidade_log, rstandard
)

testes_shapiro_sensibilidade_log <- lapply(
  residuos_sensibilidade_log, shapiro.test
)

cook_sensibilidade_log <- lapply(
  modelos_sensibilidade_log, cooks.distance
)

comparacao_sensibilidade_log <- data.frame(
  N = sapply(modelos_sensibilidade_log, nobs),
  
  R2_ajustado = sapply(
    resumos_sensibilidade_log, "[[", "adj.r.squared"
  ),
  
  QME = sapply(
    resumos_sensibilidade_log, "[[", "sigma"
  )^2,
  
  NCV_estatistica = sapply(
    testes_ncv_sensibilidade_log, "[[", "ChiSquare"
  ),
  
  NCV_p = sapply(
    testes_ncv_sensibilidade_log, "[[", "p"
  ),
  
  Shapiro_W = sapply(
    testes_shapiro_sensibilidade_log, "[[", "statistic"
  ),
  
  Shapiro_p = sapply(
    testes_shapiro_sensibilidade_log, "[[", "p.value"
  ),
  
  Cook_maximo = sapply(
    cook_sensibilidade_log, max
  )
)

signif(comparacao_sensibilidade_log, 6)

# 14.7.4. Significancia dos preditores

summary(modelo_log_sem_ambos)$coefficients
summary(modelo_log_sem_loures)$coefficients
summary(modelo_log_sem_todos)$coefficients

summary(modelo_alt_log_sem_ambos)$coefficients
summary(modelo_alt_log_sem_loures)$coefficients
summary(modelo_alt_log_sem_todos)$coefficients

# 14.8.1. Selecao dos modelos candidatos

# Modelos com a amostra completa

modelo_candidato <- modelo_log

modelo_candidato_alternativo <- modelo_alt_log


# Modelos com exclusao dos registos suspeitos

modelo_candidato_filtrado <- modelo_log_sem_todos

modelo_candidato_alternativo_filtrado <- modelo_alt_log_sem_todos


# Lista dos quatro modelos candidatos

modelos_candidatos <- list(
  VIF6_Completo = modelo_candidato,
  VIF10_Completo = modelo_candidato_alternativo,
  VIF6_Filtrado = modelo_candidato_filtrado,
  VIF10_Filtrado = modelo_candidato_alternativo_filtrado
)

sapply(modelos_candidatos, nobs)

# Foram selecionados quatro modelos candidatos,
# todos com a transformacao log(1 + demora_media).

# Duas especificacoes correspondem a familia VIF6
# e duas a familia VIF10.

# Para cada familia, considera-se um modelo com
# a amostra completa e outro com a exclusao
# de dez observacoes com suspeitas de problemas
# na qualidade dos dados.

# A selecao destas observacoes fundamenta-se
# na analise de outliers, leverage, influencia
# e na investigacao dos valores originais.

# A exclusao reduz substancialmente a influencia
# maxima, mas nao melhora todos os pressupostos
# e agrava alguns problemas de multicolinearidade.

# Como nao foi possivel confirmar os erros
# na fonte original, mantem-se ambas as amostras
# como alternativas para a analise.

# Os quatro modelos serao avaliados na etapa
# de validacao.