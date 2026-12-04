# 15. VALIDACAO DOS MODELOS

# 15.1. Abordagem do conjunto de validacao

# 15.1.1. Divisao da amostra

set.seed(1)

dim(dados_modelo)

train <- sample(
  nrow(dados_modelo),
  round(0.7*nrow(dados_modelo))
)

length(train)

nrow(dados_modelo[-train, ])

# Indices de treino dos modelos filtrados

train_filtrado <- train[
  !dados_modelo$id[train] %in% ids_excluir
]

length(train_filtrado)

# Registos removidos do treino

dados_modelo$id[setdiff(train, train_filtrado)]

# 15.1.2. Estimacao dos modelos

# VIF6 Completo

modelo_70_vif6 <- lm(
  formula(modelo_candidato),
  data = dados_modelo,
  subset = train
)

# VIF10 Completo

modelo_70_vif10 <- lm(
  formula(modelo_candidato_alternativo),
  data = dados_modelo,
  subset = train
)

# VIF6 Filtrado

modelo_70_vif6_filtrado <- lm(
  formula(modelo_candidato_filtrado),
  data = dados_modelo,
  subset = train_filtrado
)

# VIF10 Filtrado

modelo_70_vif10_filtrado <- lm(
  formula(modelo_candidato_alternativo_filtrado),
  data = dados_modelo,
  subset = train_filtrado
)

# 15.1.3. Calculo do EQM

# Variavel resposta transformada

Y_log <- log(1 + dados_modelo$demora_media)

# VIF6 Completo

eqm_70_vif6 <- mean(
  (Y_log - predict(modelo_70_vif6, dados_modelo))[-train]^2
)

# VIF10 Completo

eqm_70_vif10 <- mean(
  (Y_log - predict(modelo_70_vif10, dados_modelo))[-train]^2
)

# VIF6 Filtrado

eqm_70_vif6_filtrado <- mean(
  (Y_log - predict(modelo_70_vif6_filtrado, dados_modelo))[-train]^2
)

# VIF10 Filtrado

eqm_70_vif10_filtrado <- mean(
  (Y_log - predict(modelo_70_vif10_filtrado, dados_modelo))[-train]^2
)

# 15.1.4. Comparacao dos modelos

comparacao_validacao_70 <- data.frame(
  Modelo = c(
    "VIF6_Completo",
    "VIF10_Completo",
    "VIF6_Filtrado",
    "VIF10_Filtrado"
  ),
  
  EQM = c(
    eqm_70_vif6,
    eqm_70_vif10,
    eqm_70_vif6_filtrado,
    eqm_70_vif10_filtrado
  )
)

comparacao_validacao_70

# 15.1.5. Conclusao da validacao aleatoria

# A familia VIF6 apresenta menor EQM
# relativamente a familia VIF10.

# A filtragem dos registos suspeitos nao
# melhora a capacidade preditiva nesta divisao.

# As duas observacoes mais influentes ficaram
# no conjunto de validacao comum aos modelos.

# As diferencas entre os modelos completos
# e filtrados sao reduzidas.

# Optou-se por manter os quatro candidatos
# para as restantes abordagens de validacao.

# 15.2. Validacao cruzada - 5-fold

# 15.2.1. Preparacao dos modelos

dados_cv <- dados_modelo

dados_cv$peso <- ifelse(
  dados_cv$id %in% ids_excluir, 0, 1
)

table(dados_cv$peso)

# VIF6 Completo

modelo_cv_vif6 <- glm(
  formula(modelo_candidato),
  data = dados_cv
)

# VIF10 Completo

modelo_cv_vif10 <- glm(
  formula(modelo_candidato_alternativo),
  data = dados_cv
)

# VIF6 Filtrado

modelo_cv_vif6_filtrado <- glm(
  formula(modelo_candidato_filtrado),
  data = dados_cv,
  weights = peso
)

# VIF10 Filtrado

modelo_cv_vif10_filtrado <- glm(
  formula(modelo_candidato_alternativo_filtrado),
  data = dados_cv,
  weights = peso
)

# 15.2.2. Validacao cruzada

# VIF6 Completo

set.seed(1)

cv5_vif6 <- cv.glm(
  dados_cv, modelo_cv_vif6, K = 5
)

cv5_vif6$delta


# VIF10 Completo

set.seed(1)

cv5_vif10 <- cv.glm(
  dados_cv, modelo_cv_vif10, K = 5
)

cv5_vif10$delta


# VIF6 Filtrado

set.seed(1)

cv5_vif6_filtrado <- cv.glm(
  dados_cv, modelo_cv_vif6_filtrado, K = 5
)

cv5_vif6_filtrado$delta


# VIF10 Filtrado

set.seed(1)

cv5_vif10_filtrado <- cv.glm(
  dados_cv, modelo_cv_vif10_filtrado, K = 5
)

cv5_vif10_filtrado$delta

# 15.2.3. Comparacao dos modelos

comparacao_cv5 <- data.frame(
  Modelo = c(
    "VIF6_Completo",
    "VIF10_Completo",
    "VIF6_Filtrado",
    "VIF10_Filtrado"
  ),
  
  EQM = c(
    cv5_vif6$delta[1],
    cv5_vif10$delta[1],
    cv5_vif6_filtrado$delta[1],
    cv5_vif10_filtrado$delta[1]
  ),
  
  EQM_corrigido = c(
    cv5_vif6$delta[2],
    cv5_vif10$delta[2],
    cv5_vif6_filtrado$delta[2],
    cv5_vif10_filtrado$delta[2]
  )
)

comparacao_cv5

# 15.2.4. Comparacao das abordagens

comparacao_validacao <- data.frame(
  Modelo = comparacao_validacao_70$Modelo,
  
  EQM_70_30 = comparacao_validacao_70$EQM,
  
  EQM_CV5 = comparacao_cv5$EQM
)

comparacao_validacao

# 15.2.5. Conclusao da validacao cruzada 5-fold

# A familia VIF6 apresenta menor EQM
# relativamente a familia VIF10.

# A filtragem dos registos suspeitos provoca
# um ligeiro aumento do EQM em ambas as familias.

# As diferencas entre os modelos completos
# e filtrados continuam a ser reduzidas.

# A ordenacao dos modelos e consistente
# com a obtida na validacao aleatoria 70/30.

# Mantem-se os quatro modelos candidatos.

# 15.3. Validacao cruzada - 10-fold

# 15.3.1. Validacao cruzada

# VIF6 Completo

set.seed(1)

cv10_vif6 <- cv.glm(
  dados_cv, modelo_cv_vif6, K = 10
)

cv10_vif6$delta


# VIF10 Completo

set.seed(1)

cv10_vif10 <- cv.glm(
  dados_cv, modelo_cv_vif10, K = 10
)

cv10_vif10$delta


# VIF6 Filtrado

set.seed(1)

cv10_vif6_filtrado <- cv.glm(
  dados_cv, modelo_cv_vif6_filtrado, K = 10
)

cv10_vif6_filtrado$delta


# VIF10 Filtrado

set.seed(1)

cv10_vif10_filtrado <- cv.glm(
  dados_cv, modelo_cv_vif10_filtrado, K = 10
)

cv10_vif10_filtrado$delta

# 15.3.2. Comparacao dos modelos

comparacao_cv10 <- data.frame(
  Modelo = c(
    "VIF6_Completo",
    "VIF10_Completo",
    "VIF6_Filtrado",
    "VIF10_Filtrado"
  ),
  
  EQM = c(
    cv10_vif6$delta[1],
    cv10_vif10$delta[1],
    cv10_vif6_filtrado$delta[1],
    cv10_vif10_filtrado$delta[1]
  ),
  
  EQM_corrigido = c(
    cv10_vif6$delta[2],
    cv10_vif10$delta[2],
    cv10_vif6_filtrado$delta[2],
    cv10_vif10_filtrado$delta[2]
  )
)

comparacao_cv10

# 15.3.3. Comparacao global

comparacao_validacao$EQM_CV10 <- comparacao_cv10$EQM

comparacao_validacao

# 15.3.4. Conclusao das validacoes internas

# A ordenacao dos quatro modelos manteve-se
# identica nos tres metodos de validacao.

# A familia VIF6 apresenta menor EQM
# relativamente a familia VIF10.

# A filtragem dos registos suspeitos nao
# melhora a capacidade preditiva, mas tambem
# nao provoca perdas expressivas.

# As validacoes internas favorecem o VIF6
# completo quanto a capacidade preditiva.

# Mantem-se os quatro candidatos para
# a validacao temporal com os dados de 2023.

# 15.4. Validacao temporal - 2023

# 15.4.1. Preparacao da amostra

dim(dados_teste)

table(dados_teste$ano)

# Variaveis necessarias para os quatro modelos

vars_validacao <- union(
  all.vars(formula(modelo_candidato)),
  all.vars(formula(modelo_candidato_alternativo))
)

vars_validacao

# Valores omissos

colSums(is.na(dados_teste[, vars_validacao]))

# Selecionar observacoes completas

dados_validacao_2023 <- dados_teste[
  complete.cases(dados_teste[, vars_validacao]),
]

# Dimensao da amostra de validacao

nrow(dados_teste)

nrow(dados_validacao_2023)

# 15.4.2. Previsoes na escala logaritmica

# VIF6 Completo

previsao_2023_vif6 <- predict(
  modelo_candidato,
  newdata = dados_validacao_2023
)

# VIF10 Completo

previsao_2023_vif10 <- predict(
  modelo_candidato_alternativo,
  newdata = dados_validacao_2023
)

# VIF6 Filtrado

previsao_2023_vif6_filtrado <- predict(
  modelo_candidato_filtrado,
  newdata = dados_validacao_2023
)

# VIF10 Filtrado

previsao_2023_vif10_filtrado <- predict(
  modelo_candidato_alternativo_filtrado,
  newdata = dados_validacao_2023
)

# 15.4.3. Calculo do EQM

Y_log_2023 <- log(
  1 + dados_validacao_2023$demora_media
)

eqm_2023_vif6 <- mean(
  (Y_log_2023 - previsao_2023_vif6)^2
)

eqm_2023_vif10 <- mean(
  (Y_log_2023 - previsao_2023_vif10)^2
)

eqm_2023_vif6_filtrado <- mean(
  (Y_log_2023 - previsao_2023_vif6_filtrado)^2
)

eqm_2023_vif10_filtrado <- mean(
  (Y_log_2023 - previsao_2023_vif10_filtrado)^2
)

# 15.4.4. Comparacao global

comparacao_validacao$EQM_2023 <- c(
  eqm_2023_vif6,
  eqm_2023_vif10,
  eqm_2023_vif6_filtrado,
  eqm_2023_vif10_filtrado
)

comparacao_validacao

# 15.4.5. Valores observados vs. previstos

par(mfrow = c(2, 2))

limites_2023 <- range(
  Y_log_2023,
  previsao_2023_vif6,
  previsao_2023_vif10,
  previsao_2023_vif6_filtrado,
  previsao_2023_vif10_filtrado
)

plot(Y_log_2023, previsao_2023_vif6,
     main = "VIF6 Completo",
     xlab = "Valores observados",
     ylab = "Valores previstos",
     xlim = limites_2023,
     ylim = limites_2023,
     pch = 19, col = cor_pontos)

abline(a = 0, b = 1, col = "red")

plot(Y_log_2023, previsao_2023_vif10,
     main = "VIF10 Completo",
     xlab = "Valores observados",
     ylab = "Valores previstos",
     xlim = limites_2023,
     ylim = limites_2023,
     pch = 19, col = cor_pontos)

abline(a = 0, b = 1, col = "red")

plot(Y_log_2023, previsao_2023_vif6_filtrado,
     main = "VIF6 Filtrado",
     xlab = "Valores observados",
     ylab = "Valores previstos",
     xlim = limites_2023,
     ylim = limites_2023,
     pch = 19, col = cor_pontos)

abline(a = 0, b = 1, col = "red")

plot(Y_log_2023, previsao_2023_vif10_filtrado,
     main = "VIF10 Filtrado",
     xlab = "Valores observados",
     ylab = "Valores previstos",
     xlim = limites_2023,
     ylim = limites_2023,
     pch = 19, col = cor_pontos)

abline(a = 0, b = 1, col = "red")

par(mfrow = c(1, 1))

# 15.4.7. Retransformacao das previsoes

# Z = log(1 + Y)
# Y = exp(Z) - 1

# VIF6 Completo

previsao_original_vif6 <-
  exp(previsao_2023_vif6) - 1

# VIF10 Completo

previsao_original_vif10 <-
  exp(previsao_2023_vif10) - 1

# VIF6 Filtrado

previsao_original_vif6_filtrado <-
  exp(previsao_2023_vif6_filtrado) - 1

# VIF10 Filtrado

previsao_original_vif10_filtrado <-
  exp(previsao_2023_vif10_filtrado) - 1

# 15.4.8. Erros na escala original

Y_2023 <- dados_validacao_2023$demora_media

eqm_original_vif6 <- mean(
  (Y_2023 - previsao_original_vif6)^2
)

eqm_original_vif10 <- mean(
  (Y_2023 - previsao_original_vif10)^2
)

eqm_original_vif6_filtrado <- mean(
  (Y_2023 - previsao_original_vif6_filtrado)^2
)

eqm_original_vif10_filtrado <- mean(
  (Y_2023 - previsao_original_vif10_filtrado)^2
)

comparacao_original_2023 <- data.frame(
  Modelo = comparacao_validacao$Modelo,
  
  EQM = c(
    eqm_original_vif6,
    eqm_original_vif10,
    eqm_original_vif6_filtrado,
    eqm_original_vif10_filtrado
  )
)

comparacao_original_2023$REQM <-
  sqrt(comparacao_original_2023$EQM)

comparacao_original_2023

# 15.4.9. Previsao de referencia

media_treino <- mean(dados_modelo$demora_media)

eqm_referencia <- mean(
  (Y_2023 - media_treino)^2
)

eqm_referencia

sqrt(eqm_referencia)

# Melhoria percentual face a referencia

comparacao_original_2023$Melhoria_EQM <-
  (1 - comparacao_original_2023$EQM /
     eqm_referencia) * 100

comparacao_original_2023

# 15.5. Sintese da capacidade preditiva

# 15.5.1. Comparacao global

comparacao_validacao_final <- data.frame(
  comparacao_validacao,
  
  EQM_2023_original =
    comparacao_original_2023$EQM,
  
  REQM_2023_original =
    comparacao_original_2023$REQM,
  
  Melhoria_EQM =
    comparacao_original_2023$Melhoria_EQM
)

comparacao_validacao_final

# 15.5.2. Comparacao grafica

barplot(
  as.matrix(comparacao_validacao[, -1]),
  beside = TRUE,
  names.arg = c("70/30", "5-fold", "10-fold", "2023"),
  col = c("steelblue", "darkseagreen3",
          "lightblue", "darkseagreen4"),
  main = "Comparacao da capacidade preditiva",
  ylab = "EQM",
  ylim = c(0, 0.03),
  legend.text = comparacao_validacao$Modelo,
  args.legend = list(
    x = "topright",
    cex = 0.8,
    bty = "n"
  )
)

# 15.5.3. Conclusao da validacao dos modelos

# A ordenacao dos quatro modelos manteve-se
# identica nos quatro metodos de validacao.

# A familia VIF6 apresenta sistematicamente
# menor erro de previsao que a familia VIF10.

# A filtragem dos registos suspeitos nao
# melhora a capacidade preditiva, embora
# as diferencas sejam reduzidas.

# Na validacao temporal, foram utilizadas
# 410 das 527 observacoes disponiveis em 2023.

# Na escala original da resposta, todos os
# modelos apresentam uma reducao do EQM
# superior a 30% face ao modelo de referencia.

# O VIF6 completo apresenta a maior reducao
# do EQM, correspondente a 35.09%.

# Os modelos apresentam dificuldades na
# previsao dos valores extremos da resposta.

# As validacoes internas apresentam limitacoes
# devido a selecao previa dos modelos e a
# existencia de observacoes repetidas por hospital.

# A retransformacao foi realizada sem correcao
# do vies associado a transformacao logaritmica.

# A validacao temporal utiliza os valores
# observados dos preditores em 2023, tratando-se
# de uma avaliacao preditiva condicional.

# Os resultados favorecem o VIF6 completo
# relativamente a capacidade preditiva.